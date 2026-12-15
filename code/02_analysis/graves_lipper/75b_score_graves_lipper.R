# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/graves_lipper/75b_score_graves_lipper.R
# ==============================================================================
# Run 75_graves_lipper_entries.R first, then this script from the project root.
source("code/00_config.R")
suppressPackageStartupMessages({ library(DBI); library(duckdb); library(data.table) })
con <- db_connect("graves_lipper_inputs.duckdb", read_only=TRUE, threads=6L, mem="16GB", tmp_subdir="tmp_graves_lipper")
query <- function(sql) as.data.table(dbGetQuery(con,sql))
setDTthreads(4L)
cat("Preparing post-event outcomes separately from prediction inputs\n")
# SDC completion can follow the CRSP delisting. Start the strictly post-close
# interval only after both dates, including when the first project report falls on completion day.
dbExecute(con, "CREATE OR REPLACE TEMP TABLE evaluation AS
  WITH dated AS (
    SELECT e.*,greatest(e.closing,s.dateeff) closed FROM events e
    JOIN read_csv_auto('out/events.csv') s ON s.permno=e.j AND s.dlstdt=e.closing AND s.pct_cash=100)
  SELECT e.* EXCLUDE(r1,r2,closed,closing),e.closed closing,v.r r1,
    CASE WHEN v.rn-v.r<=190 THEN v.rn END r2 FROM dated e
  ASOF JOIN reps v ON e.f=v.f AND e.closed<v.r WHERE v.r-e.closed<=190")
# Count only newly initiated names; changes in continuing positions are outside the question.
# r1-r2 initiations must also have been absent at r0 to be eligible for a new-name forecast.
dbExecute(con, "CREATE OR REPLACE TEMP TABLE windows AS
  SELECT eid,f,r0,r1 AS b,r0 AS a,j,'through_close' win FROM evaluation
  UNION ALL SELECT eid,f,r0,r2,r1,j,'strict_post' FROM evaluation WHERE r2 IS NOT NULL")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE win_keys AS SELECT DISTINCT f,r0,a,b FROM windows")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE buys AS
  SELECT w.f,w.r0,w.a,w.b,l.k, s.k IS NOT NULL AS ordinary_at_end
  FROM win_keys w JOIN own l ON l.f=w.f AND l.r=w.b
  ANTI JOIN own h ON h.f=w.f AND h.r=w.r0 AND h.k=l.k
  ANTI JOIN own pre ON pre.f=w.f AND pre.r=w.a AND pre.k=l.k
  LEFT JOIN stocks s ON s.r=last_day(w.b) AND s.k=l.k")
# Jaccard overlap provides an unambiguous dynamic-manager subset without any
# assumptions about Graves's price-adjustment test: these funds fail both rigid criteria.
source("code/02_analysis/graves_lipper/quarter_overlaps.R")
ev <- query("SELECT e.*,d.definite FROM evaluation e JOIN dynamic d USING(f,r0) ORDER BY r0,f,eid")
stopifnot(!anyDuplicated(ev[,.(eid,f)]),all(ev$r0<ev$announcement),all(ev$r1>ev$closing),
          all(ev$r2>ev$r1,na.rm=TRUE))
st <- query("SELECT * FROM stocks ORDER BY r,k")
ind <- query("SELECT * FROM industries ORDER BY k,namedt")
setkey(ind,k,namedt)
k_all <- sort(unique(c(st$k,ind$k)))
# Write one row per fund-deal-window per eligible stock universe. Predictions
# are evaluated on paired observations, including deals with zero entries.
dates <- sort(unique(ev$r0))
block_result <- vector("list",length(dates))
public_result <- vector("list",length(dates))
out_dir <- file.path(OUT_DIR,"graves_lipper")
dir.create(out_dir,showWarnings=FALSE,recursive=TRUE)
bounds <- function(x) { lim <- range(x[is.finite(x)]); lim+c(-1,1)*0.05*diff(lim) }
for(di in seq_along(dates)) {
  day <- dates[di]
  ds <- sprintf("DATE '%s'",day)
  this <- ev[r0==day]
  # Reports in Graves's current + 12 previous calendar quarters. Only the
  # historical record, prices, and accounting vintages dated by the freeze enter.
  hist <- query(sprintf("SELECT o.f,o.k,bool_or(o.r=%1$s) held,
    bool_or(o.available<=%1$s) visible,
    bool_or(o.r=%1$s AND o.available<=%1$s) held_visible
    FROM own o SEMI JOIN (SELECT DISTINCT f FROM events WHERE r0=%1$s) z USING(f)
    WHERE o.r BETWEEN date_trunc('quarter',%1$s)-INTERVAL 36 MONTH AND %1$s GROUP BY o.f,o.k",ds))
  setkey(hist,f)
  # Prior twelve completed quarters, 20-200 holdings, contemporaneous active
  # class; admit a name only if at least one *other* fund's holding had arrived.
  pool <- query(sprintf("WITH pool AS (
    SELECT lip,k,first_f,second_date<=%1$s two FROM pitpeer WHERE first_date<=%1$s
      AND r>=date_trunc('quarter',%1$s)-INTERVAL 36 MONTH AND r<date_trunc('quarter',%1$s)
    UNION ALL
    SELECT lip,k,f,false FROM peer_transient WHERE available<=%1$s AND %1$s<until_date
      AND r>=date_trunc('quarter',%1$s)-INTERVAL 36 MONTH AND r<date_trunc('quarter',%1$s))
    SELECT lip,k,min(first_f) lo,max(first_f) hi,coalesce(bool_or(two),false) two FROM pool GROUP BY lip,k",ds))
  peers <- query(sprintf("SELECT DISTINCT lip,f FROM pitpeer_reports WHERE available<=%1$s
    AND (until_date IS NULL OR %1$s<until_date)
    AND r>=date_trunc('quarter',%1$s)-INTERVAL 36 MONTH AND r<date_trunc('quarter',%1$s)",ds))
  builds <- query(sprintf("SELECT * FROM buys WHERE r0=%s ORDER BY f,a,b",ds))
  setkey(builds,f,a,b)
  setkey(pool,lip)
  today <- st[r==day]
  stock_index <- integer(max(k_all)); stock_index[today$k] <- seq_len(nrow(today))
  industry <- ind[data.table(k=k_all,namedt=day),on=.(k,namedt),roll=Inf]$ind
  lookup <- rep(NA_integer_,max(k_all)); lookup[k_all] <- industry
  today[,industry:=lookup[k]]
  distinct_f <- unique(this[,.(f,lip,definite)])
  funds <- distinct_f$f
  nstock <- nrow(today)
  nf <- length(funds)
  # Matrix columns are fund-specific forecasts, scored for all purchases in a single indexed lookup.
  open_matrix <- g_matrix <- l_matrix <- public_g <- matrix(FALSE,nstock,nf)
  included <- visible_book <- rep(FALSE,nf)
  complete <- !is.na(today$lb) & !is.na(today$industry)
  history_idx <- split(seq_len(nrow(hist)),hist$f)
  peergroups <- split(peers$f,peers$lip)
  for(li in unique(distinct_f$lip)) {
    p <- pool[.(li),nomatch=0L]
    pi <- match(today$k,p$k)
    present <- !is.na(pi)
    only_f <- rep(0L,nrow(today))
    if(any(present)) {
      v <- pi[present]
      only_f[present] <- fifelse(p$two[v] | p$lo[v]!=p$hi[v],0L,p$lo[v])
    }
    members <- peergroups[[li]]
    for(fi in distinct_f[lip==li,f]) {
      if(length(members)-as.integer(fi %in% members)<10L) next
      ci <- match(fi,funds)
      h <- hist[history_idx[[as.character(fi)]]]
      held <- h[held==TRUE,k]
      public_book <- all(h[held==TRUE,held_visible] %in% TRUE)
      hi <- match(held,today$k,nomatch=0L)
      lm <- today$lm[hi]; lb <- today$lb[hi]
      if(!any(is.finite(lm)) || !any(is.finite(lb))) next
      mr <- bounds(lm); br <- bounds(lb)
      style <- !is.na(today$lb) & between(today$lm,mr[1],mr[2]) & between(today$lb,br[1],br[2])
      open <- !today$k %in% held
      lp <- present & only_f!=fi
      make_graves <- function(hk) {
        codes <- lookup[hk]; covered <- unique(codes[!is.na(codes) & duplicated(codes)])
        style & (today$k %in% hk | today$industry %in% covered)
      }
      g <- make_graves(h$k)
      included[ci] <- TRUE
      visible_book[ci] <- public_book
      open_matrix[,ci] <- open
      g_matrix[,ci] <- open & g
      l_matrix[,ci] <- open & lp
      if(public_book) public_g[,ci] <- open & make_graves(h[visible==TRUE,k])
    }
  }
  eval_windows <- rbindlist(list(
    this[,.(eid,f,r0,a=r0,b=r1,win="through_close",definite)],
    this[!is.na(r2),.(eid,f,r0,a=r1,b=r2,win="strict_post",definite)]))
  eval_windows <- eval_windows[f %in% funds[included]]
  builds <- builds[f %in% funds[included]]
  builds[,si:=stock_index[k]]
  builds[is.na(si) | si==0L,si:=NA_integer_]
  builds[,idx:=si+(match(f,funds)-1L)*nstock]
  stopifnot(all(open_matrix[na.omit(builds$idx)]))
  builds[,on_support:=!is.na(si) & complete[si]]
  eval_domain <- function(support,graves,valid,tag) {
    if(!any(valid)) return(NULL)
    on <- if(tag=="complete") builds$on_support else !is.na(builds$si)
    e <- eval_windows[f %in% funds[valid]]
    sr <- which(support)
    sizing <- data.table(f=funds,g_size=colSums(graves[sr,,drop=FALSE]),
      l_size=colSums(l_matrix[sr,,drop=FALSE]),universe=colSums(open_matrix[sr,,drop=FALSE]),
      intersection=colSums((graves & l_matrix)[sr,,drop=FALSE]),public_book=visible_book)
    idx <- builds$idx
    realized <- data.table(f=builds$f,a=builds$a,b=builds$b,ordinary=builds$ordinary_at_end,
      eligible=as.integer(on),g_hit=as.integer(on & graves[idx]),
      l_hit=as.integer(on & l_matrix[idx]),both_hit=as.integer(on & graves[idx] & l_matrix[idx]))
    sums <- realized[,.(new_any=.N,new_common_at_end=sum(ordinary),eligible=sum(eligible),
      g_hit=sum(g_hit),l_hit=sum(l_hit),both_hit=sum(both_hit)),by=.(f,a,b)]
    combined <- merge(merge(e,sizing,by="f"),sums,by=c("f","a","b"),all.x=TRUE)
    hitcols <- c("new_any","new_common_at_end","eligible","g_hit","l_hit","both_hit")
    for(nm in hitcols) set(combined,which(is.na(combined[[nm]])),nm,0L)
    combined[,domain:=tag]
    combined
  }
  block_result[[di]] <- rbindlist(list(eval_domain(rep(TRUE,nstock),g_matrix,included,"all_listed"),
    eval_domain(complete,g_matrix,included,"complete")))
  public_result[[di]] <- eval_domain(complete,public_g,included & visible_book,"complete")
  if(di%%12L==0L || di==1L) cat(format(Sys.time()),"scored",di,"of",length(dates),"months through",format(day),"\n")
}
results <- rbindlist(block_result)
strict <- rbindlist(public_result)
stopifnot(!anyDuplicated(results[,.(eid,f,win,domain)]),all(results$g_hit<=results$eligible),
  all(results$l_hit<=results$eligible),all(results$both_hit<=pmin(results$g_hit,results$l_hit)),
  all(results$eligible<=results$new_any),all(results$g_size<=results$universe),
  all(results$l_size<=results$universe),all(results$both_hit>=results$g_hit+results$l_hit-results$eligible))
fwrite(results,p_work("graves_lipper_fund_deal.csv.gz"))
fwrite(strict,p_work("graves_lipper_vendor_visible.csv.gz"))
summary_row <- function(d) d[,.(fund_deals=.N,funds=uniqueN(f),deals=uniqueN(eid),
  distinct_windows=uniqueN(paste(f,r0,a,b)),eligible_entries=sum(eligible),all_entries=sum(new_any),
  end_listed_entries=sum(new_common_at_end),median_days=median(as.numeric(b-a)),
  mean_unheld=mean(universe),g_coverage=sum(g_hit)/sum(eligible),l_coverage=sum(l_hit)/sum(eligible),
  both_coverage=sum(both_hit)/sum(eligible),g_mean=mean(g_size),l_mean=mean(l_size),
  g_median=as.numeric(median(g_size)),l_median=as.numeric(median(l_size)),g_precision=sum(g_hit)/sum(g_size),
  l_precision=sum(l_hit)/sum(l_size),g_mean_window=mean((g_hit/eligible)[eligible>0]),
  l_mean_window=mean((l_hit/eligible)[eligible>0])) ,by=.(win,domain)]
summaries <- rbindlist(list(main=summary_row(results),clearly_dynamic=summary_row(results[definite==TRUE]),
  vendor_visible_book=summary_row(strict),visible_dynamic=summary_row(strict[definite==TRUE]),
  unique_windows=summary_row(unique(results,by=c("f","r0","a","b","win","domain")))),
  idcol="sample")
# Two-way cluster sandwich for paired, entry-weighted coverage differences; report zero-entry windows too.
cluster_v <- function(s,grp) {
  z <- rowsum(s,grp,reorder=FALSE); length(z)/(length(z)-1)*sum(z^2)
}
paired_gap <- function(x) x[,{
  n <- sum(eligible); gap <- sum(l_hit-g_hit)/n
  psi <- (l_hit-g_hit-gap*eligible)/n
  se <- sqrt(max(0,cluster_v(psi,eid)+cluster_v(psi,f)-cluster_v(psi,paste(eid,f))))
  list(l_minus_g=gap,se=se,lo95=gap-1.96*se,hi95=gap+1.96*se)
},by=.(win,domain)]
differences <- rbindlist(list(main=paired_gap(results),
  clearly_dynamic=paired_gap(results[definite==TRUE]),
  vendor_visible_book=paired_gap(strict),visible_dynamic=paired_gap(strict[definite==TRUE])),idcol="sample")
fwrite(summaries,file.path(out_dir,"comparison.csv"))
fwrite(differences,file.path(out_dir,"coverage_differences.csv"))
print(summaries[sample=="main"])
dbDisconnect(con,shutdown=TRUE)
