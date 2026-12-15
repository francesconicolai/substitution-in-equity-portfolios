# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/graves_lipper/75d_observable_forecast.R
# ==============================================================================
# Observable-holdings sensitivity on the same post-close fund-deal windows.
# Run from the project root after 75 and 75b. Only the scoring mask uses the
# actual fund book at the origin. The forecast uses holdings received by then.
source("code/00_config.R")
suppressPackageStartupMessages({library(data.table); library(duckdb); library(DBI)})
setDTthreads(4L)
con <- db_connect("graves_lipper_inputs.duckdb",read_only=TRUE,threads=6L,mem="10GB",tmp_subdir="tmp_graves_lipper")
query <- function(q) as.data.table(dbGetQuery(con,q))
base <- fread(p_work("graves_lipper_fund_deal.csv.gz"))[win=="strict_post" & domain=="complete"]
base[,c("r0","a","b"):=lapply(.SD,as.Date),.SDcols=c("r0","a","b")]
keys <- unique(base[,.(f,r0,a,b)])
duckdb_register(con,"keys",as.data.frame(keys))
# Each observable end position is a new name relative to both the start of
# the post-close interval and the pre-announcement portfolio.
entries <- query("SELECT w.*,o.k FROM keys w JOIN own o ON o.f=w.f AND o.r=w.b
  ANTI JOIN own s ON s.f=w.f AND s.r=w.a AND s.k=o.k
  ANTI JOIN own c ON c.f=w.f AND c.r=w.r0 AND c.k=o.k
  JOIN stocks m ON m.k=o.k AND m.r=w.r0 AND m.lb IS NOT NULL")
setkey(entries,r0)
stocks <- query("SELECT * FROM stocks ORDER BY r,k")
ind <- query("SELECT * FROM industries ORDER BY k,namedt")
setkey(ind,k,namedt)
days <- sort(unique(keys$r0))
blocks <- vector("list",length(days))
maxk <- max(stocks$k,ind$k)
industry_stocks <- unique(ind$k)
bounds <- function(v) {lim <- range(v); lim+c(-1,1)*.05*diff(lim)}
for (i in seq_along(days)) {
  day <- days[i]
  ds <- as.character(day)
  oneday <- base[r0==day]
  funds <- unique(oneday$f)
  # Restrict source reports to positions that reached the vendor by the freeze.
  # A latest usable report has at least 20 observed names, the panel's existing minimum.
  h <- query(sprintf("WITH h AS (
    SELECT o.f,o.r,o.k FROM own o SEMI JOIN (SELECT DISTINCT f FROM keys WHERE r0=DATE '%1$s') z USING(f)
      WHERE o.r BETWEEN date_trunc('quarter',DATE '%1$s')-INTERVAL 36 MONTH AND DATE '%1$s'
        AND o.available<=DATE '%1$s'),
    lastbook AS (SELECT f,max(r) lr FROM (SELECT f,r FROM h GROUP BY f,r HAVING count(*)>=20)
      GROUP BY f)
    SELECT h.f,h.k,b.lr,bool_or(h.r=b.lr) in_latest FROM h JOIN lastbook b USING(f)
    GROUP BY h.f,h.k,b.lr",ds))
  cur <- query(sprintf("SELECT o.f,o.k FROM own o SEMI JOIN (SELECT DISTINCT f FROM keys WHERE r0=DATE '%1$s') z USING(f) WHERE o.r=DATE '%1$s'",ds))
  today <- stocks[r==day]
  codes <- rep(NA_integer_,maxk)
  asof <- ind[data.table(k=industry_stocks,namedt=day),on=.(k,namedt),roll=Inf]
  codes[asof$k] <- asof$ind
  today <- today[!is.na(lb) & !is.na(codes[k])]
  allstocks <- stocks[r==day]
  cand_ind <- codes[today$k]
  known <- split(seq_len(nrow(h)),h$f)
  actual <- split(cur$k,cur$f)
  score <- matrix(FALSE,nrow(today),length(funds))
  size <- full <- age <- rep(NA_integer_,length(funds))
  for (col in seq_along(funds)) {
    fkey <- as.character(funds[col])
    hh <- h[known[[fkey]]]
    if (!nrow(hh)) next
    value <- allstocks[match(hh[in_latest==TRUE,k],k,nomatch=0L)]
    if(!nrow(value) || !any(is.finite(value$lb))) next
    mr <- bounds(value$lm[is.finite(value$lm)]); br <- bounds(value$lb[is.finite(value$lb)])
    hist_ind <- codes[hh$k]; hist_ind <- hist_ind[!is.na(hist_ind)]
    covered <- unique(hist_ind[duplicated(hist_ind)])
    flag <- (today$k %in% hh$k | cand_ind %in% covered) &
      between(today$lm,mr[1],mr[2]) & between(today$lb,br[1],br[2])
    score[,col] <- flag
    full[col] <- sum(flag)
    size[col] <- sum(flag & !today$k %in% actual[[fkey]])
    age[col] <- as.integer(day-hh$lr[1])
  }
  present <- entries[.(day),nomatch=0L]
  present[,si:=match(k,today$k)]
  present <- present[!is.na(si)]
  present[,hit:=score[cbind(si,match(f,funds))]]
  hits <- present[,.(recount=.N,public_hit=sum(hit)),by=.(f,a,b)]
  z <- merge(oneday,hits,by=c("f","a","b"),all.x=TRUE)
  z[is.na(recount),c("recount","public_hit"):=list(0L,0L)]
  stopifnot(all(z$recount==z$eligible))
  j <- match(z$f,funds)
  z[, `:=`(public_size=size[j],public_full=full[j],age_days=age[j])]
  blocks[[i]] <- z[!is.na(public_size)]
  if(i%%24==0L) cat(format(day),"completed\n")
}
d <- rbindlist(blocks)
stopifnot(nrow(d)<=nrow(base),all(d$public_hit<=d$eligible),all(d$age_days>=0))
# For a contemporaneously received book, the independently computed public
# forecast must agree with the strict version of the primary scorer.
check <- fread(p_work("graves_lipper_vendor_visible.csv.gz"))[win=="strict_post" & domain=="complete"]
shared <- merge(d[,.(f,eid,age_days,public_hit,public_size)],check[,.(f,eid,g_hit,g_size)],by=c("f","eid"))
stopifnot(nrow(shared)>0L,all(shared$age_days==0L),all(shared$public_hit==shared$g_hit),
          all(shared$public_size==shared$g_size))
cat("Matched independently calculated public hits and candidate counts in",nrow(shared),"fund-deals\n")
incumbents <- fread(p_work("graves_lipper_incumbent_counts.csv.gz"),select=c("f","r0","l_complete"))
incumbents[,r0:=as.Date(r0)]
d <- merge(d,incumbents,by=c("f","r0"),all.x=TRUE)
stopifnot(all(!is.na(d$l_complete)))
med <- function(x) as.numeric(median(x))
summary_row <- function(dt) {
 n <- sum(dt$eligible)
 gap <- sum(dt$public_hit-dt$l_hit)/n
 dev <- (dt$public_hit-dt$l_hit-gap*dt$eligible)/n
 varcl <- function(x) {s <- rowsum(dev,x,reorder=FALSE); length(s)/(length(s)-1)*sum(s^2)}
 se <- sqrt(max(0,varcl(dt$f)+varcl(dt$eid)-varcl(paste(dt$f,dt$eid))))
 dt[,.(windows=.N,funds=uniqueN(f),deals=uniqueN(eid),entries=n,
   age_days_median=med(age_days),age_days_p90=as.numeric(quantile(age_days,.9)),
   public_full=mean(public_full),lipper_full=mean(l_size+l_complete),public_unheld=mean(public_size),lipper_unheld=mean(l_size),
   graves=sum(public_hit)/n,lipper=sum(l_hit)/n,manager=sum(g_hit)/n,
   gap_lo=gap-1.96*se,gap_hi=gap+1.96*se,
   graves_per_window=mean((public_hit/eligible)[eligible>0]),lipper_per_window=mean((l_hit/eligible)[eligible>0]),
   graves_larger_windows=mean(public_size>l_size),graves_larger_purchases=sum(eligible*(public_size>l_size))/n,
   matched_mean=mean(pmin(public_size,l_size)),graves_equal=sum(public_hit*pmin(public_size,l_size)/pmax(1,public_size))/n,
   lipper_equal=sum(l_hit*pmin(public_size,l_size)/pmax(1,l_size))/n)]
}
ans <- rbindlist(list(all=summary_row(d),unique_windows=summary_row(unique(d,by=c("f","r0","a","b"))),
  dynamic=summary_row(d[definite==TRUE])),idcol="sample")
fwrite(ans,file.path(OUT_DIR,"graves_lipper","observable_forecast.csv"))
fwrite(d,p_work("graves_lipper_asof.csv.gz"))
print(ans)
dbDisconnect(con,shutdown=TRUE)
