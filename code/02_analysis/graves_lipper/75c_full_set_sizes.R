# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/graves_lipper/75c_full_set_sizes.R
# ==============================================================================
# Add incumbents back to the opportunity-set counts produced by 75b.
source("code/00_config.R")
suppressPackageStartupMessages({library(DBI); library(duckdb); library(data.table)})
con <- db_connect("graves_lipper_inputs.duckdb",read_only=TRUE,threads=6L,mem="12GB",tmp_subdir="tmp_graves_lipper_sizes")
d <- fread(p_work("graves_lipper_fund_deal.csv.gz"))
public <- fread(p_work("graves_lipper_vendor_visible.csv.gz"))
origins <- unique(d[,.(f,r0)])
duckdb_register(con,"origins",as.data.frame(origins))
dbExecute(con,"CREATE TEMP TABLE held_ind AS
  WITH base AS (
    SELECT DISTINCT o.f,o.r0,e.lip,h.k,s.lb IS NOT NULL AS has_book
    FROM origins o JOIN (SELECT DISTINCT f,r0,lip FROM events) e USING(f,r0)
    JOIN own h ON h.f=o.f AND h.r=o.r0 JOIN stocks s ON s.k=h.k AND s.r=o.r0)
  SELECT b.*,i.ind IS NOT NULL AS has_ind FROM base b
  ASOF LEFT JOIN industries i ON b.k=i.k AND b.r0>=i.namedt")
held <- as.data.table(dbGetQuery(con,"WITH one AS (
  SELECT h.*,(EXISTS(SELECT 1 FROM pitpeer p WHERE p.lip=h.lip AND p.k=h.k AND
      p.r BETWEEN date_trunc('quarter',h.r0)-INTERVAL 36 MONTH AND date_trunc('quarter',h.r0)-INTERVAL 1 DAY
      AND p.first_date<=h.r0 AND (p.first_f<>h.f OR p.second_date<=h.r0)) OR
    EXISTS(SELECT 1 FROM peer_transient p WHERE p.lip=h.lip AND p.k=h.k AND p.f<>h.f
      AND p.r BETWEEN date_trunc('quarter',h.r0)-INTERVAL 36 MONTH AND date_trunc('quarter',h.r0)-INTERVAL 1 DAY
      AND p.available<=h.r0 AND h.r0<p.until_date)) in_peer FROM held_ind h)
  SELECT f,r0,countif(has_book) g_all,countif(in_peer) l_all,
    countif(has_ind AND has_book) g_complete,countif(has_ind AND has_book AND in_peer) l_complete
  FROM one GROUP BY f,r0"))
fwrite(held,p_work("graves_lipper_incumbent_counts.csv.gz"))
augment <- function(dt) {
  n <- nrow(dt)
  dt <- merge(dt,held,by=c("f","r0"),all.x=TRUE)
  stopifnot(nrow(dt)==n,all(!is.na(dt$g_all)))
  dt[,g_full:=g_size+fifelse(domain=="complete",g_complete,g_all)]
  dt[,l_full:=l_size+fifelse(domain=="complete",l_complete,l_all)]
  # Expected hits under uniform thinning of each unranked set to the smaller
  # candidate count in this particular fund-window. No outcome is used for selection.
  dt[,budget:=pmin(g_size,l_size)]
  dt[,g_equal_hits:=g_hit*budget/pmax(1,g_size)]
  dt[,l_equal_hits:=l_hit*budget/pmax(1,l_size)]
  dt
}
d <- augment(d); public <- augment(public)
med <- function(x) as.numeric(median(x))
sizes <- function(x) x[,.(fund_deals=.N,graves_full_mean=mean(g_full),lipper_full_mean=mean(l_full),
  graves_full_median=med(g_full),lipper_full_median=med(l_full),graves_unheld_mean=mean(g_size),
  lipper_unheld_mean=mean(l_size),graves_unheld_median=med(g_size),lipper_unheld_median=med(l_size),
  matched_unheld_mean=mean(budget),graves_equal_size_coverage=sum(g_equal_hits)/sum(eligible),
  lipper_equal_size_coverage=sum(l_equal_hits)/sum(eligible)),
  by=.(win,domain)]
ans <- rbindlist(list(main=sizes(d),clearly_dynamic=sizes(d[definite==TRUE]),vendor_visible_book=sizes(public),
  visible_dynamic=sizes(public[definite==TRUE]),unique_windows=sizes(unique(d,by=c("f","r0","a","b","win","domain")))),
  idcol="sample")
fwrite(ans,file.path(OUT_DIR,"graves_lipper","set_sizes.csv"))
main <- d[win=="strict_post" & domain=="complete"]
main[,larger_set:=fcase(g_size>l_size,"Graves",g_size<l_size,"Lipper",default="Tie")]
by_size <- main[,.(windows=.N,entries=sum(eligible),graves=sum(g_hit)/sum(eligible),
  lipper=sum(l_hit)/sum(eligible),graves_unheld=mean(g_size),lipper_unheld=mean(l_size),
  graves_equal=sum(g_equal_hits)/sum(eligible),lipper_equal=sum(l_equal_hits)/sum(eligible)),by=larger_set]
by_size[,window_share:=windows/sum(windows)]
by_size[,entry_share:=entries/sum(entries)]
fwrite(by_size,file.path(OUT_DIR,"graves_lipper","coverage_by_set_size.csv"))
# Paired, two-way clustered intervals for equal-budget and equally weighted window comparisons.
paired_interval <- function(num,den,f,eid) {
  gap <- sum(num)/sum(den)
  dev <- (num-gap*den)/sum(den)
  cluster <- function(id) {s <- rowsum(dev,id,reorder=FALSE); length(s)/(length(s)-1)*sum(s^2)}
  se <- sqrt(max(0,cluster(f)+cluster(eid)-cluster(paste(f,eid))))
  data.table(graves_minus_lipper=gap,lo95=gap-1.96*se,hi95=gap+1.96*se)
}
intervals <- rbindlist(list(purchase_weighted=main[,paired_interval(g_hit-l_hit,eligible,f,eid)],
  equal_size=main[,paired_interval(g_equal_hits-l_equal_hits,eligible,f,eid)],
  equal_window=main[eligible>0,paired_interval((g_hit-l_hit)/eligible,rep(1,.N),f,eid)]),idcol="measure")
fwrite(intervals,file.path(OUT_DIR,"graves_lipper","paired_intervals.csv"))
print(ans[sample=="clearly_dynamic" & win=="strict_post"])
# Independent end-to-end checks against relational set operations. Rebuild the
# peer set directly from individually dated source receipts, without its compressed lookup.
check <- d[win=="strict_post" & domain=="complete" & eligible>0 & definite==TRUE]
check <- check[order(r0,f,eid)]
check <- check[unique(as.integer(quantile(seq_len(.N),c(.1,.5,.9))))]
for (ii in seq_len(nrow(check))) {
  z <- check[ii]
  sql <- sprintf("WITH origin AS (SELECT DISTINCT f,r0,lip FROM events WHERE f=%d AND r0=DATE '%s'),
    history AS (SELECT DISTINCT o.k FROM own o,origin h WHERE o.f=h.f AND o.r BETWEEN
          date_trunc('quarter',h.r0)-INTERVAL 36 MONTH AND h.r0),
    industry AS (SELECT k,arg_max(ind,namedt ORDER BY namedt,ind) ind FROM industries,origin WHERE namedt<=r0 GROUP BY k),
    covered AS (SELECT i.ind FROM industry i JOIN history USING(k) GROUP BY i.ind HAVING count(*)>=2),
    current_book AS (SELECT o.k FROM own o,origin h WHERE o.f=h.f AND o.r=h.r0),
    bounds AS (SELECT min(s.lm) m1,max(s.lm) m2,min(s.lb) b1,max(s.lb) b2 FROM stocks s,origin h
               WHERE s.r=h.r0 AND s.k IN(SELECT k FROM current_book)),
    peer_names AS (SELECT p.f,p.r,p.k,count(*) OVER(PARTITION BY p.f,p.r) observed
             FROM peer_source p JOIN reps r USING(f,r),origin h
             WHERE r.lip=h.lip AND p.f<>h.f AND p.available<=h.r0
               AND p.r>=date_trunc('quarter',h.r0)-INTERVAL 36 MONTH AND p.r<date_trunc('quarter',h.r0)
               AND p.r=last_day(p.r) AND month(p.r) IN (3,6,9,12)),
    pool AS (SELECT DISTINCT k FROM peer_names WHERE observed BETWEEN 20 AND 200),
    purchases AS (SELECT o.k FROM own o WHERE o.f=%d AND o.r=DATE '%s'
                  EXCEPT SELECT o.k FROM own o WHERE o.f=%d AND o.r=DATE '%s'),
    flags AS (SELECT s.k,s.k IN(SELECT k FROM purchases) buy,s.k IN(SELECT k FROM pool) lp,
      (s.k IN(SELECT k FROM history) OR i.ind IN(SELECT ind FROM covered)) AND
      s.lm BETWEEN m1-.05*(m2-m1) AND m2+.05*(m2-m1) AND
      s.lb BETWEEN b1-.05*(b2-b1) AND b2+.05*(b2-b1) gr
      FROM stocks s JOIN industry i USING(k),origin h,bounds WHERE s.r=h.r0 AND s.lb IS NOT NULL
        AND s.k NOT IN(SELECT k FROM current_book))
    SELECT countif(buy) eligible,countif(buy AND gr) g_hit,countif(buy AND lp) l_hit,
           countif(buy AND gr AND lp) both_hit,countif(gr) g_size,countif(lp) l_size,count(*) universe FROM flags",
    z$f, z$r0, z$f, z$b, z$f, z$a)
  actual <- dbGetQuery(con,sql)
  stopifnot(identical(as.numeric(actual[1,]),as.numeric(z[,names(actual),with=FALSE])))
  cat("Verified fund",z$f,"and deal",z$eid,"at",format(z$r0),"\n")
}
# Bound the literal Graves rule on all windows with 13 observable quarter pairs.
# Rigid managers have zero unheld candidates. For the few potential second-criterion
# cases, the bounds allow either classification. The weight test cannot change
# the classification of any of the other funds.
source("code/02_analysis/graves_lipper/quarter_overlaps.R")
mandates <- as.data.table(dbGetQuery(con,"SELECT * FROM dynamic WHERE n_pairs=13"))
m <- merge(main,mandates[,.(f,r0,mean_jaccard,min_jaccard)],by=c("f","r0"))
m[,status:=fcase(mean_jaccard>.95,"rigid",min_jaccard<=.90,"dynamic",default="weight_test")]
stopifnot(all((m$status=="dynamic")==m$definite))
mand <- m[,.(fund_deals=.N,eligible_entries=sum(eligible),g_hits=sum(g_hit),l_hits=sum(l_hit)),by=status]
fwrite(mand,file.path(OUT_DIR,"graves_lipper","mandate_counts.csv"))
literal <- m[,.(fund_deals=.N,funds=uniqueN(f),deals=uniqueN(eid),entries=sum(eligible),
  graves_coverage_lower=sum(g_hit*(status=="dynamic"))/sum(eligible),
  graves_coverage_upper=sum(g_hit*(status!="rigid"))/sum(eligible),
  lipper_coverage=sum(l_hit)/sum(eligible),
  graves_unheld_lower=mean(g_size*(status=="dynamic")),graves_unheld_upper=mean(g_size*(status!="rigid")),
  lipper_unheld=mean(l_size),graves_full_lower=mean(g_complete+g_size*(status=="dynamic")),
  graves_full_upper=mean(g_complete+g_size*(status!="rigid")),lipper_full=mean(l_full))]
fwrite(literal,file.path(OUT_DIR,"graves_lipper","literal_mandate_bounds.csv"))
dbDisconnect(con,shutdown=TRUE)
