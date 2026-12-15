# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/graves_lipper/75_graves_lipper_entries.R
# ==============================================================================
# Compare ex-ante Graves and Lipper opportunity sets around all-cash acquisitions.
# Run from the project root with Rscript code/02_analysis/graves_lipper/75_graves_lipper_entries.R.
source("code/00_config.R")
suppressPackageStartupMessages({library(DBI); library(duckdb); library(data.table)})
con <- db_connect("graves_lipper_inputs.duckdb", threads = 6L, mem = "16GB", tmp_subdir = "tmp_graves_lipper")
resume <- "--reuse-inputs" %in% commandArgs(TRUE)
build <- function(name, query) {
  if (resume && dbExistsTable(con, name)) return(invisible(NULL))
  cat(format(Sys.time()), name, "\n")
  dbExecute(con, sql_path(sprintf("CREATE OR REPLACE TABLE %s AS %s", name, query)))
}
workfile <- function(x) as.character(dbQuoteString(con, p_work(x)))
read_dt <- function(q) as.data.table(dbGetQuery(con, q))
build("class_date", "
  WITH share_classes AS (
    SELECT DISTINCT coalesce(m.crsp_portno,s.crsp_portno)::INTEGER f, s.caldt d, s.crsp_fundno,
           nullif(trim(s.lipper_class),'') lip, s.crsp_obj_cd obj,
           s.index_fund_flag IS NOT NULL OR s.et_flag IS NOT NULL passive
    FROM read_parquet('{MF:fund_summary2}',union_by_name=true) s
    LEFT JOIN read_parquet('{MF:crsp_portno_map}') m ON m.crsp_fundno=s.crsp_fundno
         AND s.caldt BETWEEN m.begdt AND coalesce(m.enddt,DATE '2100-01-01')
    WHERE s.caldt BETWEEN DATE '2001-01-01' AND DATE '2024-12-31')
  SELECT f,d,mode(lip ORDER BY lip) lip,
         coalesce(bool_or(obj LIKE 'ED%'),false) AND NOT bool_or(passive) active
  FROM share_classes WHERE f IS NOT NULL GROUP BY f,d")
build("reps", sprintf("
  WITH reps AS (SELECT f::INTEGER f,r,nh,lead(r) OVER(PARTITION BY f ORDER BY r) rn FROM %s)
  SELECT a.*, CASE WHEN a.r-c.d<=183 AND c.active THEN c.lip END lip
  FROM reps a ASOF LEFT JOIN class_date c ON a.f=c.f AND a.r>=c.d", workfile("t_fr.parquet")))
build("events", sprintf("
  SELECT a.eid::INTEGER eid,a.f::INTEGER f,a.r0,a.r1,
    CASE WHEN u.rn-u.r<=190 THEN u.rn END r2, e.A announcement,e.D closing,e.j::INTEGER j,r.lip
  FROM %s a JOIN %s e USING(eid) JOIN reps r ON a.f=r.f AND a.r0=r.r
  JOIN reps u ON a.f=u.f AND a.r1=u.r WHERE a.wj>0 AND a.r0<e.A AND a.r1>e.D
    AND a.r0>=DATE '2006-01-01' AND a.r0=last_day(a.r0) AND r.lip IS NOT NULL",
  workfile("t_fea.parquet"),workfile("t_ev.parquet")))
# Current and historical NAICS are date-stamped CRSP names records. For a recent
# holding that subsequently delisted, use the last industry known by the cutoff.
build("industries", "SELECT permno::INTEGER k,namedt,try_cast(substr(trim(naics),1,4) AS INTEGER) ind
  FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
  WHERE regexp_matches(trim(naics),'^[1-9][0-9]{3}') 
  QUALIFY row_number() OVER(PARTITION BY permno,namedt ORDER BY nameendt DESC, naics)=1")
build("stocks", "
  WITH monthly AS (
    SELECT m.permno::INTEGER k,last_day(m.date) r,m.date price_date,
           ln(abs(m.prc)*m.shrout/1000.) lm
    FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') m
    JOIN read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') n
      ON m.permno=n.permno AND m.date BETWEEN n.namedt AND n.nameendt
    WHERE n.shrcd IN (10,11) AND n.exchcd IN (1,2,3) AND abs(m.prc)*m.shrout>0
      AND m.date BETWEEN DATE '2005-12-01' AND DATE '2024-12-31'
    QUALIFY row_number() OVER(PARTITION BY m.permno,last_day(m.date) ORDER BY m.date DESC,n.namedt DESC)=1),
  linked AS (
    SELECT s.*,l.gvkey FROM monthly s LEFT JOIN read_parquet('{WRDS}/crsp_a_ccm/ccmxpf_lnkhist/*.parquet') l
      ON s.k=l.lpermno AND s.r BETWEEN l.linkdt AND coalesce(l.linkenddt,DATE '2100-01-01')
       AND l.linktype IN ('LU','LC') AND l.linkprim IN ('P','C')
    QUALIFY row_number() OVER(PARTITION BY k,r ORDER BY l.linkprim DESC,l.linkdt DESC,l.gvkey)=1),
  pit AS (
    SELECT gvkey,pitdate1,pitdate2,datadate,
      coalesce(seq,ceq+coalesce(pstk,0),\"at\"-lt)+coalesce(txditc,0)-coalesce(pstkrv,pstkl,pstk,0) be
    FROM read_parquet('{WRDS}/comp_snapshot/wrds_csa_pit/*.parquet')
    WHERE indfmt='INDL' AND datafmt='STD' AND consol='C' AND popsrc='D' AND curcd='USD'
      AND datadate BETWEEN DATE '2003-01-01' AND DATE '2024-12-31')
  SELECT s.r,s.k,s.lm,ln(CASE WHEN p.be>0 THEN p.be END) lb
  FROM linked s LEFT JOIN pit p ON p.gvkey=s.gvkey AND s.r BETWEEN p.pitdate1 AND p.pitdate2
    AND p.datadate<=s.r AND p.datadate>=s.r-INTERVAL 18 MONTH
  QUALIFY row_number() OVER(PARTITION BY s.k,s.r ORDER BY p.datadate DESC,p.pitdate1 DESC)=1")
build("focal", "SELECT DISTINCT f FROM events")
# Vendor receipt date is the first date that a particular name appears with
# positive shares. Later deliveries of the same fund-report-name never backdate it.
build("receipts", "
  SELECT h.crsp_portno::INTEGER f,h.report_dt r,h.permno::INTEGER k,min(h.eff_dt) available
  FROM read_parquet('{MF:holdings}',union_by_name=true) h
  JOIN reps b ON h.crsp_portno=b.f AND h.report_dt=b.r
  WHERE h.report_dt BETWEEN DATE '2002-10-01' AND DATE '2024-12-31'
    AND h.permno IS NOT NULL AND h.market_val>0 AND h.nbr_shares>0 AND h.eff_dt>=h.report_dt
    AND ((b.nh BETWEEN 20 AND 200 AND b.lip IS NOT NULL AND month(b.r) IN (3,6,9,12)
          AND b.r=last_day(b.r)) OR EXISTS(SELECT 1 FROM focal f0 WHERE f0.f=b.f))
  GROUP BY h.crsp_portno,h.report_dt,h.permno")
build("own", sprintf("
  SELECT h.f::INTEGER f,h.r,h.k::INTEGER k,h.mv,p.available
  FROM %s h SEMI JOIN focal f0 ON f0.f=h.f
  LEFT JOIN receipts p ON h.f=p.f AND h.r=p.r AND h.k=p.k
  ORDER BY h.r,h.f", workfile("t_h.parquet")))
# As-of peer eligibility. The 20th and 201st first-received distinct positions
# open and close eligibility, including staggered deliveries and revisions.
build("peer_source","
  SELECT h.crsp_portno::INTEGER f,h.report_dt r,h.permno::INTEGER k,min(h.eff_dt) available
  FROM read_parquet('{MF:holdings}',union_by_name=true) h JOIN reps b ON h.crsp_portno=b.f AND h.report_dt=b.r
  WHERE b.lip IS NOT NULL AND b.r=last_day(b.r) AND month(b.r) IN (3,6,9,12)
    AND h.report_dt BETWEEN DATE '2002-10-01' AND DATE '2024-12-31'
    AND h.permno IS NOT NULL AND h.market_val>0 AND h.nbr_shares>0 AND h.eff_dt>=h.report_dt
  GROUP BY h.crsp_portno,h.report_dt,h.permno")
build("pitpeer_reports","WITH ranks AS (
  SELECT p.f,p.r,p.available,row_number() OVER(PARTITION BY f,r ORDER BY available,k) seq FROM peer_source p),
  gates AS (SELECT f,r,min(available) FILTER(WHERE seq=20) available,min(available) FILTER(WHERE seq=201) until_date
    FROM ranks WHERE seq IN(20,201) GROUP BY f,r)
  SELECT g.*,b.lip FROM gates g JOIN reps b USING(f,r)
  WHERE g.until_date IS NULL OR g.available<g.until_date")
build("pitpeer","WITH candidates AS (
    SELECT g.lip,p.r,p.f,p.k,greatest(p.available,g.available) available FROM peer_source p JOIN pitpeer_reports g USING(f,r)
    WHERE g.until_date IS NULL), ranks AS (
    SELECT *,row_number() OVER(PARTITION BY lip,r,k ORDER BY available,f) seq FROM candidates)
  SELECT lip,r,k,min(available) FILTER(WHERE seq=1) first_date,min(f) FILTER(WHERE seq=1) first_f,
    min(available) FILTER(WHERE seq=2) second_date FROM ranks WHERE seq<=2 GROUP BY lip,r,k")
build("peer_transient","SELECT g.lip,p.r,p.f,p.k,greatest(p.available,g.available) available,g.until_date
  FROM peer_source p JOIN pitpeer_reports g USING(f,r) WHERE g.until_date IS NOT NULL AND p.available<g.until_date")
dbDisconnect(con,shutdown=TRUE)
