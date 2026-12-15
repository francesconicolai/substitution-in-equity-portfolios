# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/graves_lipper/quarter_overlaps.R
# ==============================================================================
# Compute the thirteen successive holding-set overlaps in Graves, Definition 1.
dbExecute(con, "CREATE OR REPLACE TEMP TABLE qlast AS
  SELECT b.f,date_trunc('quarter',b.r) q,max(b.r) r FROM reps b SEMI JOIN focal f USING(f) GROUP BY 1,2")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE edges AS
  WITH use_dates AS (SELECT f,r FROM qlast UNION SELECT f,r0 FROM events),
  pairs AS (SELECT u.f,u.r,prev.r prev,cur.nh n0,old.nh n1 FROM use_dates u
    JOIN qlast prev ON prev.f=u.f AND prev.q=date_trunc('quarter',u.r)-INTERVAL 3 MONTH
    JOIN reps cur ON cur.f=u.f AND cur.r=u.r JOIN reps old ON old.f=u.f AND old.r=prev.r),
  overlap AS (SELECT p.f,p.r,count(*) n FROM pairs p JOIN own h ON h.f=p.f AND h.r=p.r
    JOIN own g ON g.f=p.f AND g.r=p.prev AND g.k=h.k GROUP BY p.f,p.r)
  SELECT p.f,p.r,coalesce(o.n,0)::DOUBLE/(p.n0+p.n1-coalesce(o.n,0)) jac FROM pairs p LEFT JOIN overlap o USING(f,r)")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE dynamic AS
  WITH origins AS (SELECT DISTINCT f,r0 FROM events),
  matched AS (SELECT o.f,o.r0,q.r FROM origins o JOIN qlast q ON q.f=o.f
    AND q.q>=date_trunc('quarter',o.r0)-INTERVAL 36 MONTH AND q.q<date_trunc('quarter',o.r0)
    UNION ALL SELECT f,r0,r0 FROM origins)
  SELECT m.f,m.r0,count(e.jac) n_pairs,avg(e.jac) mean_jaccard,min(e.jac) min_jaccard,
    count(e.jac)=13 AND avg(e.jac)<=0.95 AND min(e.jac)<=0.90 AS definite
  FROM matched m LEFT JOIN edges e USING(f,r) GROUP BY m.f,m.r0")
