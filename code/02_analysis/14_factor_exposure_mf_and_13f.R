# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/14_factor_exposure_mf_and_13f.R
# Purpose: Portfolio-level factor and characteristic exposure restoration
#          (Mkt, SMB, HML, log size, 2-digit SIC, systematic zeta^sys, and
#          un-demeaned zeta^res) in post-event and pre-event placebo windows for
#          CRSP active mutual funds and 13F institutions overall and by type
#          (Tables D.1 and D.2).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(duckdb); library(arrow); library(data.table); library(fixest)})

csc <- function(x, g1, g2, g3) {
  out <- numeric(nrow(x))
  for (i in seq_len(nrow(x))) {
    Om <- matrix(c(x$o11[i], x$o12[i], x$o13[i], x$o12[i], x$o22[i], x$o23[i], x$o13[i], x$o23[i], x$o33[i]), 3)
    Pm <- matrix(c(x$P11[i], x$P12[i], x$P13[i], x$P12[i], x$P22[i], x$P23[i], x$P13[i], x$P23[i], x$P33[i]), 3)
    a  <- Om %*% c(g1[i], g2[i], g3[i])
    qv <- Pm %*% a
    r  <- drop(t(a) %*% Pm %*% a)
    out[i] <- r - drop(t(qv) %*% solve(solve(Om) + Pm, qv))
  }
  out
}

pairs_7 <- list(
  mkt       = c("Nm",  "Dm"),
  smb       = c("Ns",  "Ds"),
  hml       = c("Nh",  "Dh"),
  size      = c("Nl",  "Dl"),
  ind       = c("NI",  "DI"),
  kappa_sys = c("Ncs", "Dcs"),
  kappa     = c("Ncj", "Dcj")
)

## ---- Part A: Active CRSP mutual funds (Table D.1 Rows 1-2) ------------------
cat("=== PART A: CRSP MUTUAL FUND FACTOR EXPOSURE RESTORATION ===\n")
pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(dx = (ash1 - ash0) * p0, x0 = ash0 * p0)]

em <- setDT(read_parquet(p_work("ev_mend.parquet")))
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j)]
bt <- setDT(read_parquet(p_work("betas.parquet")))
om <- setDT(read_parquet(p_work("omega.parquet")))
for (v in c("bm", "bs", "bh", "s2")) bt[, (v) := wins(get(v))]
bt[, lme := log(me)]

pos <- merge(pos, em, by = "eid")
pos <- merge(pos, bt[, .(m_end, k = permno, bm, bs, bh, s2, lme, sic2)], by = c("m_end", "k"))
tg  <- merge(merge(ev, em, by = "eid"),
             bt[, .(m_end, j = permno, bmj = bm, bsj = bs, bhj = bh, s2j = s2, lmej = lme, sic2j = sic2)],
             by = c("m_end", "j"))
pos <- merge(pos, tg[, .(eid, bmj, bsj, bhj, s2j, lmej, sic2j)], by = "eid")
pos <- pos[!is.na(lme) & !is.na(lmej) & s2 > 0]
pos[, Ik := as.integer(!is.na(sic2) & !is.na(sic2j) & sic2 == sic2j)]

pos[, `:=`(X0 = sum(x0), DX = sum(dx)), by = .(eid, f)]
pos <- pos[X0 > 0]
pos[, `:=`(alpha = DX / X0, v = x0 / X0)]
pos[, e := dx - alpha * x0]
pos[, `:=`(bmp = sum(v * bm), bsp = sum(v * bs), bhp = sum(v * bh),
           lmep = sum(v * lme), sI = sum(v * Ik)), by = .(eid, f)]

pos <- merge(pos, om, by = "m_end")
Ob <- function(b1, b2, b3, o) {
  cbind(o$o11 * b1 + o$o12 * b2 + o$o13 * b3,
        o$o12 * b1 + o$o22 * b2 + o$o23 * b3,
        o$o13 * b1 + o$o23 * b2 + o$o33 * b3)
}
gj <- Ob(pos$bmj, pos$bsj, pos$bhj, pos)
pos[, cj := bm * gj[, 1] + bs * gj[, 2] + bh * gj[, 3]]

fe <- pos[, .(
  eqv0 = eqv0[1], wj = wj[1], m_end = m_end[1],
  Em = sum(e * bm), Es = sum(e * bs), Eh = sum(e * bh),
  El = sum(e * lme), EI = sum(e * Ik),
  Nm = sum(e * bm) / eqv0[1], Ns = sum(e * bs) / eqv0[1],
  Nh = sum(e * bh) / eqv0[1], Nl = sum(e * lme) / eqv0[1],
  NI = sum(e * Ik) / eqv0[1], Ncj = sum(e * cj) / eqv0[1],
  qj1 = sum(bm * cj / s2), qj2 = sum(bs * cj / s2), qj3 = sum(bh * cj / s2), rj = sum(cj^2 / s2),
  gm = bmj[1] - bmp[1], gs = bsj[1] - bsp[1], gh = bhj[1] - bhp[1],
  gl = lmej[1] - lmep[1], gI = fifelse(!is.na(sic2j[1]), 1 - sI[1], NA_real_),
  P11 = sum(bm * bm / s2), P12 = sum(bm * bs / s2), P13 = sum(bm * bh / s2),
  P22 = sum(bs * bs / s2), P23 = sum(bs * bh / s2), P33 = sum(bh * bh / s2),
  bmj = bmj[1], bsj = bsj[1], bhj = bhj[1], bmp = bmp[1], bsp = bsp[1], bhp = bhp[1], s2j = s2j[1]
), by = .(eid, f)]
rm(pos); gc()

fe <- merge(fe, om, by = "m_end")
fe[, `:=`(
  cScj = csc(fe, bmj, bsj, bhj),
  cScs = csc(fe, gm, gs, gh)
)]
fe[, Ncs := (Em * (o11 * gm + o12 * gs + o13 * gh) +
             Es * (o12 * gm + o22 * gs + o23 * gh) +
             Eh * (o13 * gm + o23 * gs + o33 * gh)) / eqv0]
fe[, varJ := o11 * bmj^2 + o22 * bsj^2 + o33 * bhj^2 + 2 * (o12 * bmj * bsj + o13 * bmj * bhj + o23 * bsj * bhj) + s2j]
fe[, `:=`(Dm = wj * gm, Ds = wj * gs, Dh = wj * gh, Dl = wj * gl, DI = wj * gI,
          Dcs = wj * cScs, Dcj = wj * cScj, R2j = cScj / varJ)]
write_parquet(fe, p_work("fe_exposure.parquet"))

for (v in c("Nm", "Ns", "Nh", "Nl", "NI", "Ncs", "Ncj")) fe[, (v) := wins(get(v))]
mf_post <- list()
for (nm in names(pairs_7)) {
  mf_post[[nm]] <- bb_ols(fe, pairs_7[[nm]][1], pairs_7[[nm]][2], "eid")
  cat("\n== MF post", nm, "==\n"); print(bb_tab(mf_post[[nm]]))
}
cat(sprintf("MF post N = %d | holders = %d\n", nrow(fe), fe[wj > 0, .N]))

## MF Pre-announcement placebo (r_prev -> r0)
bt_w <- bt[!is.na(lme) & s2 > 0, .(permno, m_end, bm, bs, bh, s2, lme, sic2)]
tmpb <- p_work("bt_w.parquet")
write_parquet(bt_w, tmpb)

con_mf <- db_connect()
db_exec(con_mf, sprintf("ATTACH '%s' AS src (READ_ONLY)", p_work("iia.duckdb")))
db_exec(con_mf, sprintf("CREATE TABLE bt AS SELECT * FROM read_parquet('%s')", tmpb))
db_exec(con_mf, sprintf("CREATE TABLE em AS SELECT * FROM read_parquet('%s')", p_work("ev_mend.parquet")))
db_exec(con_mf, "CREATE TABLE tj AS
  SELECT ev.eid, ev.j, em.m_end, bt.bm bmj, bt.bs bsj, bt.bh bhj, bt.lme lmej, bt.sic2 sic2j
  FROM src.ev ev JOIN em USING (eid) JOIN bt ON bt.permno = ev.j AND bt.m_end = em.m_end
  WHERE bt.lme IS NOT NULL")
db_exec(con_mf, "CREATE TABLE fs_pre AS
  WITH rp AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, max(CAST(fr.r AS DATE)) AS rp
    FROM src.fea a JOIN src.fr fr ON fr.f = a.f
      AND CAST(fr.r AS DATE) < CAST(a.r0 AS DATE)
      AND CAST(fr.r AS DATE) >= CAST(a.r0 AS DATE) - INTERVAL 200 DAY
    WHERE fr.eqv > 0
    GROUP BY 1, 2, 3
  )
  SELECT rp.eid, rp.f, rp.rp, rp.r0, frp.eqv AS eqvp
  FROM rp JOIN src.fr frp ON frp.f = rp.f AND CAST(frp.r AS DATE) = rp.rp;
  CREATE TABLE need_mf AS
  SELECT DISTINCT f, rp AS r FROM fs_pre UNION SELECT DISTINCT f, r0 AS r FROM fs_pre;
  CREATE TABLE h_mf AS
  SELECT h.f, CAST(h.r AS DATE) AS r, h.k, h.ash
  FROM src.h h SEMI JOIN need_mf nf ON nf.f = h.f AND nf.r = CAST(h.r AS DATE);")

eids_mf <- db_query(con_mf, "SELECT DISTINCT eid FROM tj ORDER BY eid")$eid
chunks_mf <- split(eids_mf, ceiling(seq_along(eids_mf) / 200))
out_mf_pre <- vector("list", length(chunks_mf))
for (i in seq_along(chunks_mf)) {
  db_exec(con_mf, sprintf("CREATE OR REPLACE TEMP TABLE s AS SELECT * FROM fs_pre WHERE eid IN (%s)",
                          paste(chunks_mf[[i]], collapse = ",")))
  out_mf_pre[[i]] <- db_query(con_mf, "
    WITH hp AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_mf h ON h.f = s.f AND h.r = s.rp),
         h0 AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_mf h ON h.f = s.f AND h.r = s.r0),
         u  AS (SELECT coalesce(hp.eid, h0.eid) eid, coalesce(hp.f, h0.f) f, coalesce(hp.k, h0.k) k,
                       coalesce(hp.ash, 0) ashp, coalesce(h0.ash, 0) ash0
                FROM hp FULL OUTER JOIN h0 ON hp.eid = h0.eid AND hp.f = h0.f AND hp.k = h0.k),
         p  AS (SELECT u.*, mp.prc / mp.cfacshr pp, s.eqvp
                FROM u JOIN s USING (eid, f) JOIN tj USING (eid)
                JOIN src.msf mp ON mp.permno = u.k AND mp.mo = last_day(s.rp) AND mp.prc > 0 AND mp.cfacshr > 0
                JOIN src.msf m0 ON m0.permno = u.k AND m0.mo = last_day(s.r0) AND m0.prc > 0
                WHERE u.k <> tj.j),
         z  AS (SELECT p.eid, p.f, p.eqvp, p.ashp * p.pp xp, (p.ash0 - p.ashp) * p.pp dxp,
                       b.bm, b.bs, b.bh, b.lme,
                       CASE WHEN b.sic2 IS NOT NULL AND tj.sic2j IS NOT NULL AND b.sic2 = tj.sic2j THEN 1.0 ELSE 0.0 END AS Ik
                FROM p JOIN tj USING (eid) JOIN bt b ON b.permno = p.k AND b.m_end = tj.m_end)
    SELECT eid, f, max(eqvp) eqvp, sum(xp) Xp, sum(dxp) DXp,
           sum(xp * bm) SXm, sum(xp * bs) SXs, sum(xp * bh) SXh, sum(xp * lme) SXl, sum(xp * Ik) SXI,
           sum(dxp * bm) SDm, sum(dxp * bs) SDs, sum(dxp * bh) SDh, sum(dxp * lme) SDl, sum(dxp * Ik) SDI
    FROM z GROUP BY 1, 2")
}
dbDisconnect(con_mf, shutdown = TRUE)

fe_pre <- rbindlist(out_mf_pre)[Xp > 0 & eqvp > 0]
fe_pre <- merge(fe_pre, fe[, .(eid, f, Dm, Ds, Dh, Dl, DI, Dcs, Dcj,
                               o11, o12, o13, o22, o23, o33, bmj, bsj, bhj, gm, gs, gh)],
                by = c("eid", "f"))
fe_pre[, alphap := DXp / Xp]
fe_pre[, `:=`(Em = SDm - alphap * SXm, Es = SDs - alphap * SXs, Eh = SDh - alphap * SXh,
              El = SDl - alphap * SXl, EI = SDI - alphap * SXI)]
fe_pre[, `:=`(
  Nm  = wins(Em / eqvp), Ns = wins(Es / eqvp), Nh = wins(Eh / eqvp),
  Nl  = wins(El / eqvp), NI = wins(EI / eqvp),
  Ncs = wins((Em * (o11 * gm + o12 * gs + o13 * gh) +
              Es * (o12 * gm + o22 * gs + o23 * gh) +
              Eh * (o13 * gm + o23 * gs + o33 * gh)) / eqvp),
  Ncj = wins((Em * (o11 * bmj + o12 * bsj + o13 * bhj) +
              Es * (o12 * bmj + o22 * bsj + o23 * bhj) +
              Eh * (o13 * bmj + o23 * bsj + o33 * bhj)) / eqvp)
)]
mf_pre <- list()
for (nm in names(pairs_7)) {
  mf_pre[[nm]] <- bb_ols(fe_pre, pairs_7[[nm]][1], pairs_7[[nm]][2], "eid")
  cat("\n== MF pre", nm, "==\n"); print(bb_tab(mf_pre[[nm]]))
}
rm(fe, fe_pre, out_mf_pre); gc()

## ---- Part B: 13F institutions overall, pre-period, & by type (Tables D.1-D.2)
cat("\n=== PART B: 13F INSTITUTIONAL FACTOR EXPOSURE (OVERALL, PRE & BY TYPE) ===\n")
con <- db_connect()
db_exec(con, sprintf("ATTACH '%s' AS src (READ_ONLY)", p_work("iia13f_ky.duckdb")))
db_exec(con, sprintf("CREATE TABLE bt AS SELECT * FROM read_parquet('%s')", tmpb))
db_exec(con, sprintf("CREATE TABLE em AS SELECT * FROM read_parquet('%s')", p_work("ev_mend.parquet")))
db_exec(con, "CREATE TABLE fs AS
  SELECT eid, f, CAST(r0 AS DATE) AS r0, CAST(r1 AS DATE) AS r1, eqv0, wj
  FROM (SELECT *, row_number() OVER (PARTITION BY eid, (wj > 0) ORDER BY hash(f, eid)) rk FROM src.fes)
  WHERE wj > 0 OR rk <= 30;
  CREATE TABLE fs_pre AS
  WITH rp AS (
    SELECT a.eid, a.f, a.r0, max(CAST(fr.r AS DATE)) AS rp
    FROM fs a JOIN src.fr fr ON fr.f = a.f
      AND CAST(fr.r AS DATE) < a.r0
      AND CAST(fr.r AS DATE) >= a.r0 - INTERVAL 200 DAY
    WHERE fr.eqv > 0
    GROUP BY 1, 2, 3
  )
  SELECT rp.eid, rp.f, rp.rp, rp.r0, frp.eqv AS eqvp
  FROM rp JOIN src.fr frp ON frp.f = rp.f AND CAST(frp.r AS DATE) = rp.rp;
  CREATE TABLE need_13f AS
  SELECT DISTINCT f, r0 AS r FROM fs
  UNION SELECT DISTINCT f, r1 AS r FROM fs
  UNION SELECT DISTINCT f, rp AS r FROM fs_pre;
  CREATE TABLE h_13f AS
  SELECT h.f, CAST(h.r AS DATE) AS r, h.k, h.ash
  FROM src.h h SEMI JOIN need_13f nf ON nf.f = h.f AND nf.r = CAST(h.r AS DATE);")
db_exec(con, "CREATE TABLE tj AS
  SELECT ev.eid, ev.j, em.m_end, bt.bm bmj, bt.bs bsj, bt.bh bhj, bt.lme lmej, bt.sic2 sic2j
  FROM src.ev ev JOIN em USING (eid) JOIN bt ON bt.permno = ev.j AND bt.m_end = em.m_end
  WHERE bt.lme IS NOT NULL")

eids   <- db_query(con, "SELECT DISTINCT eid FROM tj ORDER BY eid")$eid
chunks <- split(eids, ceiling(seq_along(eids) / 200))
out    <- vector("list", length(chunks))
for (i in seq_along(chunks)) {
  db_exec(con, sprintf("CREATE OR REPLACE TEMP TABLE s AS SELECT * FROM fs WHERE eid IN (%s)",
                       paste(chunks[[i]], collapse = ",")))
  out[[i]] <- db_query(con, "
    WITH h0 AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_13f h ON h.f = s.f AND h.r = s.r0),
         h1 AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_13f h ON h.f = s.f AND h.r = s.r1),
         u  AS (SELECT coalesce(h0.eid, h1.eid) eid, coalesce(h0.f, h1.f) f, coalesce(h0.k, h1.k) k,
                       coalesce(h0.ash, 0) ash0, coalesce(h1.ash, 0) ash1
                FROM h0 FULL OUTER JOIN h1 ON h0.eid = h1.eid AND h0.f = h1.f AND h0.k = h1.k),
         p  AS (SELECT u.*, m0.prc / m0.cfacshr p0
                FROM u JOIN s USING (eid, f) JOIN tj USING (eid)
                JOIN src.msf m0 ON m0.permno = u.k AND m0.mo = last_day(s.r0) AND m0.prc > 0 AND m0.cfacshr > 0
                JOIN src.msf m1 ON m1.permno = u.k AND m1.mo = last_day(s.r1) AND m1.prc > 0
                WHERE u.k <> tj.j),
         z  AS (SELECT p.eid, p.f, p.ash0 * p.p0 x0, (p.ash1 - p.ash0) * p.p0 dx,
                       b.bm, b.bs, b.bh, b.s2, b.lme,
                       CASE WHEN b.sic2 IS NOT NULL AND tj.sic2j IS NOT NULL AND b.sic2 = tj.sic2j THEN 1.0 ELSE 0.0 END AS Ik
                FROM p JOIN tj USING (eid) JOIN bt b ON b.permno = p.k AND b.m_end = tj.m_end)
    SELECT eid, f, sum(x0) X0, sum(dx) DX,
           sum(x0 * bm) SXm, sum(x0 * bs) SXs, sum(x0 * bh) SXh, sum(x0 * lme) SXl, sum(x0 * Ik) SXI,
           sum(dx * bm) SDm, sum(dx * bs) SDs, sum(dx * bh) SDh, sum(dx * lme) SDl, sum(dx * Ik) SDI,
           sum(bm * bm / s2) P11, sum(bm * bs / s2) P12, sum(bm * bh / s2) P13,
           sum(bs * bs / s2) P22, sum(bs * bh / s2) P23, sum(bh * bh / s2) P33
    FROM z GROUP BY 1, 2")
}
A <- rbindlist(out)
write_parquet(A, p_work("expagg_13f_post.parquet"))

## 13F pre-announcement placebo (r_prev -> r0)
out_pre <- vector("list", length(chunks))
for (i in seq_along(chunks)) {
  db_exec(con, sprintf("CREATE OR REPLACE TEMP TABLE s AS SELECT * FROM fs_pre WHERE eid IN (%s)",
                       paste(chunks[[i]], collapse = ",")))
  out_pre[[i]] <- db_query(con, "
    WITH hp AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_13f h ON h.f = s.f AND h.r = s.rp),
         h0 AS (SELECT s.eid, s.f, h.k, h.ash FROM s JOIN h_13f h ON h.f = s.f AND h.r = s.r0),
         u  AS (SELECT coalesce(hp.eid, h0.eid) eid, coalesce(hp.f, h0.f) f, coalesce(hp.k, h0.k) k,
                       coalesce(hp.ash, 0) ashp, coalesce(h0.ash, 0) ash0
                FROM hp FULL OUTER JOIN h0 ON hp.eid = h0.eid AND hp.f = h0.f AND hp.k = h0.k),
         p  AS (SELECT u.*, mp.prc / mp.cfacshr pp, s.eqvp
                FROM u JOIN s USING (eid, f) JOIN tj USING (eid)
                JOIN src.msf mp ON mp.permno = u.k AND mp.mo = last_day(s.rp) AND mp.prc > 0 AND mp.cfacshr > 0
                JOIN src.msf m0 ON m0.permno = u.k AND m0.mo = last_day(s.r0) AND m0.prc > 0
                WHERE u.k <> tj.j),
         z  AS (SELECT p.eid, p.f, p.eqvp, p.ashp * p.pp xp, (p.ash0 - p.ashp) * p.pp dxp,
                       b.bm, b.bs, b.bh, b.lme,
                       CASE WHEN b.sic2 IS NOT NULL AND tj.sic2j IS NOT NULL AND b.sic2 = tj.sic2j THEN 1.0 ELSE 0.0 END AS Ik
                FROM p JOIN tj USING (eid) JOIN bt b ON b.permno = p.k AND b.m_end = tj.m_end)
    SELECT eid, f, max(eqvp) eqvp, sum(xp) Xp, sum(dxp) DXp,
           sum(xp * bm) SXm, sum(xp * bs) SXs, sum(xp * bh) SXh, sum(xp * lme) SXl, sum(xp * Ik) SXI,
           sum(dxp * bm) SDm, sum(dxp * bs) SDs, sum(dxp * bh) SDh, sum(dxp * lme) SDl, sum(dxp * Ik) SDI
    FROM z GROUP BY 1, 2")
}
A_pre <- rbindlist(out_pre)

fsd <- db_query(con, "SELECT eid, f, eqv0, wj FROM fs")
tjd <- db_query(con, "SELECT * FROM tj")
typ <- db_query(con, "SELECT mgrno, mode(typecode ORDER BY rdate DESC, fdate DESC, typecode) typecode
                      FROM read_parquet('{WRDS}/tr_13f/s34type1/*.parquet')
                      WHERE rdate >= '2001-06-30' GROUP BY 1")
dbDisconnect(con, shutdown = TRUE)
unlink(tmpb)

d <- merge(merge(merge(A, fsd, by = c("eid", "f")), tjd, by = "eid"), om, by = "m_end")[X0 > 0]
d[, `:=`(alpha = DX / X0, bmp = SXm / X0, bsp = SXs / X0, bhp = SXh / X0,
         lmep = SXl / X0, sI = SXI / X0)]
d[, `:=`(gm = bmj - bmp, gs = bsj - bsp, gh = bhj - bhp,
         gl = lmej - lmep, gI = fifelse(!is.na(sic2j), 1 - sI, NA_real_))]
d[, `:=`(Em = SDm - alpha * SXm, Es = SDs - alpha * SXs, Eh = SDh - alpha * SXh,
         El = SDl - alpha * SXl, EI = SDI - alpha * SXI)]

d[, `:=`(
  Dm  = wj * gm, Ds = wj * gs, Dh = wj * gh, Dl = wj * gl, DI = wj * gI,
  Dcs = wj * csc(d, gm, gs, gh),
  Dcj = wj * csc(d, bmj, bsj, bhj),
  Nm  = Em / eqv0, Ns = Es / eqv0, Nh = Eh / eqv0, Nl = El / eqv0, NI = EI / eqv0,
  Ncs = (Em * (o11 * gm + o12 * gs + o13 * gh) +
         Es * (o12 * gm + o22 * gs + o23 * gh) +
         Eh * (o13 * gm + o23 * gs + o33 * gh)) / eqv0,
  Ncj = (Em * (o11 * bmj + o12 * bsj + o13 * bhj) +
         Es * (o12 * bmj + o22 * bsj + o23 * bhj) +
         Eh * (o13 * bmj + o23 * bsj + o33 * bhj)) / eqv0
)]
for (v in c("Nm", "Ns", "Nh", "Nl", "NI", "Ncs", "Ncj")) d[, (v) := wins(get(v))]

typ[, mgrno := as.numeric(mgrno)]
d[, mgrno := as.numeric(f %/% 100)]
d <- merge(d, typ, by = "mgrno", all.x = TRUE)
d[, tg := fifelse(typecode %in% 3, "invco",
          fifelse(typecode %in% 4, "adviser",
          fifelse(typecode %in% c(1, 2), "bank_ins", "other")))]
d[, eid_tg := .GRP, by = .(eid, tg)]

f13_post <- list(); f13_type <- list()
for (nm in names(pairs_7)) {
  f13_post[[nm]] <- bb_ols(d, pairs_7[[nm]][1], pairs_7[[nm]][2], "eid")
  x <- copy(d); Dv <- pairs_7[[nm]][2]; vs <- character(0)
  for (g in c("invco", "adviser", "bank_ins", "other")) {
    v <- paste0(Dv, "_", g); x[, (v) := get(Dv) * (tg == g)]; vs <- c(vs, v)
  }
  f13_type[[nm]] <- bb_ols(x, pairs_7[[nm]][1], vs, "eid_tg", cl = "eid")
  cat("\n== 13F post", nm, "(overall) ==\n"); print(bb_tab(f13_post[[nm]]))
  cat("== 13F post", nm, "(by type) ==\n");   print(bb_tab(f13_type[[nm]]))
}

d_pre <- merge(A_pre[Xp > 0 & eqvp > 0],
               d[, .(eid, f, Dm, Ds, Dh, Dl, DI, Dcs, Dcj,
                     o11, o12, o13, o22, o23, o33, bmj, bsj, bhj, gm, gs, gh)],
               by = c("eid", "f"))
d_pre[, alphap := DXp / Xp]
d_pre[, `:=`(Em = SDm - alphap * SXm, Es = SDs - alphap * SXs, Eh = SDh - alphap * SXh,
             El = SDl - alphap * SXl, EI = SDI - alphap * SXI)]
d_pre[, `:=`(
  Nm  = wins(Em / eqvp), Ns = wins(Es / eqvp), Nh = wins(Eh / eqvp),
  Nl  = wins(El / eqvp), NI = wins(EI / eqvp),
  Ncs = wins((Em * (o11 * gm + o12 * gs + o13 * gh) +
              Es * (o12 * gm + o22 * gs + o23 * gh) +
              Eh * (o13 * gm + o23 * gs + o33 * gh)) / eqvp),
  Ncj = wins((Em * (o11 * bmj + o12 * bsj + o13 * bhj) +
              Es * (o12 * bmj + o22 * bsj + o23 * bhj) +
              Eh * (o13 * bmj + o23 * bsj + o33 * bhj)) / eqvp)
)]
f13_pre <- list()
for (nm in names(pairs_7)) {
  f13_pre[[nm]] <- bb_ols(d_pre, pairs_7[[nm]][1], pairs_7[[nm]][2], "eid")
  cat("\n== 13F pre", nm, "==\n"); print(bb_tab(f13_pre[[nm]]))
}

type_counts <- d[wj > 0, .N, by = tg][order(match(tg, c("invco", "adviser", "bank_ins", "other")))]
cat("\n13F holder counts by institution type:\n"); print(type_counts)
cat(sprintf("13F totals: n_post = %d | n_hold = %d | n_pre = %d\n", nrow(d), d[wj > 0, .N], nrow(d_pre)))

strip_draws <- function(L) lapply(L, function(r) { r$draws <- NULL; r })
saveRDS(list(
  mf_post     = strip_draws(mf_post),
  mf_pre      = strip_draws(mf_pre),
  f13_post    = strip_draws(f13_post),
  f13_pre     = strip_draws(f13_pre),
  f13_type    = strip_draws(f13_type),
  type_counts = type_counts
), p_work("res_14_factor_exposure.rds"))
