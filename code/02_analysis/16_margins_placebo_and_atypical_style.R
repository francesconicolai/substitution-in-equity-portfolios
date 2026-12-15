# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/16_margins_placebo_and_atypical_style.R
# Purpose: Decompose portfolio-level exposure restoration into existing vs. new
#          stocks (Slide m-13f), factor betas vs. non-factor placebos including
#          random 50/50 coin flip (Slide m-plac), atypical-target sign flip
#          (Slide m-atyp), and style horse race (Slide a-style).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

## 1. Strictly pre-event fund styles (2-year holdings, 3-year initiations) and firm age
con <- db_connect("iia.duckdb", read_only = TRUE)
all_p_msf <- sort(db_query(con, "SELECT DISTINCT permno FROM msf ORDER BY permno")$permno)
coin_tbl  <- data.table(permno = all_p_msf)
for (sd_ in 1:5) {
  set.seed(sd_)
  coin_tbl[, (paste0("z", sd_)) := sample(0:1, .N, replace = TRUE)]
}
duckdb_register(con, "coins", coin_tbl)

pre_styles <- db_query(con, sprintf("
  WITH bt AS (
    SELECT last_day(CAST(m_end AS DATE)) AS mo, permno AS k, bm, bs, bh
    FROM read_parquet('%s')
    WHERE bm IS NOT NULL AND bs IS NOT NULL AND bh IS NOT NULL
  ),
  cq AS (
    SELECT last_day(CAST(mo AS DATE)) AS mo, permno AS k, q_lme, q_bm, q_op, q_mom
    FROM read_parquet('%s')
  ),
  fea_u AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, e.j
    FROM read_parquet('%s') a
    JOIN read_parquet('%s') e ON e.eid = a.eid
  ),
  rep_port AS (
    SELECT h.f, CAST(h.r AS DATE) AS r,
           sum(h.mv) AS mv_all,
           sum(h.mv * bt.bm) AS s_bm, sum(CASE WHEN bt.bm IS NOT NULL THEN h.mv END) AS mv_bm,
           sum(h.mv * bt.bs) AS s_bs, sum(CASE WHEN bt.bs IS NOT NULL THEN h.mv END) AS mv_bs,
           sum(h.mv * bt.bh) AS s_bh, sum(CASE WHEN bt.bh IS NOT NULL THEN h.mv END) AS mv_bh,
           sum(h.mv * cq.q_lme) AS s_qlme, sum(CASE WHEN cq.q_lme IS NOT NULL THEN h.mv END) AS mv_qlme,
           sum(h.mv * cq.q_bm)  AS s_qbm,  sum(CASE WHEN cq.q_bm  IS NOT NULL THEN h.mv END) AS mv_qbm,
           sum(h.mv * cq.q_op)  AS s_qop,  sum(CASE WHEN cq.q_op  IS NOT NULL THEN h.mv END) AS mv_qop,
           sum(h.mv * cq.q_mom) AS s_qmom, sum(CASE WHEN cq.q_mom IS NOT NULL THEN h.mv END) AS mv_qmom,
           sum(h.mv * cn.z1) AS s_z1, sum(h.mv * cn.z2) AS s_z2, sum(h.mv * cn.z3) AS s_z3,
           sum(h.mv * cn.z4) AS s_z4, sum(h.mv * cn.z5) AS s_z5
    FROM h
    LEFT JOIN bt ON bt.k = h.k AND bt.mo = last_day(CAST(h.r AS DATE))
    LEFT JOIN cq ON cq.k = h.k AND cq.mo = last_day(CAST(h.r AS DATE))
    LEFT JOIN coins cn ON cn.permno = h.k
    WHERE h.mv > 0
    GROUP BY h.f, CAST(h.r AS DATE)
  ),
  tgt_in_rep AS (
    SELECT a.eid, a.f, CAST(h.r AS DATE) AS r, h.mv AS j_mv,
           bt.bm AS j_bm, bt.bs AS j_bs, bt.bh AS j_bh,
           cq.q_lme AS j_qlme, cq.q_bm AS j_qbm, cq.q_op AS j_qop, cq.q_mom AS j_qmom,
           cn.z1 AS j_z1, cn.z2 AS j_z2, cn.z3 AS j_z3, cn.z4 AS j_z4, cn.z5 AS j_z5
    FROM fea_u a
    JOIN h ON h.f = a.f AND h.k = a.j AND CAST(h.r AS DATE) < a.r0 AND CAST(h.r AS DATE) >= a.r0 - INTERVAL 730 DAY AND h.mv > 0
    LEFT JOIN bt ON bt.k = h.k AND bt.mo = last_day(CAST(h.r AS DATE))
    LEFT JOIN cq ON cq.k = h.k AND cq.mo = last_day(CAST(h.r AS DATE))
    LEFT JOIN coins cn ON cn.permno = h.k
  ),
  rep_dates AS (
    SELECT f, CAST(r AS DATE) AS r,
           lag(CAST(r AS DATE)) OVER (PARTITION BY f ORDER BY CAST(r AS DATE)) AS r_prev
    FROM (SELECT DISTINCT f, r FROM h)
  ),
  hist_entries AS (
    SELECT d.f, d.r, h1.k, h1.mv
    FROM rep_dates d
    JOIN h h1 ON h1.f = d.f AND CAST(h1.r AS DATE) = d.r AND h1.mv > 0
    LEFT JOIN h h0 ON h0.f = d.f AND CAST(h0.r AS DATE) = d.r_prev AND h0.k = h1.k
    WHERE d.r_prev IS NOT NULL AND (d.r - d.r_prev) <= 200 AND h0.k IS NULL
  ),
  rep_init AS (
    SELECT e.f, e.r,
           sum(e.mv * bt.bm) / nullif(sum(CASE WHEN bt.bm IS NOT NULL THEN e.mv END), 0) AS i_bm,
           sum(e.mv * bt.bs) / nullif(sum(CASE WHEN bt.bs IS NOT NULL THEN e.mv END), 0) AS i_bs,
           sum(e.mv * bt.bh) / nullif(sum(CASE WHEN bt.bh IS NOT NULL THEN e.mv END), 0) AS i_bh,
           sum(e.mv * cq.q_lme) / nullif(sum(CASE WHEN cq.q_lme IS NOT NULL THEN e.mv END), 0) AS i_qlme,
           sum(e.mv * cq.q_bm)  / nullif(sum(CASE WHEN cq.q_bm  IS NOT NULL THEN e.mv END), 0) AS i_qbm,
           sum(e.mv * cq.q_op)  / nullif(sum(CASE WHEN cq.q_op  IS NOT NULL THEN e.mv END), 0) AS i_qop,
           sum(e.mv * cq.q_mom) / nullif(sum(CASE WHEN cq.q_mom IS NOT NULL THEN e.mv END), 0) AS i_qmom
    FROM hist_entries e
    LEFT JOIN bt ON bt.k = e.k AND bt.mo = last_day(e.r)
    LEFT JOIN cq ON cq.k = e.k AND cq.mo = last_day(e.r)
    GROUP BY e.f, e.r
  )
  SELECT a.eid, a.f,
         avg((rp.s_bm - coalesce(CASE WHEN t.j_bm IS NOT NULL THEN t.j_mv * t.j_bm END, 0)) /
             nullif(rp.mv_bm - coalesce(CASE WHEN t.j_bm IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_bm,
         avg((rp.s_bs - coalesce(CASE WHEN t.j_bs IS NOT NULL THEN t.j_mv * t.j_bs END, 0)) /
             nullif(rp.mv_bs - coalesce(CASE WHEN t.j_bs IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_bs,
         avg((rp.s_bh - coalesce(CASE WHEN t.j_bh IS NOT NULL THEN t.j_mv * t.j_bh END, 0)) /
             nullif(rp.mv_bh - coalesce(CASE WHEN t.j_bh IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_bh,
         avg((rp.s_qlme - coalesce(CASE WHEN t.j_qlme IS NOT NULL THEN t.j_mv * t.j_qlme END, 0)) /
             nullif(rp.mv_qlme - coalesce(CASE WHEN t.j_qlme IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_qlme,
         avg((rp.s_qbm - coalesce(CASE WHEN t.j_qbm IS NOT NULL THEN t.j_mv * t.j_qbm END, 0)) /
             nullif(rp.mv_qbm - coalesce(CASE WHEN t.j_qbm IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_qbm,
         avg((rp.s_qop - coalesce(CASE WHEN t.j_qop IS NOT NULL THEN t.j_mv * t.j_qop END, 0)) /
             nullif(rp.mv_qop - coalesce(CASE WHEN t.j_qop IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_qop,
         avg((rp.s_qmom - coalesce(CASE WHEN t.j_qmom IS NOT NULL THEN t.j_mv * t.j_qmom END, 0)) /
             nullif(rp.mv_qmom - coalesce(CASE WHEN t.j_qmom IS NOT NULL THEN t.j_mv END, 0), 0)) AS pre_qmom,
         avg((rp.s_z1 - coalesce(t.j_mv * t.j_z1, 0)) / nullif(rp.mv_all - coalesce(t.j_mv, 0), 0)) AS pre_z1,
         avg((rp.s_z2 - coalesce(t.j_mv * t.j_z2, 0)) / nullif(rp.mv_all - coalesce(t.j_mv, 0), 0)) AS pre_z2,
         avg((rp.s_z3 - coalesce(t.j_mv * t.j_z3, 0)) / nullif(rp.mv_all - coalesce(t.j_mv, 0), 0)) AS pre_z3,
         avg((rp.s_z4 - coalesce(t.j_mv * t.j_z4, 0)) / nullif(rp.mv_all - coalesce(t.j_mv, 0), 0)) AS pre_z4,
         avg((rp.s_z5 - coalesce(t.j_mv * t.j_z5, 0)) / nullif(rp.mv_all - coalesce(t.j_mv, 0), 0)) AS pre_z5,
         avg(ri.i_bm)   AS ini_bm,   avg(ri.i_bs)   AS ini_bs,   avg(ri.i_bh)   AS ini_bh,
         avg(ri.i_qlme) AS ini_qlme, avg(ri.i_qbm)  AS ini_qbm,  avg(ri.i_qop)  AS ini_qop,  avg(ri.i_qmom) AS ini_qmom
  FROM fea_u a
  LEFT JOIN rep_port rp ON rp.f = a.f AND rp.r < a.r0 AND rp.r >= a.r0 - INTERVAL 730 DAY
  LEFT JOIN tgt_in_rep t ON t.eid = a.eid AND t.f = a.f AND t.r = rp.r
  LEFT JOIN rep_init ri ON ri.f = a.f AND ri.r < a.r0 AND ri.r >= a.r0 - INTERVAL 1095 DAY
  GROUP BY a.eid, a.f
", p_work("betas.parquet"), p_work("char_q.parquet"), p_work("t_fea.parquet"), p_work("ev.parquet")))

age_dt <- db_query(con, "SELECT permno, min(CAST(mo AS DATE)) AS first_mo FROM msf GROUP BY permno")
dbDisconnect(con, shutdown = TRUE)

## 2. Assemble position-level characteristics, factor betas, and placebos
pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(dx = (ash1 - ash0) * p0, x0 = ash0 * p0)]
pos[, `:=`(X0 = sum(x0), DX = sum(dx)), by = .(eid, f)]
pos <- pos[X0 > 0 & eqv0 > 0]
pos[, `:=`(v = x0 / X0, alpha = DX / X0)]
pos[, e := dx - alpha * x0]
pos[, `:=`(is_exist = as.integer(ash0 > 0 & ash1 > 0),
           is_entry = as.integer(ash0 == 0 & ash1 > 0))]

fa <- setDT(read_parquet(p_work("fattr.parquet")))[, .(f, lipper)]
em <- setDT(read_parquet(p_work("ev_mend.parquet")))
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A))]
bt <- setDT(read_parquet(p_work("betas.parquet")))
for (v in c("bm", "bs", "bh", "s2")) bt[, (v) := wins(get(v))]
bt[, ivol := sqrt(pmax(s2, 0))]

pos <- merge(pos, fa, by = "f", all.x = TRUE)
pos <- merge(pos, em, by = "eid")
pos <- merge(pos, bt[, .(m_end, k = permno, bm, bs, bh, ivol)], by = c("m_end", "k"))
tg  <- merge(merge(ev, em, by = "eid"),
             bt[, .(m_end, j = permno, j_bm = bm, j_bs = bs, j_bh = bh, j_ivol = ivol)],
             by = c("m_end", "j"))
pos <- merge(pos, tg[, .(eid, j, A, j_bm, j_bs, j_bh, j_ivol)], by = "eid")

msf_p <- setDT(read_parquet(p_work("t_msf.parquet")))[, .(permno, mo = as.IDate(mo), prc = abs(prc))]
ev[, mo := as.IDate(format(A, "%Y-%m-01")) - 1L]
pj <- merge(ev[, .(eid, j, mo)], msf_p, by.x = c("j", "mo"), by.y = c("permno", "mo"), all.x = TRUE)
pj[, j_lp := fifelse(prc > 0, log(prc), NA_real_)]
pos[, lp := fifelse(p0 > 0, log(p0), NA_real_)]
pos <- merge(pos, pj[, .(eid, mo, j_lp)], by = "eid", all.x = TRUE)

age_dt[, first_mo := as.IDate(first_mo)]
pos <- merge(pos, age_dt, by.x = "k", by.y = "permno", all.x = TRUE)
pos[, lage := log(pmax(as.numeric(mo - first_mo) / 365.25, 0.25))]
pos[, first_mo := NULL]
tj_age <- merge(ev[, .(eid, j, mo)], age_dt, by.x = "j", by.y = "permno", all.x = TRUE)
tj_age[, j_lage := log(pmax(as.numeric(mo - first_mo) / 365.25, 0.25))]
pos <- merge(pos, tj_age[, .(eid, j_lage)], by = "eid", all.x = TRUE)

cq  <- setDT(read_parquet(p_work("char_q.parquet")))[, .(permno, mo = as.IDate(mo), qlme = q_lme, qbm = q_bm, qop = q_op, qmom = q_mom)]
pos <- merge(pos, cq, by.x = c("k", "mo"), by.y = c("permno", "mo"), all.x = TRUE)
cqj <- copy(cq); setnames(cqj, c("qlme", "qbm", "qop", "qmom"), c("j_qlme", "j_qbm", "j_qop", "j_qmom"))
tj  <- merge(ev[, .(eid, j, mo)], cqj, by.x = c("j", "mo"), by.y = c("permno", "mo"), all.x = TRUE)
pos <- merge(pos, tj[, .(eid, j_qlme, j_qbm, j_qop, j_qmom)], by = "eid", all.x = TRUE)

## 3. Random 50/50 coin-flip placebo per permno averaged over seeds 1..5 (Slide m-plac & Eq. 8 check)
all_p <- sort(unique(c(pos$k, pos$j)))
seed_res <- rbindlist(lapply(1:5, function(sd_) {
  set.seed(sd_)
  coin <- data.table(permno = all_p, z = sample(0:1, length(all_p), replace = TRUE))
  pos[, `:=`(zk_tmp = coin[match(k, permno), z], zj_tmp = coin[match(j, permno), z])]
  pos[, `:=`(v_zk = v * zk_tmp, e_zk = e * zk_tmp)]
  a_r <- pos[, .(
    eqv0 = eqv0[1L], wj = wj[1L], zj = zj_tmp[1L],
    zp = sum(v_zk), se = sum(e), sez = sum(e_zk)
  ), by = .(eid, f)]
  a_r[, Nz := (sez - zp * se) / eqv0]
  a_r[, `:=`(Nz = wins(Nz), D = wj * (zj - zp))]
  m <- feols(Nz ~ D | eid, a_r, cluster = ~ eid + f)

  # Eq. (8) typical/atypical split on the leave-j-out coin-flip placebo (with & without gap_pre)
  zcol_msf <- paste0("z", sd_)
  pcol_msf <- paste0("pre_z", sd_)
  z_vec    <- coin_tbl[[zcol_msf]]
  pos[, `:=`(zk_m = z_vec[match(k, coin_tbl$permno)], zj_m = z_vec[match(j, coin_tbl$permno)])]
  pos[, `:=`(v_zm = v * zk_m, e_zm = e * zk_m)]
  a_f <- pos[, .(
    eqv0 = eqv0[1L], wj = wj[1L], zj = zj_m[1L],
    zp = sum(v_zm), se = sum(e), sez = sum(e_zm)
  ), by = .(eid, f)]
  a_f <- merge(a_f, pre_styles[, .(eid, f, prez = get(pcol_msf))], by = c("eid", "f"))[!is.na(prez)]
  a_f[, `:=`(Nz = wins((sez - zp * se) / eqv0), gap_j = zj - zp, gap_pre = prez - zp)]
  a_f[, `:=`(D = wj * gap_j, atyp = as.integer((gap_j * gap_pre) < 0))]
  a_f[, `:=`(D_typ = D * (1 - atyp), D_atyp = D * atyp)]
  m0 <- feols(Nz ~ D_typ + D_atyp + atyp | eid, a_f, cluster = ~ eid + f)
  m1 <- feols(Nz ~ D_typ + D_atyp + atyp + gap_pre | eid, a_f, cluster = ~ eid + f)

  data.table(seed = sd_, est = coef(m)[["D"]], se = se(m)[["D"]],
             typ_no_drift = coef(m0)[["D_typ"]], atyp_no_drift = coef(m0)[["D_atyp"]],
             typ_drift = coef(m1)[["D_typ"]], typ_drift_se = se(m1)[["D_typ"]],
             atyp_drift = coef(m1)[["D_atyp"]], atyp_drift_se = se(m1)[["D_atyp"]])
}))
pos[, c("zk_tmp", "zj_tmp", "v_zk", "e_zk", "zk_m", "zj_m", "v_zm", "e_zm") := NULL]
rm(coin_tbl)
rand_out <- list(
  est = mean(seed_res$est), se = mean(seed_res$se),
  eq8_no_drift = c(typ = mean(seed_res$typ_no_drift), atyp = mean(seed_res$atyp_no_drift)),
  eq8_drift    = c(typ = mean(seed_res$typ_drift), typ_se = mean(seed_res$typ_drift_se),
                   atyp = mean(seed_res$atyp_drift), atyp_se = mean(seed_res$atyp_drift_se)),
  seeds = seed_res
)
saveRDS(rand_out, p_work("slide_placebo_rand.rds"))
cat(sprintf("Random coin-flip placebo (5 seeds): est = %.3f (se = %.3f)\n", rand_out$est, rand_out$se))
cat(sprintf("Eq. (8) coin-flip split (5 seeds): uncontrolled typ=%.3f, atyp=%.3f | drift-controlled typ=%.3f(%.3f), atyp=%.3f(%.3f)\n",
            rand_out$eq8_no_drift[["typ"]], rand_out$eq8_no_drift[["atyp"]],
            rand_out$eq8_drift[["typ"]], rand_out$eq8_drift[["typ_se"]],
            rand_out$eq8_drift[["atyp"]], rand_out$eq8_drift[["atyp_se"]]))

## 4. Fund-event aggregates for margins, placebos, atypical flip, and style horse race
vars_all <- c("bm", "bs", "bh", "qlme", "qbm", "qop", "qmom", "ivol", "lp", "lage")
agg <- pos[, .(eqv0 = eqv0[1L], wj = wj[1L], lipper = lipper[1L]), by = .(eid, f)]
for (z in vars_all) {
  jz <- paste0("j_", z)
  sub <- pos[!is.na(get(z)), .(eid, f, eqv0, v, e, is_exist, is_entry,
                               zv = get(z), jv = get(jz))]
  sub[, `:=`(vz = v * zv, ez = e * zv,
             e_ex = e * is_exist, ez_ex = e * zv * is_exist,
             e_en = e * is_entry, ez_en = e * zv * is_entry)]
  g <- sub[, .(
    sv = sum(v), svz = sum(vz), jval = jv[1L],
    se = sum(e), sez = sum(ez),
    se_ex = sum(e_ex), sez_ex = sum(ez_ex),
    se_en = sum(e_en), sez_en = sum(ez_en),
    eqv0 = eqv0[1L]
  ), by = .(eid, f)]
  g[, `:=`(pz = NA_real_, Nz = NA_real_, Nex = NA_real_, Nent = NA_real_)]
  g[sv > 0, `:=`(
    pz   = svz / sv,
    Nz   = (sez    - (svz / sv) * se)    / eqv0,
    Nex  = (sez_ex - (svz / sv) * se_ex) / eqv0,
    Nent = (sez_en - (svz / sv) * se_en) / eqv0
  )]
  keep_cols <- c("eid", "f", "pz", "jval", "Nz", "Nex", "Nent")
  g <- g[, ..keep_cols]
  setnames(g, c("pz", "jval", "Nz", "Nex", "Nent"),
           paste0(c("p_", "j_", "N_", "Nex_", "Nent_"), z))
  agg <- merge(agg, g, by = c("eid", "f"), all.x = TRUE)
  rm(sub, g)
}
rm(pos); gc()

agg <- merge(agg, pre_styles, by = c("eid", "f"), all.x = TRUE)
for (z in vars_all) {
  pz <- paste0("p_", z)
  agg[!is.na(lipper) & !is.na(get(pz)), `:=`(csum = sum(get(pz)), cn = .N), by = .(eid, lipper)]
  agg[, (paste0("bch_", z)) := fifelse(!is.na(lipper) & !is.na(get(pz)) & cn > 1, (csum - get(pz)) / (cn - 1), NA_real_)]
  agg[, c("csum", "cn") := NULL]
  for (pf in c("N_", "Nex_", "Nent_")) agg[, (paste0(pf, z)) := wins(get(paste0(pf, z)))]
}

## 5. Slide m-13f: Existing vs. new stocks
m_vars <- c("bm", "bh", "bs", "qbm", "qop", "qmom")
m_labs <- c("Market beta", "Value beta (HML)", "Size beta (SMB)", "Book-to-market", "Profitability", "Momentum")
dt_marg <- rbindlist(lapply(seq_along(m_vars), function(i) {
  z <- m_vars[i]
  d <- agg[!is.na(get(paste0("N_", z))) & !is.na(get(paste0("j_", z))) & !is.na(get(paste0("p_", z)))]
  d[, `:=`(y_ex = get(paste0("Nex_", z)), y_ent = get(paste0("Nent_", z)),
           D = wj * (get(paste0("j_", z)) - get(paste0("p_", z))))]
  m_ex  <- feols(y_ex  ~ D | eid, d, cluster = ~ eid + f)
  m_ent <- feols(y_ent ~ D | eid, d, cluster = ~ eid + f)
  rbind(
    data.table(code = z, label = m_labs[i], margin = "Existing stocks", est = coef(m_ex)[["D"]],  se = se(m_ex)[["D"]]),
    data.table(code = z, label = m_labs[i], margin = "New stocks",      est = coef(m_ent)[["D"]], se = se(m_ent)[["D"]])
  )
}))

## 6. Slide m-plac: Betas vs. placebos
p_vars <- c("bm", "bh", "bs", "ivol", "lp", "lage")
p_labs <- c("Market beta", "Value beta (HML)", "Size beta (SMB)", "Idiosyncratic vol.", "Log share price", "Firm age")
p_type <- c("Factor betas", "Factor betas", "Factor betas", "Placebos", "Placebos", "Placebos")
dt_plac <- rbindlist(lapply(seq_along(p_vars), function(i) {
  z <- p_vars[i]
  d <- agg[!is.na(get(paste0("N_", z))) & !is.na(get(paste0("j_", z))) & !is.na(get(paste0("p_", z)))]
  d[, `:=`(y_tot = get(paste0("N_", z)), D = wj * (get(paste0("j_", z)) - get(paste0("p_", z))))]
  m_tot <- feols(y_tot ~ D | eid, d, cluster = ~ eid + f)
  data.table(code = z, label = p_labs[i], group = p_type[i], est = coef(m_tot)[["D"]], se = se(m_tot)[["D"]])
}))

## 7. Drift-controlled typical vs. atypical target test (controlling for gap_pre)
k_vars <- c("bm", "bs", "bh", "qlme", "qbm", "qop", "qmom")
k_labs <- c("Market beta", "Size beta (SMB)", "Value beta (HML)",
            "Log market cap", "Book-to-market", "Profitability", "Momentum")
dt_flip <- rbindlist(lapply(seq_along(k_vars), function(i) {
  z <- k_vars[i]
  d <- agg[!is.na(get(paste0("N_", z))) & !is.na(get(paste0("j_", z))) &
             !is.na(get(paste0("p_", z))) & !is.na(get(paste0("pre_", z)))]
  d[, `:=`(N = get(paste0("N_", z)),
           gap_j = get(paste0("j_", z)) - get(paste0("p_", z)),
           gap_pre = get(paste0("pre_", z)) - get(paste0("p_", z)))]
  d[, `:=`(D = wj * gap_j, atyp = as.integer((gap_j * gap_pre) < 0))]
  d[, `:=`(D_typ = D * (1 - atyp), D_atyp = D * atyp)]
  m <- feols(N ~ D_typ + D_atyp + atyp + gap_pre | eid, d, cluster = ~ eid + f)
  rbind(
    data.table(code = z, label = k_labs[i], regime = "Target matches past style",
               est = coef(m)[["D_typ"]], se = se(m)[["D_typ"]], N = nobs(m)),
    data.table(code = z, label = k_labs[i], regime = "Target goes against past style",
               est = coef(m)[["D_atyp"]], se = se(m)[["D_atyp"]], N = nobs(m))
  )
}))

## 8. Slide a-style: Style horse race (target vs. 2y style, 3y past buys, Lipper peers)
hr_vars <- c("bm", "bs", "bh", "qlme", "qbm", "qop", "qmom")
dt_style_hr <- rbindlist(lapply(seq_along(hr_vars), function(i) {
  z <- hr_vars[i]
  d <- agg[!is.na(get(paste0("Nent_", z))) & !is.na(get(paste0("j_", z))) &
             !is.na(get(paste0("p_", z))) & !is.na(get(paste0("pre_", z))) &
             !is.na(get(paste0("ini_", z))) & !is.na(get(paste0("bch_", z)))]
  d[, `:=`(
    Nent   = get(paste0("Nent_", z)),
    D_atyp = wj * (get(paste0("j_", z))   - get(paste0("pre_", z))),
    D_pre  = wj * (get(paste0("pre_", z)) - get(paste0("p_", z))),
    D_ini  = wj * (get(paste0("ini_", z)) - get(paste0("p_", z))),
    D_bch  = wj * (get(paste0("bch_", z)) - get(paste0("p_", z))),
    g_pre  = get(paste0("pre_", z)) - get(paste0("p_", z)),
    g_ini  = get(paste0("ini_", z)) - get(paste0("p_", z)),
    g_bch  = get(paste0("bch_", z)) - get(paste0("p_", z))
  )]
  m <- feols(Nent ~ D_atyp + D_pre + D_ini + D_bch + g_pre + g_ini + g_bch | eid, d, cluster = ~ eid + f)
  data.table(
    var = z, label = k_labs[i], N = nobs(m),
    b_atyp = coef(m)[["D_atyp"]], se_atyp = se(m)[["D_atyp"]],
    b_pre  = coef(m)[["D_pre"]],  se_pre  = se(m)[["D_pre"]],
    b_ini  = coef(m)[["D_ini"]],  se_ini  = se(m)[["D_ini"]],
    b_bch  = coef(m)[["D_bch"]],  se_bch  = se(m)[["D_bch"]]
  )
}))

cat("\n=== Existing vs New (m-13f) ===\n");     print(dt_marg, digits = 3)
cat("\n=== Betas vs Placebos (m-plac) ===\n");  print(dt_plac, digits = 3)
cat("\n=== Drift-Controlled Typical vs Atypical ===\n"); print(dt_flip, digits = 3)
cat("\n=== Style Horse Race (a-style) ===\n");  print(dt_style_hr, digits = 3)

## Merge with dt_dep if cash deployment script already ran, and write slide figure tables
dt_dep <- if (file.exists(p_work("t_cash_deploy_exact.rds"))) {
  readRDS(p_work("t_cash_deploy_exact.rds"))$dt_dep
} else if (file.exists(p_work("slide_fig_tables.rds"))) {
  readRDS(p_work("slide_fig_tables.rds"))$dt_dep
} else NULL

saveRDS(list(dt_marg = dt_marg, dt_plac = dt_plac, dt_flip = dt_flip,
             dt_style_hr = dt_style_hr, dt_dep = dt_dep),
        p_work("slide_fig_tables.rds"))
saveRDS(list(dt_marg = dt_marg, dt_plac = dt_plac, rand = rand_out, dt_flip = dt_flip, style_hr = dt_style_hr),
        p_work("res_16_margins_placebo_style.rds"))
