# =============================================================================
# pn-TTC protocol v21 -- simulated data
# File: pnTTC_analysis_v21_simulate.R
#
# Simulated data in the same raw format expected from the real data (one covariates
# table, one questionnaire table per occasion, one imaging table with one row per
# scan), so that the import (map_variables) is tested too. The raw column names are
# deliberately different from the internal ones. Simulated data stay in memory:
# nothing is written to disk.
#
# The numbers below are simulation settings, not analysis rules.
# =============================================================================

SIM_DEFAULTS <- list(
  seed = 20261116,
  scenario = "effects",     # "effects": true effects below; "null": every exposure effect is zero
  layout = "hemisphere",    # "hemisphere" or "bilateral" (the switch that supplies bilateral values)
  supply_totals = FALSE,    # TRUE: harmonised total surface area and mean thickness are supplied
  late_entry = FALSE,       # TRUE: toy dataset with more than 10 per cent of first usable scans above age 15 (late-entry test)
  main_cohort = TRUE,       # TRUE: the TTC questionnaire tables also hold main-cohort participants outside pn-TTC
  n_main = 2700,
  sd_person = 0.80,         # SD of the stable person-level deviation within a class (AP-8 points)
  sd_occasion = 0.20,       # SD of the occasion-specific deviation: tunes the first-step ICC to about 0.74
  icv = TRUE,               # TRUE: the intracranial-volume columns are mapped (R8, H2); FALSE: test of the path without them
  effect_scale = 1,        # multiplies the true b1 of total surface area (used by the test of the precision simulation)
  p_unlinked = 0.15,        # pn-TTC participants without item-level TTC data
  p_ttc10 = 0.93, p_ttc12 = 0.88, p_pn2 = 0.52,
  p_item_code = 0.004,      # item answered with a non-substantive code (5, 9998, 9999)
  p_item_blank = 0.004,     # item left blank
  p_educ_missing = 0.05,
  educ_prob = c(0.02, 0.17, 0.25, 0.03, 0.27, 0.23, 0.03)   # small at both ends and one small category in the middle (R5)
)

# Relative item weights (sum to 1): the expected AP-8 total m is spread over the eight items.
SIM_ITEM_W <- c(0.13, 0.16, 0.15, 0.08, 0.14, 0.15, 0.10, 0.09)

# Approximate share of each Desikan-Killiany region in the hemispheric surface area.
SIM_SA_SHARE <- c(bankssts = 1000, caudalanteriorcingulate = 700, caudalmiddlefrontal = 2300, cuneus = 1500,
                  entorhinal = 400, fusiform = 3300, inferiorparietal = 5000, inferiortemporal = 3500,
                  isthmuscingulate = 1000, lateraloccipital = 5000, lateralorbitofrontal = 2700, lingual = 3100,
                  medialorbitofrontal = 1900, middletemporal = 3500, parahippocampal = 700, paracentral = 1400,
                  parsopercularis = 1600, parsorbitalis = 700, parstriangularis = 1400, pericalcarine = 1400,
                  postcentral = 4300, posteriorcingulate = 1200, precentral = 5000, precuneus = 4000,
                  rostralanteriorcingulate = 800, rostralmiddlefrontal = 6000, superiorfrontal = 7500,
                  superiorparietal = 5600, superiortemporal = 3900, supramarginal = 4100, frontalpole = 250,
                  temporalpole = 500, transversetemporal = 450, insula = 2300)
SIM_VOL_MEAN <- c(accumbens = 600, amygdala = 1600, caudate = 3900, hippocampus = 4100, pallidum = 1800,
                  putamen = 5600, thalamus = 7500)
SIM_VOL_RATE <- c(accumbens = 0.001, amygdala = 0.004, caudate = -0.004, hippocampus = 0.005, pallidum = 0.001,
                  putamen = -0.006, thalamus = -0.002)
SIM_STRUCT_NAMES <- c(accumbens = "Accumbens", amygdala = "Amygdala", caudate = "Caudate", hippocampus = "Hippocampus",
                      pallidum = "Pallidum", putamen = "Putamen", thalamus = "Thalamus")

# Binomial(2, p) probabilities of the eight items for an expected AP-8 total m.
sim_item_probs <- function(m) pmin(outer(pmin(pmax(m, 0.05), 15.9), SIM_ITEM_W / 2), 0.98)
sim_expected_total <- function(m) 2 * rowSums(sim_item_probs(m))

# True effects of the "effects" scenario, per point of each participant's expected
# AP-8 at age 12 on the TTC questionnaire.
sim_truth <- function(scenario = "effects") {
  e <- if (identical(scenario, "null")) 0 else 1
  list(scenario = scenario,
       b1 = c(y_sa_total = -560 * e, y_ct_mean = 0),          # total surface area: partial r about -0.10
       g = c(y_sa_total = 0, y_ct_mean = -0.001 * e),         # mean thickness: mm per year per point
       sa_region_b1 = c(superiorfrontal = -25, rostralmiddlefrontal = 25) * e,   # on top of the proportional effect; sum to zero
       ct_region_b1 = c(precuneus = -0.008) * e,              # compensated in superiorparietal: mean thickness unchanged
       ct_region_g = c(rostralmiddlefrontal = -0.0015) * e,   # compensated in superiorfrontal
       vol_b1 = c(caudate = -12) * e, vol_g = c(accumbens = -1.2) * e)
}

simulate_raw <- function(sim = list()) {
  o <- utils::modifyList(SIM_DEFAULTS, if (is.null(sim)) list() else sim)
  set.seed(o$seed)
  tr <- sim_truth(o$scenario)
  tr$b1[["y_sa_total"]] <- tr$b1[["y_sa_total"]] * o$effect_scale

  # ---------------- participants ----------------
  n_entry <- if (o$late_entry) c(230L, 120L, 80L, 49L) else c(301L, 162L, 11L, 5L)   # entry into imaging at waves 1-4
  n_scan <- sum(n_entry)            # 479 participants with scans
  n_noscan <- 20L                   # pn-TTC participants without any scan
  n_pn <- n_scan + n_noscan
  n_main <- if (o$main_cohort) as.integer(o$n_main) else 0L
  N <- n_pn + n_main
  id <- sprintf("S%06d", sample.int(999999, N))
  pn <- seq_len(N) <= n_pn
  entry <- c(rep(1:4, n_entry), rep(NA_integer_, n_noscan + n_main))
  male <- stats::rbinom(N, 1, 0.53)
  educ <- sample(1:7, N, replace = TRUE, prob = o$educ_prob)
  cls <- sample(1:3, N, replace = TRUE, prob = c(69, 25, 7) / 101)   # classes of Uno et al.; proportions divided by 101

  # ---------------- AP-8 ----------------
  m10 <- c(1.91, 5.86, 9.97); m12 <- c(1.53, 5.19, 9.53)
  slope <- (m12 - m10) / 2                                  # class means linear in age, extrapolated beyond 12
  dev <- stats::rnorm(N, 0, o$sd_person)
  shift <- 0.5 * (male - 0.53) - 0.15 * (educ - sum(1:7 * o$educ_prob))
  level <- function(i, age, src = 0) m12[cls[i]] + slope[cls[i]] * (age - 12) + dev[i] + shift[i] + src
  # expected AP-8 at age 12 on the TTC questionnaire (averaged over the occasion-specific deviation)
  dq <- if (o$sd_occasion > 0) stats::qnorm((1:41 - 0.5) / 41, 0, o$sd_occasion) else 0
  T_true <- rowMeans(matrix(vapply(dq, function(dd) sim_expected_total(level(seq_len(N), 12) + dd), numeric(N)), nrow = N))

  gen_items <- function(i, age, src = 0) {
    m <- level(i, age, src) + if (o$sd_occasion > 0) stats::rnorm(length(i), 0, o$sd_occasion) else 0
    p <- sim_item_probs(m)
    matrix(stats::rbinom(length(p), 2, p), nrow = length(i))
  }
  encode <- function(items, offset) {
    r <- matrix(as.character(items + offset), nrow = nrow(items))
    u <- matrix(stats::runif(length(r)), nrow = nrow(r))
    code <- u < o$p_item_code
    r[code] <- sample(c("5", "9998", "9999"), sum(code), replace = TRUE)
    r[u >= o$p_item_code & u < o$p_item_code + o$p_item_blank] <- NA
    r
  }
  cbcl_table <- function(i, age, items, prefix, age_col, age_scale) {
    d <- data.frame(SUBJ = id[i], stringsAsFactors = FALSE)
    d[[age_col]] <- round(age * age_scale, if (age_scale == 12) 0 else 2)
    for (j in seq_along(AP8_ITEMS)) d[[sprintf("%s_%03d", prefix, AP8_ITEMS[j])]] <- items[, j]
    for (k in c(2, 9, 78)) d[[sprintf("%s_%03d", prefix, k)]] <- as.character(sample(0:2, length(i), replace = TRUE))  # other items, never used
    d[sample.int(nrow(d)), , drop = FALSE]
  }
  linked <- !pn | stats::runif(N) > o$p_unlinked
  i10 <- which(linked & stats::runif(N) < o$p_ttc10)
  a10 <- pmin(pmax(stats::rnorm(length(i10), 10.2, 0.30), 9.5), 11.2)
  cbcl_ttc10 <- cbcl_table(i10, a10, encode(gen_items(i10, a10), 0), "cbcl10", "age_m_10", 12)     # TTC coded 0-2, age in months
  i12 <- which(linked & stats::runif(N) < o$p_ttc12)
  a12 <- pmin(pmax(stats::rnorm(length(i12), 12.2, 0.30), 11.5), 13.2)
  cbcl_ttc12 <- cbcl_table(i12, a12, encode(gen_items(i12, a12), 0), "cbcl12", "age_m_12", 12)

  # ---------------- imaging: who is scanned, when, quality control ----------------
  nominal <- c(11.3, 13.4, 15.3, 18.2, 20.3)                # five waves, nominal ages 11, 13, 15, 18, 20
  p_follow <- c(NA, 0.80, 0.58, 0.42, 0.18)
  attend <- matrix(FALSE, n_scan, 5)
  for (w in 1:5) attend[, w] <- entry[seq_len(n_scan)] == w | (entry[seq_len(n_scan)] < w & stats::runif(n_scan) < p_follow[w])
  a_off <- stats::rnorm(n_scan, 0, 0.30)
  S <- data.frame(p = row(attend)[attend], wave = col(attend)[attend])
  S <- S[order(S$p, S$wave), ]
  S$age <- round(nominal[S$wave] + a_off[S$p] + stats::rnorm(nrow(S), 0, 0.25), 3)
  mover <- stats::rbinom(n_scan, 1, 0.035)
  S$usable <- stats::runif(nrow(S)) > ifelse(mover[S$p] == 1, 0.75, 0.021)   # about 5 per cent of scans fail quality control
  S$proc <- ifelse(S$wave == 1, 1L, ifelse(S$wave == 2, ifelse(stats::runif(nrow(S)) < 0.15, 2L, 1L), 3L))
  S$style <- ifelse(S$proc == 1, "A", "B")
  # reference scan of each participant: the first usable one (the first one if none is usable)
  ref <- vapply(split(S, S$p), function(x) if (any(x$usable)) min(x$age[x$usable]) else min(x$age), 0)
  S$age0 <- ref[as.character(S$p)]
  S$t <- S$age - S$age0
  A0c <- S$age0 - 12
  ns <- nrow(S)
  Tp <- T_true[S$p]; mal <- male[S$p]; edu <- educ[S$p]

  # second pn-TTC wave questionnaire: participants seen at imaging wave 2 (none of those who entered at waves 3-4)
  seen2 <- which(attend[, 2] & stats::runif(n_scan) < o$p_pn2)
  ipn2 <- c(seen2, n_scan + which(stats::runif(n_noscan) < 0.40))
  apn2 <- pmax(stats::rnorm(length(ipn2), 13.5, 0.55), 12.3)         # some assessments fall after age 14 (A2)
  site <- sample(c("Y", "K"), length(ipn2), replace = TRUE, prob = c(0.6, 0.4))
  src_eff <- ifelse(site == "Y", 0.25, -0.15)                        # questionnaire-source effects
  cbcl_pn2 <- cbcl_table(ipn2, apn2, encode(gen_items(ipn2, apn2, src_eff), 1), "pn2cbcl", "age_y_pn2", 1)   # pn-TTC coded 1-3
  cbcl_pn2$site_pn2 <- site[match(cbcl_pn2$SUBJ, id[ipn2])]
  if (nrow(cbcl_pn2) > 10) { cbcl_pn2$site_pn2[1:2] <- NA; cbcl_pn2$age_y_pn2[3:5] <- NA }   # B12: missing site or age
  if (nrow(cbcl_ttc10) > 10) cbcl_ttc10$age_m_10[1:3] <- NA

  # ---------------- brain measures: generated from the s.8 model ----------------
  re_sa <- cbind(stats::rnorm(n_scan), stats::rnorm(n_scan))
  u0 <- 13500 * re_sa[, 1]
  u1 <- 350 * (-0.1 * re_sa[, 1] + sqrt(1 - 0.01) * re_sa[, 2])
  v0 <- stats::rnorm(n_scan, 0, 0.085); v1 <- stats::rnorm(n_scan, 0, 0.006)
  glob <- function(par, r0, r1) {
    par$b0 + par$b1 * Tp + par$g * Tp * S$t + par$b2 * S$t + par$b3 * S$t^2 + par$b4 * A0c + par$b6 * mal +
      par$b7 * mal * S$t + par$b8 * (edu - 4) + par$b9 * A0c * S$t + r0[S$p] + r1[S$p] * S$t + stats::rnorm(ns, 0, par$sd_e)
  }
  S_tot <- glob(list(b0 = 183000, b1 = tr$b1[["y_sa_total"]], g = tr$g[["y_sa_total"]], b2 = -900, b3 = -10, b4 = -700,
                     b6 = 16000, b7 = -100, b8 = 800, b9 = 25, sd_e = 1500), u0, u1)
  M_ct <- glob(list(b0 = 2.85, b1 = tr$b1[["y_ct_mean"]], g = tr$g[["y_ct_mean"]], b2 = -0.022, b3 = 0.0004, b4 = -0.02,
                    b6 = -0.01, b7 = 0.001, b8 = 0.002, b9 = 0.0008, sd_e = 0.02), v0, v1)

  share <- SIM_SA_SHARE[DK_REGIONS] / sum(SIM_SA_SHARE)
  off <- ((seq_along(DK_REGIONS) * 7) %% 11 - 5) * 0.04              # regional thickness offsets (mm)
  names(off) <- DK_REGIONS
  off[["rostralmiddlefrontal"]] <- off[["superiorfrontal"]]
  own_sa <- stats::setNames(rep(0, 34), DK_REGIONS); own_sa[names(tr$sa_region_b1)] <- tr$sa_region_b1
  own_ct <- stats::setNames(rep(0, 34), DK_REGIONS)
  own_ct[["precuneus"]] <- tr$ct_region_b1[["precuneus"]]
  own_ct[["superiorparietal"]] <- -tr$ct_region_b1[["precuneus"]] * share[["precuneus"]] / share[["superiorparietal"]]
  own_ctg <- stats::setNames(rep(0, 34), DK_REGIONS)
  own_ctg[["rostralmiddlefrontal"]] <- tr$ct_region_g[["rostralmiddlefrontal"]]
  own_ctg[["superiorfrontal"]] <- -tr$ct_region_g[["rostralmiddlefrontal"]] * share[["rostralmiddlefrontal"]] / share[["superiorfrontal"]]
  hemi <- function() {
    dsa <- matrix(stats::rnorm(n_scan * 34, 0, 0.04), n_scan, 34)     # stable person-by-region deviations
    dct <- matrix(stats::rnorm(n_scan * 34, 0, 0.05), n_scan, 34)
    sa <- outer(S_tot / 2, share) * (1 + dsa[S$p, ] + matrix(stats::rnorm(ns * 34, 0, 0.01), ns, 34)) + outer(Tp, own_sa)
    ct <- M_ct + matrix(off, ns, 34, byrow = TRUE) + dct[S$p, ] + matrix(stats::rnorm(ns * 34, 0, 0.025), ns, 34) +
      outer(Tp, own_ct) + outer(Tp * S$t, own_ctg)
    list(sa = sa, ct = ct)
  }
  L <- hemi(); R <- hemi()
  own_v <- stats::setNames(rep(0, 7), SUBCORTICAL); own_v[names(tr$vol_b1)] <- tr$vol_b1
  own_vg <- stats::setNames(rep(0, 7), SUBCORTICAL); own_vg[names(tr$vol_g)] <- tr$vol_g
  zv <- matrix(stats::rnorm(n_scan * 7), n_scan, 7)
  hemi_vol <- function() {
    zh <- matrix(stats::rnorm(n_scan * 7, 0, 0.03), n_scan, 7)
    matrix(SIM_VOL_MEAN[SUBCORTICAL], ns, 7, byrow = TRUE) * (1 + 0.09 * zv[S$p, ] + zh[S$p, ] + 0.04 * (mal - 0.5)) *
      (1 + outer(S$t, SIM_VOL_RATE[SUBCORTICAL])) * (1 + matrix(stats::rnorm(ns * 7, 0, 0.012), ns, 7)) +
      outer(Tp, own_v) + outer(Tp * S$t, own_vg)
  }
  VL <- hemi_vol(); VR <- hemi_vol()
  z_icv <- 0.6 * re_sa[, 1] + 0.8 * stats::rnorm(n_scan)
  sbtiv <- 1.45e6 * (1 + 0.075 * z_icv[S$p] + 0.09 * (mal - 0.5)) * (1 + stats::rnorm(ns, 0, 0.003))
  etiv <- sbtiv * (1 + 0.03 * (S$style == "B")) * (1 + stats::rnorm(ns, 0, 0.01))     # eTIV depends on the preprocessing style
  eu_mean <- c(-70, -50, -30)[S$proc] - 40 * mover[S$p] - 60 * (!S$usable)            # procedure-specific Euler number
  eu_sd <- c(25, 20, 12)[S$proc]
  eu_l <- round(eu_mean + stats::rnorm(ns, 0, eu_sd)); eu_r <- round(eu_mean + stats::rnorm(ns, 0, eu_sd))

  # a few regional values are missing (A5); two of them on a first usable scan
  first_us <- which(S$usable & S$t == 0)
  miss <- unique(c(sample(first_us, 2), sample(which(S$usable), 6)))
  for (k in seq_along(miss)) {
    r <- sample.int(34, 1)
    if (k %% 2 == 1) L$sa[miss[k], r] <- NA else R$ct[miss[k], r] <- NA
  }

  im <- data.frame(SUBJ = id[S$p], mri_wave = S$wave, scan_age = S$age, qc_pass = as.integer(S$usable),
                   acq_proc = S$proc, prep_style = S$style, stringsAsFactors = FALSE)
  wtot <- function(x) rowSums(x)
  if (identical(o$layout, "hemisphere")) {
    add <- function(m, fmt, keys) { colnames(m) <- sprintf(fmt, keys); as.data.frame(m) }
    im <- cbind(im, add(L$sa, "lh_%s_area", DK_REGIONS), add(R$sa, "rh_%s_area", DK_REGIONS),
                add(L$ct, "lh_%s_thickness", DK_REGIONS), add(R$ct, "rh_%s_thickness", DK_REGIONS),
                add(VL, "Left_%s", SIM_STRUCT_NAMES[SUBCORTICAL]), add(VR, "Right_%s", SIM_STRUCT_NAMES[SUBCORTICAL]))
    if (o$supply_totals) {
      im$TotalArea <- wtot(L$sa) + wtot(R$sa)
      im$lh_MeanThickness <- rowSums(L$sa * L$ct) / wtot(L$sa)
      im$rh_MeanThickness <- rowSums(R$sa * R$ct) / wtot(R$sa)
    }
  } else {
    add <- function(m, fmt, keys) { colnames(m) <- sprintf(fmt, keys); as.data.frame(m) }
    im <- cbind(im, add((L$sa + R$sa) / 2, "bi_%s_area", DK_REGIONS), add((L$ct + R$ct) / 2, "bi_%s_thickness", DK_REGIONS),
                add((VL + VR) / 2, "bi_%s", SIM_STRUCT_NAMES[SUBCORTICAL]))
    if (o$supply_totals) {
      im$TotalArea <- wtot(L$sa) + wtot(R$sa)
      im$MeanThickness <- (rowSums(L$sa * L$ct) + rowSums(R$sa * R$ct)) / (wtot(L$sa) + wtot(R$sa))
    }
  }
  im$sbTIV <- sbtiv; im$eTIV <- etiv; im$lh_euler <- eu_l; im$rh_euler <- eu_r

  # ---------------- deviation scores: simulated counterpart of the group's normative model ----------------
  # Same structure as the group's nm_rsd file: for each measure, observed value minus the value
  # predicted by an age-by-sex trend plus the participant's own (shrunken) random intercept.
  # Here the trend is a natural spline of age by sex and the random intercept is the usual
  # shrinkage estimate; all scans are used.
  dev_of <- function(Y) {
    Xd <- cbind(1, splines::ns(S$age, 3), mal, splines::ns(S$age, 3) * mal)
    ok <- stats::complete.cases(Y)
    R0 <- Y - Xd %*% stats::lm.fit(Xd[ok, , drop = FALSE], Y[ok, , drop = FALSE])$coefficients
    pid <- factor(S$p)
    nobs <- rowsum(1 * !is.na(R0), pid)
    Rz <- R0; Rz[is.na(Rz)] <- 0
    pm <- rowsum(Rz, pid) / pmax(nobs, 1)                                 # participant means
    W <- R0 - pm[as.integer(pid), , drop = FALSE]
    s2e <- colSums(W^2, na.rm = TRUE) / pmax(colSums(!is.na(W)) - nlevels(pid), 1)
    s2b <- pmax(apply(pm, 2, stats::var) - s2e * colMeans(1 / pmax(nobs, 1)), 0)
    lam <- sweep(nobs, 2, s2b, "*"); lam <- lam / (lam + matrix(s2e, nrow(lam), ncol(lam), byrow = TRUE))
    R0 - (lam * pm)[as.integer(pid), , drop = FALSE]
  }
  dL <- list(sa = dev_of(L$sa), ct = dev_of(L$ct)); dR <- list(sa = dev_of(R$sa), ct = dev_of(R$ct))
  dVL <- dev_of(VL); dVR <- dev_of(VR)
  dv <- data.frame(SUBJ = id[S$p], mri_wave = S$wave, stringsAsFactors = FALSE)
  addc <- function(m, fmt, keys) { colnames(m) <- sprintf(fmt, keys); as.data.frame(m) }
  dv <- if (identical(o$layout, "hemisphere")) {
    cbind(dv, addc(dL$sa, "lh_%s_area", DK_REGIONS), addc(dR$sa, "rh_%s_area", DK_REGIONS),
          addc(dL$ct, "lh_%s_thickness", DK_REGIONS), addc(dR$ct, "rh_%s_thickness", DK_REGIONS),
          addc(dVL, "Left_%s", SIM_STRUCT_NAMES[SUBCORTICAL]), addc(dVR, "Right_%s", SIM_STRUCT_NAMES[SUBCORTICAL]))
  } else {
    cbind(dv, addc((dL$sa + dR$sa) / 2, "bi_%s_area", DK_REGIONS), addc((dL$ct + dR$ct) / 2, "bi_%s_thickness", DK_REGIONS),
          addc((dVL + dVR) / 2, "bi_%s", SIM_STRUCT_NAMES[SUBCORTICAL]))
  }
  na_age <- sample(which(S$t > 0), 2)
  im$scan_age[na_age] <- NA                                           # B12: two scans without age
  im <- im[sample.int(nrow(im)), , drop = FALSE]
  rownames(im) <- NULL

  # ---------------- covariates ----------------
  cv <- data.frame(SUBJ = id, pnttc = as.integer(pn), sex_code = ifelse(male == 1, 1L, 2L),
                   par_edu = as.character(educ), stringsAsFactors = FALSE)
  cv$par_edu[stats::runif(N) < o$p_educ_missing] <- NA
  cv$par_edu[sample(which(pn), 2)] <- "9"                             # unexpected code: treated as missing and counted
  cv$sex_code[sample(which(pn), 1)] <- NA
  cv <- cv[sample.int(N), , drop = FALSE]
  rownames(cv) <- NULL

  # H3: rating of the visual quality control (1 = no problem, 2 = some problems but usable,
  # 3 = not usable); two usable scans have no rating. Drawn last, so that the rest of the
  # simulated data does not depend on it.
  im$qc_visual <- ifelse(im$qc_pass == 1, 1L + stats::rbinom(nrow(im), 1, 0.10), 3L)
  im$qc_visual[sample(which(im$qc_pass == 1), 2)] <- NA

  raw <- list(covariates = cv, cbcl_ttc10 = cbcl_ttc10, cbcl_ttc12 = cbcl_ttc12, cbcl_pn2 = cbcl_pn2, imaging = im,
              deviation = dv)
  # the truth is kept apart from the raw tables and is used only by the tests
  tr$T_true <- data.frame(id = id[pn], T_true = T_true[pn], stringsAsFactors = FALSE)
  attr(raw, "truth") <- tr
  raw
}

# Variable names of the simulated raw tables (the simulated counterpart of CFG$VARS).
sim_variable_map <- function(sim = list()) {
  o <- utils::modifyList(SIM_DEFAULTS, if (is.null(sim)) list() else sim)
  items <- function(prefix) stats::setNames(sprintf("%s_%03d", prefix, AP8_ITEMS), AP8_ITEMS)
  ttc_map <- c("0" = 0, "1" = 1, "2" = 2)
  pn_map <- c("1" = 0, "2" = 1, "3" = 2)
  hemi <- identical(o$layout, "hemisphere")
  list(
    covariates = list(file = "covariates", id = "SUBJ", pn_member = "pnttc", pn_member_yes = "1",
                      sex = "sex_code", sex_female = "2", sex_male = "1", educ = "par_edu", educ_levels = as.character(1:7)),
    cbcl = list(
      ttc10 = list(file = "cbcl_ttc10", id = "SUBJ", age = "age_m_10", age_unit = "months", site = NA, items = items("cbcl10")),
      ttc12 = list(file = "cbcl_ttc12", id = "SUBJ", age = "age_m_12", age_unit = "months", site = NA, items = items("cbcl12")),
      pn2 = list(file = "cbcl_pn2", id = "SUBJ", age = "age_y_pn2", age_unit = "years", site = "site_pn2",
                 site_yaesu = "Y", site_komaba = "K", items = items("pn2cbcl"))),
    recode = list(ttc10 = ttc_map, ttc12 = ttc_map, pn2_Yaesu = pn_map, pn2_Komaba = pn_map),
    imaging = list(
      file = "imaging", id = "SUBJ", wave = "mri_wave", age = "scan_age", age_unit = "years",
      usable = "qc_pass", usable_yes = "1", procedure = "acq_proc", prep_style = "prep_style",
      layout = o$layout, bilateral_is = "mean",
      sa = c(lh = "lh_{region}_area", rh = "rh_{region}_area", bi = "bi_{region}_area"),
      ct = c(lh = "lh_{region}_thickness", rh = "rh_{region}_thickness", bi = "bi_{region}_thickness"),
      vol = c(lh = "Left_{structure}", rh = "Right_{structure}", bi = "bi_{structure}"),
      region_names = NULL, structure_names = SIM_STRUCT_NAMES,
      total_sa = if (o$supply_totals) "TotalArea" else NA,
      mean_ct = if (!o$supply_totals) NA else if (hemi) c(lh = "lh_MeanThickness", rh = "rh_MeanThickness") else "MeanThickness",
      # H2: the harmonised values of analysis 1 are not corrected for intracranial volume and
      # sbTIV is mapped (R8); icv = FALSE tests the path without an intracranial-volume column
      sbtiv = if (isTRUE(o$icv)) "sbTIV" else NA, etiv = if (isTRUE(o$icv)) "eTIV" else NA,
      euler = c(lh = "lh_euler", rh = "rh_euler"),
      qc_score = "qc_visual", qc_score_flag = "2"),       # H3
    deviation = list(
      file = "deviation", id = "SUBJ", wave = "mri_wave", layout = o$layout, bilateral_is = "mean",
      sa = c(lh = "lh_{region}_area", rh = "rh_{region}_area", bi = "bi_{region}_area"),
      ct = c(lh = "lh_{region}_thickness", rh = "rh_{region}_thickness", bi = "bi_{region}_thickness"),
      vol = c(lh = "Left_{structure}", rh = "Right_{structure}", bi = "bi_{structure}"),
      region_names = NULL, structure_names = SIM_STRUCT_NAMES, total_sa = NA, mean_ct = NA))
}
