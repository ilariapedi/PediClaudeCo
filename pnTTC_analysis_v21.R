# =============================================================================
# pn-TTC protocol v21 -- analysis code: configuration and run
# File: pnTTC_analysis_v21.R
#
# Protocol: version 21 (definitive), December 2026. It replaces version 20, approved on
# 16 November 2026. Sections are cited as "s.N", the rules of its annex as R1-R14.
# Implementation decisions: pnTTC_analysis_v21_implementation_decisions.md.
#
# HOW TO RUN (from the folder that holds the five R files):
#   Rscript pnTTC_analysis_v21.R
# Everything that may be changed is in the configuration block below. Nothing else
# in the code needs to be edited.
#
# Order of work on the real data:
#   1. SIMULATE = TRUE, both stages: check that the code runs on this computer.
#   2. On the laboratory server: source("pnTTC_analysis_v21_prepare_inputs.R"). It builds
#      the six input tables from the group's files and prints counts and the codes found.
#      Check the codes declared in the configuration against that output (done on 2026-12-11).
#      Then SIMULATE = FALSE, STAGE = "pre_registration" and run.
#      This produces checks 1-5, the AP-8 description, the first step,
#      the frozen decisions and the precision simulation (files PR##_...).
#      No association between attention and a brain measure is examined: the lock
#      stops any model that contains both.
#   3. Register the protocol with the PR## files. Enter the registration date and ID.
#   4. STAGE = "registered": analysis 1, analysis 2, sensitivity analyses.
# =============================================================================

CFG <- list(
  
  # ---- stage and data ----
  STAGE    = "pre_registration",   # "pre_registration" or "registered"
  SIMULATE = FALSE,                 # TRUE: simulated data, generated in memory; FALSE: real data
  CODE_DIR = ".",                  # folder that holds the four R files
  LIST_COLUMNS_ONLY = FALSE,       # TRUE: only print the column names of the input files (to fill in the TODOs) and stop
  
  # ---- registration (C3, C4): filled in after registration, before STAGE = "registered" ----
  registration = list(
    date = "",                     # registration date, "YYYY-MM-DD"
    id   = "",                     # OSF registration ID
    r13_amendment_date = ""        # only if R13 was triggered: date of the amendment with the imputation model
  ),
  
  # ---- file paths ----
  paths = list(
    out_root = "pnTTC_v21_output", # outputs: <out_root>/<simulated|real>/<stage>/<export|internal>
    # Input files: the six tables written by pnTTC_analysis_v21_prepare_inputs.R from the group's
    # files (filled in 2026-12-11). They are participant-level and stay on the laboratory server.
    inputs = list(
      covariates = "prepared/covariates.rds",   # one row per participant: ID, pn-TTC membership, sex, education of father and mother
      cbcl_ttc10 = "prepared/cbcl_ttc10.rds",   # TTC age 10: one row per participant, the eight items (annotation column A)
      cbcl_ttc12 = "prepared/cbcl_ttc12.rds",   # TTC age 12: one row per participant, the eight items (annotation column B)
      cbcl_pn2   = "prepared/cbcl_pn2.rds",     # second pn-TTC wave: one row per participant, the eight items (annotation column SB)
      imaging    = "prepared/imaging.rds",      # one row per scan: harmonised brain measures NOT corrected for sbTIV (the group's
      # fs.dk file), with sbTIV and the visual quality rating; analysis 1 (G1, H2, H3)
      deviation  = "prepared/deviation.rds"     # one row per scan: deviation scores of the group's normative model
      # (the group's nm_rsd.dk file); analysis 2 (G2, H1)
    )
  ),
  
  # ---- variable names in the prepared tables (filled in 2026-12-11) ----
  # The codes were checked on 2026-12-11 against the tables of codes printed by
  # pnTTC_analysis_v21_prepare_inputs.R on the group's files (aggregate counts only).
  VARS = list(
    
    covariates = list(
      file = "covariates",
      id = "id",                   # participant ID: "P" + PID for pn-TTC participants (same ID in every table)
      pn_member = "pn_member",     # pn-TTC membership indicator (H4) ...
      pn_member_yes = "1",         # ... and the value that means "pn-TTC participant"
      sex = "sex", sex_female = "2", sex_male = "1",   # TTC_sex of the main cohort file; same codes as the imaging file. Assumed: 1 = male, 2 = female
      educ = c("edu_mother", "edu_father"),            # AAMedu, AAFedu. B15: the higher level is used; if one is missing, the available one
      educ_levels = c("1", "2", "3", "4", "5", "6")    # the category codes found in both variables, in order, lowest to highest
    ),
    
    # CBCL items are identified by the CBCL/4-18 item number (annotation column `code`),
    # NOT by the sequential number `no` (C1). Labels to verify at check 3:
    cbcl = list(
      ttc10 = list(
        file = "cbcl_ttc10", id = "id", age = "age_months", age_unit = "months",   # AA1age, in months (median 122)
        site = NA,
        # Raw column names, annotation column A (filled in 2026-12-10 from
        # TTC_pnTTC_questionnaire_annotation.xlsx, sheet annotation_list; verify at check 3)
        items = c(
          `1`  = "AB67",   # 行動が年齢より幼すぎる (acts too young for age)
          `8`  = "AB70",   # 集中力や注意力が長続きしない (can't concentrate)
          `10` = "AB72",   # じっとすわっていられない、落ち着きがない、または多動 (can't sit still, restless or hyperactive)
          `13` = "AB75",   # 混乱したり、訳がわからなくなっているように見える (confused, seems to be in a fog)
          `17` = "AB78",   # 空想したり、考えにふけったりする (daydreams)
          `41` = "AB96",   # 衝動的だったり、じっくり考えないで行動する (impulsive)
          `61` = "AB109",  # 学校の成績が悪い (poor school work)
          `80` = "AB123"   # ぽかんと一点をみつめる (stares blankly)
        )
      ),
      ttc12 = list(
        file = "cbcl_ttc12", id = "id", age = "age_months", age_unit = "months",   # BA1age, in months (median 145)
        site = NA,
        # Raw column names, annotation column B (filled in 2026-12-10, same source; verify at check 3)
        items = c(
          `1`  = "BB34",   # 行動が年齢より幼すぎる (acts too young for age)
          `8`  = "BB38",   # 集中力や注意力が長続きしない (can't concentrate)
          `10` = "BB40",   # じっとすわっていられない、落ち着きがない、または多動 (can't sit still, restless or hyperactive)
          `13` = "BB43",   # 混乱したり、訳がわからなくなっているように見える (confused, seems to be in a fog)
          `17` = "BB46",   # 空想したり、考えにふけったりする (daydreams)
          `41` = "BB65",   # 衝動的だったり、じっくり考えないで行動する (impulsive)
          `61` = "BB78",   # 学校の成績が悪い (poor school work)
          `80` = "BB92"    # ぽかんと一点をみつめる (stares blankly)
        )
      ),
      pn2 = list(
        file = "cbcl_pn2", id = "id", age = "age_years", age_unit = "years",       # the child's age in years, built by the preparation script (H9)
        site = "site", site_yaesu = "Y", site_komaba = "K",   # Y: PID in the group's Yaesu file; K: all others
        # Raw column names, annotation column SB (filled in 2026-12-10). Three sources agree:
        # sheet annotation_list, sheet SBB (item text per SBB number) and the positions used
        # in the group's script CBCL250909.rmd (column = SBB + 62 + position among the 89 items).
        items = c(
          `1`  = "SBB63",  # 行動が年齢より幼すぎる (acts too young for age)
          `8`  = "SBB67",  # 集中力や注意力が長続きしない (can't concentrate)
          `10` = "SBB69",  # じっとすわっていられない、落ち着きがない、または多動 (can't sit still, restless or hyperactive)
          `13` = "SBB72",  # 混乱したり、訳がわからなくなっているように見える (confused, seems to be in a fog)
          `17` = "SBB75",  # 空想したり、考えにふけったりする (daydreams)
          `41` = "SBB94",  # 衝動的だったり、じっくり考えないで行動する (impulsive)
          `61` = "SBB113", # 学校の成績が悪い (poor school work)
          `80` = "SBB127"  # ぽかんと一点をみつめる (stares blankly)
        )
      )
    ),
    
    # Per-source recoding maps (R1, C1), fixed at check 3: name = code in the data,
    # value = score 0-2 (0 = not true, 1 = somewhat or sometimes true, 2 = very true).
    # The names are also the valid codes: any other value (for example 5, 9998, 9999,
    # "?") is non-substantive and set to missing.
    # Filled in 2026-12-10: raw responses are coded 1-3 (1 = not true, 2 = somewhat or
    # sometimes true, 3 = very true). Sources: value labels of AB67 and BB34 (TTC ages 10
    # and 12); annotation sheet SBB and the group's script CBCL250909.rmd (second pn-TTC
    # wave, cleaned file with both sites). These maps are for the RAW columns (AB.., BB..,
    # SBB..); the group's derived columns (ACBCL.., SBCBCL..) are already 0-2 and are not
    # used. At check 3 the table of unexpected codes must hold only rare codes.
    recode = list(
      ttc10      = c("1" = 0, "2" = 1, "3" = 2),
      ttc12      = c("1" = 0, "2" = 1, "3" = 2),
      pn2_Yaesu  = c("1" = 0, "2" = 1, "3" = 2),
      pn2_Komaba = c("1" = 0, "2" = 1, "3" = 2)
    ),
    
    imaging = list(
      file = "imaging",
      id = "id", wave = "wave",                   # wave: the imaging occasion, one per acquisition project (H5)
      age = "ageatMRI", age_unit = "years",       # age at scan
      usable = "usable", usable_yes = "1",        # H6: every scan supplied by the group is usable
      procedure = "Protocol",                     # acquisition procedure (1, 2, 3)
      prep_style = "fs_type",                     # preprocessing style (used only if eTIV replaces sbTIV, R8)
      layout = "hemisphere",                      # values per hemisphere
      bilateral_is = "mean",                      # only for layout = "bilateral": the supplied value is the "mean" or the "sum" of the two hemispheres
      # Column-name patterns: {region} is replaced by each of the 34 Desikan-Killiany
      # names, {structure} by each of the 7 subcortical names. Unused entries: NA.
      sa  = c(lh = "L_{region}_surfavg", rh = "R_{region}_surfavg", bi = NA),     # surface area
      ct  = c(lh = "L_{region}_thickavg", rh = "R_{region}_thickavg", bi = NA),   # thickness
      vol = c(lh = "L_{structure}", rh = "R_{structure}", bi = NA),               # subcortical volumes
      region_names = NULL,     # NULL: the FreeSurfer names listed in the functions file (DK_REGIONS), as in the group's files
      structure_names = c(accumbens = "accumb", amygdala = "amyg", caudate = "caud", hippocampus = "hippo",
                          pallidum = "pal", putamen = "put", thalamus = "thal"),  # canonical name = name in the group's files
      total_sa = NA,           # not supplied: sum of the regional values (G3)
      mean_ct = NA,            # not supplied: surface-area-weighted mean of the regional values (G3)
      sbtiv = "sbTIV",         # segmentation-based intracranial volume, from the group's full file (H2)
      etiv = "eTIV",           # FreeSurfer eTIV (used only if sbTIV is unavailable, R8)
      euler = NA,              # the Euler number is not among the data extracted by the group (reported at check 1; no analysis uses it)
      qc_score = "qc_t1w",     # H3: rating of the group's visual quality control (1 = no problem, 2 = some problems but usable)
      qc_score_flag = "2"      # H3: the rating removed in the sensitivity analysis
    ),
    
    # Deviation scores of the normative model (G2): same participant and wave columns and the same
    # column-name patterns as the imaging table. In the group's files the measures are named
    # L_<region>_surfavg, R_<region>_surfavg, L_<region>_thickavg, R_<region>_thickavg, and the
    # subcortical volumes L_thal ... R_accumb (to verify at check 1).
    deviation = list(
      file = "deviation",
      id = "id", wave = "wave",
      layout = "hemisphere", bilateral_is = "mean",
      sa  = c(lh = "L_{region}_surfavg", rh = "R_{region}_surfavg", bi = NA),
      ct  = c(lh = "L_{region}_thickavg", rh = "R_{region}_thickavg", bi = NA),
      vol = c(lh = "L_{structure}", rh = "R_{structure}", bi = NA),
      region_names = NULL,
      structure_names = c(accumbens = "accumb", amygdala = "amyg", caudate = "caud", hippocampus = "hippo",
                          pallidum = "pal", putamen = "put", thalamus = "thal"),
      total_sa = NA, mean_ct = NA           # not supplied: built from the regional deviations (G3)
    )
  ),
  
  # ---- thresholds of the prespecified rules (annex of the protocol): do not change ----
  rules = list(
    r5_min_n = 20,            # R5: categories with fewer than 20 participants are merged
    r6_age = 15,              # R6: the first usable scans above age 15.00 are counted and reported
    r7_q = 0.05,              # R7: Benjamini-Hochberg false discovery rate
    r10_cook = 4,             # R10: Cook's distance above 4/n
    r10_dfbetas = 2,          # R10: |DFBETAS| above 2/sqrt(n)
    r13_prop = 0.10,          # R13: parental education missing for more than 10 per cent
    boot_n = 1000,            # bootstrap resamples (s.9.1; ICC interval, D4)
    precision_grid = c(0, 0.025, 0.05, 0.075, 0.08, 0.10, 0.125, 0.15),   # B11
    precision_reps = 1000     # B11: replicates per value
  ),
  
  # ---- output guard ----
  small_cell = list(
    threshold = 10,                 # counts from 1 to threshold - 1 are suppressed in export/
    # H7: no written rule on small counts was found in the group's documents; the threshold of 10
    # was chosen by I. Pedi on 2026-12-11.
    confirmed_with_group = "no written group rule found; threshold chosen by I. Pedi on 2026-12-11"
  ),
  
  # ---- flow diagram (s.7) ----
  flow = list(
    main_cohort_n = 3171      # size of the main cohort: rows of the group's main cohort file (the covariates table has 3 more rows:
    # pn-TTC participants without a row in that file)
  ),
  
  # ---- seeds (one per random component; RNGkind is set explicitly in init_run) ----
  seeds = list(main = 20261116, icc_boot = 2026111601, two_step_boot = 2026111602,
               residual_shuffle = 2026111603, precision_b1 = 2026111604, precision_g = 2026111605),
  
  # ---- simulated data (used only when SIMULATE = TRUE) ----
  sim = list(seed = 20261116)
)

# =============================================================================
# Run. Nothing below this line needs editing.
# =============================================================================

for (pkg in c("lme4", "Matrix", "nloptr", "sandwich", "clubSandwich", "mgcv"))
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Package not installed: ", pkg, call. = FALSE)
if (utils::packageVersion("clubSandwich") < "0.5.0") stop("clubSandwich 0.5 or later is required.", call. = FALSE)

CODE_FILES <- file.path(CFG$CODE_DIR, c("pnTTC_analysis_v21.R", "pnTTC_analysis_v21_functions.R",
                                        "pnTTC_analysis_v21_simulate.R", "pnTTC_analysis_v21_tests.R",
                                        "pnTTC_analysis_v21_prepare_inputs.R"))
source(CODE_FILES[2], encoding = "UTF-8")
source(CODE_FILES[3], encoding = "UTF-8")

# The tests source this file with PNTTC_NO_RUN = TRUE to load the configuration and
# the functions without running a stage.
if (!exists("PNTTC_NO_RUN") || !isTRUE(PNTTC_NO_RUN)) {
  if (isTRUE(CFG$LIST_COLUMNS_ONLY)) list_input_columns(CFG$paths$inputs) else run_stage(CFG, CODE_FILES)
}

