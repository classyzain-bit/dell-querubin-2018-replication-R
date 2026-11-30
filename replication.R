# =============================================================================
# Replication in R: Dell & Querubin (2018), "Nation Building Through Foreign
# Intervention: Evidence from Discontinuities in Military Strategies",
# Quarterly Journal of Economics 133(2). Bombing regression discontinuity.
# -----------------------------------------------------------------------------
# This script is a line-by-line R translation of the authors' Stata files:
#   firstclose.do  -> build_firstclose()   main analysis sample
#   plac_fs.do     -> build_plac_fs()      pre-period bombing (placebo)
#   plac_fs0.do    -> build_plac_fs0()     bombing in quarter t (placebo)
#   plac_out.do    -> build_plac_out()     pre-period outcomes (balance)
#   table2.do      -> Part 2, Table 2      first stage + bombing placebos
#   rd_reg.do,
#   table4.do      -> Part 2, Table 4      2SLS effect of bombing on outcomes
#   table1.do      -> Part 3, Table 1      covariate balance
#   mccrary.do     -> Part 3               density test
#   rd_plots.do    -> Part 2 and 3         RD figures
#
# HOW TO RUN
#   1. Download the authors' replication folder ("ReplicationFiles").
#   2. Paste its path in DATA_DIR below.
#   3. Click "Source" in RStudio (or Ctrl+Shift+S / Cmd+Shift+S).
# Packages install automatically the first time. All results are written to
# a folder "rd_output" inside DATA_DIR.
# =============================================================================

# install required packages

install.packages("tidyverse")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("readr")
install.packages("psych")
install.packages("corrplot")
install.packages("broom")
install.packages("MASS")

library("tidyverse")
library("ggplot2")
library("dplyr")
library("readr")
library("psych")
library("corrplot")
library("broom")
library("MASS")
install.packages(c("haven", "tidyverse", "fixest", "rdrobust",
                   "rddensity", "modelsummary"),
                 repos = "https://cloud.r-project.org")

for (p in c("haven", "tidyverse", "fixest", "rdrobust", "rddensity", "modelsummary")) {
  cat(sprintf("%-13s %s\n", p,
              if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "NOT INSTALLED"))
}
# =============================================================================
# PART 0. SETTINGS
# =============================================================================

# >>>>>>>>>>>>  PASTE THE PATH TO THE AUTHORS' REPLICATION FOLDER HERE  <<<<<<<<<
# Example: DATA_DIR <- "C:/Users/name/Downloads/ReplicationFiles"
# (use / not \ on Windows). Leave "" to pick any file inside that folder.
DATA_DIR <- "/Users/zainahmad/Downloads/ReplicationFiles"
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

# Input files (names exactly as in the authors' folder)
FILES <- c(
  min_dist = "min_dist.dta",                    # running variable, made by prep_RD.do
  controls = "controls.dta",                    # HES question-answer dummies
  vmc      = "vmc_prepped.dta",                 # bombing (fr_strikes_mean)
  lca      = "lca_q_all.dta",                   # LCA summary outcomes (sec_p1 ...)
  hes      = "hes_outcomes.dta",                # HES outcomes
  sitra    = "sitra_all.dta",                   # administrative military data
  tfes     = "TFES_HAMLET_PANEL_QUARTERLY.dta", # military operations
  nasva    = "nasva_yq.dta",                    # naval incidents
  pop      = "pop_g.dta"                        # population growth
)

# Bandwidth used in all main tables (table1.do, table2.do, table4.do: ".2")
BW <- 0.2

# Post-treatment windows in quarters (firstclose.do arguments startvar endvar)
WIN_IMMEDIATE  <- c(1, 1)    # bombing/outcomes in t+1
WIN_CUMULATIVE <- c(1, 12)   # t+1 to t+12 (until U.S. withdrawal)
WIN_PRE        <- c(1, 16)   # pre-period placebo (table1.do, table2.do)

# Question-answer controls: the Stata varlist "vmb22-vt54"
CONTROL_FIRST <- "vmb22"
CONTROL_LAST  <- "vt54"

# Main outcomes (table4.do). horizon = which bombing window instruments them.
TABLE4 <- data.frame(
  col     = 1:11,
  var     = c("sec_p1", "sec_p1", "en_pres", "guer_squad", "mainforce_squad",
              "en_base", "all_atk", "vc_infr_vilg", "part_vc_cont",
              "en_prop", "entax_vilg"),
  label   = c("Security LCA (t+1)", "Security LCA (cum)", "Armed VC present",
              "Village guerrilla squad", "VC main force squad", "VC base nearby",
              "VC attack on hamlet", "VC infrastructure active",
              "% HH participate in VC", "VC propaganda drive", "VC extorts population"),
  horizon = c("immediate", rep("cumulative", 10)),
  # Paper values. Only those confirmed from the paper text are entered;
  # add the rest from the published Table 4.
  paper_coef = c(-0.67, -0.64, NA, NA, NA, NA, NA, NA, NA, NA, NA),
  paper_se   = c(NA,     0.25, NA, NA, NA, NA, NA, NA, NA, NA, NA),
  stringsAsFactors = FALSE
)

# First stage and bombing placebos (table2.do). Paper values from the text:
# first stage +5.4 pp (F = 14.9) and +4.4 pp (F = 11.5). Bombing is a share,
# so the coefficients are 0.054 and 0.044.
TABLE2_PAPER <- data.frame(
  col   = c(1, 2, 3, 5, 6),
  label = c("t+1 (first stage)", "t (placebo)", "t-1 (placebo)",
            "Post, cumulative (first stage)", "Pre-period (placebo)"),
  paper_coef = c(0.054, NA, NA, 0.044, NA),
  paper_se   = c(NA, NA, NA, NA, NA),
  paper_F    = c(14.9, NA, NA, 11.5, NA),
  stringsAsFactors = FALSE
)

# Balance variables (table1.do), in the paper's row order
TABLE1 <- data.frame(
  var = c("sec_p1", "en_pres", "guer_squad", "mainforce_squad", "en_base",
          "all_atk", "vc_infr_vilg", "part_vc_cont", "en_prop", "entax_vilg",
          "fr_forces_mean", "fw_opday_dummy", "fw_init", "fw_d", "fr_d", "en_d",
          "admin_p1", "gvn_taxes", "village_comm", "chief_visit", "educ_p1",
          "prim_access", "sec_school_vilg", "health_p1", "pworks_under_constr",
          "soccap_p1", "civic_org_part", "phh_psdf", "econ_train",
          "self_dev_part", "selfdev_vilg", "youth_act", "vilg_council_meet",
          "econ_p1", "nonrice_food", "manuf_avail", "surplus_goods",
          "nofarm_sec", "p_own_vehic", "p_require_assist", "pop_g", "urban"),
  label = c("Security LCA", "Enemy forces present", "Village guerrilla squad",
            "VC main force squad", "VC base nearby", "VC attack",
            "Active VC infrastructure", "% HH participate VC", "VC propaganda",
            "VC taxation", "Friendly forces nearby", "US operations",
            "US initiated attacks", "US deaths", "SVN deaths", "VC deaths",
            "Administration LCA", "Local government taxes",
            "Village committee filled", "Local chief visits hamlet",
            "Education LCA", "Primary school access", "Secondary school access",
            "Health LCA", "Public works under construction", "Civic society LCA",
            "HH participation in civic orgs", "HH participation in PSDF",
            "HH participation in econ training", "HH participation in devo projects",
            "Self devo projects underway", "Youth organization exists",
            "Council meets regularly with citizens", "Economic LCA",
            "Non-rice food available", "Manufactures available",
            "Surplus goods produced", "Fields fallow due to insecurity",
            "HH with motorized vehicle", "HH require assistance to subsist",
            "Hamlet population growth", "Urban"),
  stringsAsFactors = FALSE
)
# Paper values for balance rows (from the paper text; add others from Table 1).
# window = "t-1" (table1.do columns 1-2) or "pre" (columns 3-4).
TABLE1_PAPER <- data.frame(
  var    = c("fr_strikes_mean", "fr_strikes_mean", "fr_d"),
  window = c("t-1", "pre", "pre"),
  paper_coef = c(-0.001, 0.020, 0.141),
  paper_se   = c(0.018, 0.016, 0.057),
  stringsAsFactors = FALSE
)

# Robustness (our additions; the paper's own robustness is in its appendix)
BW_GRID         <- c(0.10, 0.15, 0.20, 0.25, 0.30)  # bandwidth sensitivity
PLACEBO_CUTOFFS <- c(-0.10, -0.05, 0.05, 0.10)      # fake thresholds
PLACEBO_BW      <- 0.10                              # window around a fake cutoff
SIZE_TOLERANCE  <- 0.25   # "similar size" = within +/- 25% of the paper


# =============================================================================
# PACKAGES AND FOLDERS
# =============================================================================
packages <- c("haven", "tidyverse", "fixest", "rdrobust", "rddensity",
              "modelsummary")
missing_pkgs <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(haven); library(tidyverse); library(fixest)
  library(rdrobust); library(rddensity); library(modelsummary)
})
options(modelsummary_format_numeric_latex = "plain")

if (DATA_DIR == "") DATA_DIR <- dirname(file.choose())
if (!dir.exists(DATA_DIR)) stop("Folder not found: ", DATA_DIR, call. = FALSE)
DATA_DIR <- normalizePath(DATA_DIR, winslash = "/")
OUT <- file.path(DATA_DIR, "rd_output")
for (d in c("tables", "figures", "logs")) {
  dir.create(file.path(OUT, d), recursive = TRUE, showWarnings = FALSE)
}
tab <- function(f) file.path(OUT, "tables", f)
fig <- function(f) file.path(OUT, "figures", f)
LOG <- character(0)
logp <- function(...) { m <- paste0(...); cat(m, "\n"); LOG <<- c(LOG, m) }
logp("Data folder: ", DATA_DIR)


# =============================================================================
# HELPER FUNCTIONS (Stata equivalents)
# =============================================================================

# Read a .dta file and drop Stata value labels
read_input <- function(key) {
  p <- file.path(DATA_DIR, FILES[[key]])
  if (!file.exists(p)) stop("File not found: ", p, call. = FALSE)
  d <- zap_labels(read_dta(p))
  if ("qdate" %in% names(d)) d$qdate <- as_q(d$qdate)
  d
}

# Stata quarterly dates: yq(1970, 1) = 40 (quarters since 1960q1)
yq   <- function(y, q) (y - 1960) * 4 + (q - 1)
as_q <- function(v) {
  if (inherits(v, "Date")) {
    (as.integer(format(v, "%Y")) - 1960) * 4 + (as.integer(format(v, "%m")) - 1) %/% 3
  } else as.numeric(v)
}

# Stata varlist range "a-b": all columns from a to b in data order
col_range <- function(nms, from, to) {
  i <- match(from, nms); j <- match(to, nms)
  if (is.na(i) || is.na(j)) {
    stop("Variable range ", from, "-", to, " not found. Check the column names.",
         call. = FALSE)
  }
  nms[i:j]
}

# Stata "merge": master values win for shared variables in matched rows.
# keep = which _merge codes to keep (1 = master only, 2 = using only, 3 = both)
stata_merge <- function(master, using, by, keep = 1:3) {
  master$.in_m <- TRUE; using$.in_u <- TRUE
  shared <- setdiff(intersect(names(master), names(using)), c(by, ".in_m", ".in_u"))
  out <- full_join(master, using, by = by, suffix = c("", ".using"))
  code <- ifelse(!is.na(out$.in_m) & !is.na(out$.in_u), 3L,
                 ifelse(!is.na(out$.in_m), 1L, 2L))
  for (v in shared) {
    u <- paste0(v, ".using")
    out[[v]][code == 2L] <- out[[u]][code == 2L]
    out[[u]] <- NULL
  }
  out <- out[code %in% keep, , drop = FALSE]
  out$.in_m <- NULL; out$.in_u <- NULL
  out
}

mean_or_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

# Stata "collapse (mean) ..., by(usid)" over all numeric variables
collapse_mean <- function(d, drop = character(0)) {
  vars <- setdiff(names(d)[sapply(d, is.numeric)], c("usid", drop))
  d %>% group_by(usid) %>%
    summarise(across(all_of(vars), mean_or_na), .groups = "drop")
}


# =============================================================================
# PART 1. BUILD THE DATA (translation of firstclose.do and the placebo .do files)
# =============================================================================

# --- 1a. Outcome panel used by firstclose.do (bw-independent) -----------------
# Bombing 1970q1-1972q4, then each outcome file merged 1:1 by usid qdate,
# keeping only rows that exist in the bombing panel ("drop if _merge==1",
# where the new file is the master).
build_post_panel <- function() {
  in_period <- function(d) d %>% filter(qdate >= yq(1970, 1), qdate <= yq(1972, 4))
  post <- read_input("vmc") %>% in_period() %>% filter(!is.na(fr_strikes_mean))
  for (k in c("lca", "hes", "sitra", "tfes", "nasva", "pop")) {
    d <- read_input(k) %>% in_period()
    post <- stata_merge(d, post, by = c("usid", "qdate"), keep = 2:3)
    logp("Merged ", FILES[[k]], " into the outcome panel: ", nrow(post), " rows")
  }
  rename(post, outcomedate = qdate)
}

# --- 1b. RD panel: min_dist + controls, end-of-quarter months, 1970q1-1972q3 --
build_rd_base <- function() {
  md   <- read_input("min_dist")
  ctrl <- read_input("controls")
  key  <- c(col_range(names(md), "corps", "vilg"), "ham", "date")
  rd   <- stata_merge(md, ctrl, by = key, keep = 3)
  
  # Keep months when the HES score is updated with new quarterly data
  rd <- rd %>% filter(mth %in% c(3, 6, 9, 12))
  
  # Set first category to omitted category ("capture drop `V'1")
  base_vars <- c("vmb2","vb2","vb3","vb4","hmb2","hmb3","hmb4","hmd1","hmd2","hmd5",
                 "vmb1","hmc1","hmc2","hmd3","hmd4","hmd6","hd5","hr5","vt6","hmd7","hc1","hc2",
                 "hc3","hc4","hc5","he2","vc1","vc2","vc3","vc4","vc5","vc6","hmc3","vmc1","hd1",
                 "hd2","hd3","hd4","he3","vd1","vd2","vd4","vd5","vd6","hmc4","hc6","hc7","hb2",
                 "hf1","hf2","hmb5","hmb6","hmb7","hmb8","hb1","vb1","he1","he4","hf5","ve1","ve2",
                 "ve3","ve4","ve5","ve7","vf5","vf6","he5","hf4","hf6","hn2","vf7","hg1","hg2",
                 "hg3","hg4","vg1","vg2","vg3","hf3","vf1","vf2","vf3","vf4","hp1","hp2","vp1",
                 "vp2","vp3","vp4","hr1","hr2","hr3","hr4","vr1","vr2","vr3","hs1","hs2","hs3",
                 "hs4","hs5","hn1","vn1","vn2","vn3","vn4","vn5","ve6","hl1","hl2","hl3","vb5",
                 "vl1","vl2","vl3","vt1","vt2","vt3","vt4","vt5")
  rd <- rd[, setdiff(names(rd), paste0(base_vars, "1"))]
  
  CONTROLS <<- col_range(names(rd), CONTROL_FIRST, CONTROL_LAST)
  logp("Question-answer controls (", CONTROL_FIRST, "-", CONTROL_LAST, "): ",
       length(CONTROLS), " variables")
  
  # Period when the score was in use, with a t+1 quarter before withdrawal
  rd <- rd %>% filter(qdate >= yq(1970, 1), qdate <= yq(1972, 3))
  
  # RD terms: slope by threshold, and extra slope above the threshold
  for (t in c("ab", "bc", "cd", "de")) {
    rd[[paste0("md_", t)]]     <- rd$min_dist * rd[[t]]
    rd[[paste0("md_abv_", t)]] <- rd$min_dist * rd$above * rd[[t]]
  }
  rd
}

# Keep hamlets within the bandwidth, first time each is near a threshold
first_close <- function(rd, bw) {
  sort_var <- if ("date" %in% names(rd)) "date" else "qdate"
  rd %>%
    filter(!is.na(min_dist), abs(min_dist) < bw) %>%
    arrange(usid, .data[[sort_var]]) %>%
    distinct(usid, .keep_all = TRUE) %>%
    rename(closedate = qdate)
}

finish <- function(d) {
  d$below <- 1 - d$above
  if ("villageid" %in% names(d)) {
    d$districtid <- as.numeric(substr(format(d$villageid, scientific = FALSE,
                                             trim = TRUE), 1, 5))
  }
  rename(d, qdate = closedate)
}

# --- firstclose.do: bombing and outcomes averaged over quarters after t --------
build_firstclose <- function(bw, startvar, endvar) {
  data <- first_close(RD_BASE, bw)
  m <- stata_merge(data, POST, by = "usid", keep = 3) %>%
    filter(outcomedate > closedate) %>%
    mutate(diff = outcomedate - closedate) %>%
    filter(diff <= endvar, diff >= startvar)
  agg <- collapse_mean(m[, c("usid", POST_VARS)])
  finish(stata_merge(agg, data, by = "usid", keep = 3))
}

# --- plac_fs.do: bombing averaged over quarters BEFORE t -------------------------
build_plac_fs <- function(bw, startvar, endvar) {
  data <- first_close(RD_BASE, bw)
  m <- stata_merge(data, AIR_ALL, by = "usid", keep = 3) %>%
    filter(outcomedate <= closedate) %>%
    mutate(diff = closedate - outcomedate) %>%
    filter(diff <= endvar, diff >= startvar)
  agg <- collapse_mean(m[, c("usid", "fr_strikes_mean")])
  finish(stata_merge(agg, data, by = "usid", keep = 3))
}

# --- plac_fs0.do: bombing in the same quarter t -----------------------------------
build_plac_fs0 <- function(bw) {
  data <- first_close(RD_BASE, bw)
  m <- stata_merge(data, AIR_ALL, by = "usid", keep = 3) %>%
    filter(outcomedate == closedate)
  agg <- collapse_mean(m[, c("usid", "fr_strikes_mean")])
  finish(stata_merge(agg, data, by = "usid", keep = 3))
}

# --- plac_out.do: outcomes averaged over quarters BEFORE t (balance) -------------
build_plac_out <- function(bw, startvar, endvar, bomb_period = 12) {
  data <- first_close(RD_BASE, bw)
  # hamlets with post-period bombing (placout)
  pb <- stata_merge(data, AIR_ALL, by = "usid", keep = 3) %>%
    filter(outcomedate > closedate) %>%
    mutate(diff = outcomedate - closedate) %>%
    filter(diff <= bomb_period)
  placout <- stata_merge(collapse_mean(pb[, c("usid", "fr_strikes_mean")]),
                         data, by = "usid", keep = 3)
  # pre-period outcome panel
  temp <- read_input("lca") %>% filter(qdate <= yq(1972, 4))
  temp <- stata_merge(read_input("hes") %>% filter(qdate <= yq(1972, 4)),
                      temp, by = c("usid", "qdate"), keep = c(1, 3))
  temp <- stata_merge(read_input("pop") %>% filter(qdate <= yq(1972, 4), qdate >= yq(1969, 3)),
                      temp, by = c("usid", "qdate"))
  sitra <- read_input("sitra") %>% filter(qdate >= yq(1969, 3), qdate <= yq(1972, 4))
  if ("en_init" %in% names(sitra)) sitra <- rename(sitra, en_init_sitra = en_init)
  temp <- stata_merge(sitra, temp, by = c("usid", "qdate"))
  vmc <- read_input("vmc") %>% filter(!is.na(fr_strikes_mean)) %>%
    select(usid, qdate, any_of("fr_forces_mean"))
  temp <- stata_merge(vmc, temp, by = c("usid", "qdate")) %>%
    rename(outcomedate = qdate)
  outcome_vars <- setdiff(names(temp)[sapply(temp, is.numeric)], c("usid", "outcomedate"))
  
  m <- stata_merge(temp, placout, by = "usid", keep = 3) %>%
    filter(outcomedate <= closedate) %>%
    mutate(diff = closedate - outcomedate) %>%
    filter(diff >= startvar, diff <= endvar)
  agg <- collapse_mean(m[, c("usid", intersect(c("fr_strikes_mean", outcome_vars), names(m)))])
  finish(stata_merge(agg, placout, by = "usid", keep = 3))
}

# --- Build everything ---------------------------------------------------------------
logp("\n=== PART 1: Building the data ===")
POST      <- build_post_panel()
POST_VARS <- setdiff(names(POST)[sapply(POST, is.numeric)], c("usid", "outcomedate"))
AIR_ALL   <- read_input("vmc") %>% filter(!is.na(fr_strikes_mean)) %>%
  select(usid, qdate, fr_strikes_mean) %>% rename(outcomedate = qdate)
RD_BASE   <- build_rd_base()

D_IMM  <- build_firstclose(BW, WIN_IMMEDIATE[1],  WIN_IMMEDIATE[2])
D_CUM  <- build_firstclose(BW, WIN_CUMULATIVE[1], WIN_CUMULATIVE[2])
D_T    <- build_plac_fs0(BW)
D_TM1  <- build_plac_fs(BW, 1, 1)
D_PRE  <- build_plac_fs(BW, WIN_PRE[1], WIN_PRE[2])
D_OUT1  <- build_plac_out(BW, 1, 1)
D_OUT16 <- build_plac_out(BW, WIN_PRE[1], WIN_PRE[2])

logp("Hamlets: immediate sample ", nrow(D_IMM), ", cumulative sample ", nrow(D_CUM))
logp("min_dist range in main sample: ", round(min(D_IMM$min_dist), 3), " to ",
     round(max(D_IMM$min_dist), 3), "; share below = ", round(mean(D_IMM$below), 3))
logp("Check: above==1 should mean min_dist>=0. Share consistent: ",
     round(mean((D_IMM$min_dist >= 0) == (D_IMM$above == 1)), 3))
write_csv(D_IMM, file.path(OUT, "firstclose_post_bw20_1_1.csv"))
write_csv(D_CUM, file.path(OUT, "firstclose_post_bw20_1_12.csv"))


# =============================================================================
# REGRESSION HELPERS (rd_reg.do / table2.do specification)
# =============================================================================
# regress y below md_* ab bc cd de i.qdate vmb22-vt54 [aw=oweight20],
#         nocons robust cluster(villageid)
MD_TERMS <- c(paste0("md_", c("ab", "bc", "cd", "de")),
              paste0("md_abv_", c("ab", "bc", "cd", "de")))
rhs_terms <- function() c(MD_TERMS, "ab", "bc", "cd", "de", "i(qdate)", CONTROLS)

# The threshold dummies ab..de sum to one, so they replace the constant
# ("nocons"). fixest keeps a constant and drops one collinear dummy instead:
# the fitted model and the coefficient on below are identical.
run_ols <- function(d, y, w = "oweight20") {
  f <- as.formula(paste(y, "~", paste(c("below", rhs_terms()), collapse = " + ")))
  feols(f, data = d, weights = as.formula(paste0("~", w)), cluster = ~villageid,
        notes = FALSE, warn = FALSE)
}

# ivregress 2sls y (fr_strikes_mean = below) ...  (rd_reg.do)
run_iv <- function(d, y, w = "oweight20") {
  f <- as.formula(paste(y, "~", paste(rhs_terms(), collapse = " + "),
                        "| fr_strikes_mean ~ below"))
  feols(f, data = d, weights = as.formula(paste0("~", w)), cluster = ~villageid,
        notes = FALSE, warn = FALSE)
}

summ_model <- function(m, d, y, term, w = "oweight20") {
  ct <- coeftable(m)
  if (!term %in% rownames(ct)) {
    return(data.frame(estimate = NA, std_error = NA, p_value = NA, n = NA,
                      clusters = NA, mean_y = NA, first_stage_F = NA))
  }
  idx <- obs(m)
  Fs <- if (term == "fit_fr_strikes_mean") {
    tryCatch(fitstat(m, "ivwald1")[[1]]$stat, error = function(e) NA)
  } else (ct[term, 1] / ct[term, 2])^2
  data.frame(estimate = ct[term, 1], std_error = ct[term, 2], p_value = ct[term, 4],
             n = nobs(m), clusters = n_distinct(d$villageid[idx]),
             mean_y = weighted.mean(d[[y]][idx], d[[w]][idx], na.rm = TRUE),
             first_stage_F = Fs, row.names = NULL)
}

extra_rows <- function(models, rows) {
  r <- as.data.frame(rbind(sapply(rows, function(z) z$clusters),
                           sapply(rows, function(z) formatC(z$mean_y, format = "f", digits = 2))))
  r <- cbind(term = c("Clusters", "Mean"), r)
  names(r) <- c("term", names(models)); r
}
save_table <- function(models, rows, coef_map, name, title, add_F = FALSE) {
  ex <- extra_rows(models, rows)
  if (add_F) ex <- rbind(ex, c("F stat (first stage)",
                               sapply(rows, function(z) formatC(z$first_stage_F, format = "f", digits = 2))))
  for (ext in c("html", "tex")) {
    modelsummary(models, coef_map = coef_map, stars = TRUE, gof_map = "nobs",
                 add_rows = ex, title = title,
                 notes = paste("Bandwidth", BW, "; weights oweight20; SEs clustered by village;",
                               "controls: RD slopes by threshold and side, threshold dummies,",
                               "quarter FE, question-answer dummies."),
                 output = tab(paste0(name, ".", ext)))
  }
}

# RD plot as in rd_plots.do: residualize on threshold dummies, bins of bw/10,
# linear fit on each side within the bandwidth (weights oweight20)
rd_plot <- function(d, y, title, ylab, file, bw = BW) {
  d <- d[!is.na(d[[y]]) & abs(d$min_dist) < bw, ]
  r <- lm(as.formula(paste(y, "~ 0 + ab + bc + cd + de")), data = d, weights = oweight20)
  d$resid <- d[[y]] - predict(r, newdata = d)
  inc <- bw / 10
  d$bin <- ifelse(d$min_dist < 0, -(floor(-d$min_dist / inc) + 0.5) * inc,
                  (floor(d$min_dist / inc) + 0.5) * inc)
  bins <- d %>% group_by(bin) %>% summarise(resid = mean(resid), x = mean(min_dist), .groups = "drop")
  side <- function(s) {
    ds <- d[if (s == "below") d$min_dist < 0 else d$min_dist > 0, ]
    f <- lm(resid ~ min_dist, data = ds, weights = oweight20)
    g <- data.frame(min_dist = seq(min(ds$min_dist), max(ds$min_dist), length.out = 50))
    p <- predict(f, newdata = g, se.fit = TRUE)
    data.frame(g, fit = p$fit, lo = p$fit - 1.96 * p$se.fit, hi = p$fit + 1.96 * p$se.fit, side = s)
  }
  lines <- rbind(side("below"), side("above"))
  p <- ggplot() +
    geom_ribbon(data = lines, aes(min_dist, ymin = lo, ymax = hi, group = side), fill = "grey85") +
    geom_line(data = lines, aes(min_dist, fit, group = side), linewidth = 0.8) +
    geom_point(data = bins, aes(x, resid)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    labs(title = title, x = "Distance to threshold in period t", y = ylab) +
    theme_bw()
  ggsave(fig(file), p, width = 7, height = 4.5, dpi = 300)
}


# =============================================================================
# PART 2. FIRST STAGE (TABLE 2) AND MAIN OUTCOMES (TABLE 4)
# =============================================================================
logp("\n=== PART 2: Table 2 (first stage and bombing placebos) ===")
t2_data <- list(`(1) t+1` = D_IMM, `(2) t` = D_T, `(3) t-1` = D_TM1,
                `(5) Post` = D_CUM, `(6) Pre` = D_PRE)
t2_models <- lapply(t2_data, run_ols, y = "fr_strikes_mean")
t2_rows   <- Map(summ_model, t2_models, t2_data,
                 MoreArgs = list(y = "fr_strikes_mean", term = "below"))
save_table(t2_models, t2_rows, c(below = "Below"), "table2_first_stage",
           "Table 2: Dependent variable is share of months with bombing/artillery")
t2 <- bind_rows(t2_rows, .id = "column")
print(t2, digits = 3)
write_csv(t2, tab("table2_first_stage.csv"))
logp("Table 2 columns 4 and 7 (1969 placebos, plac69.do) are not translated.")

logp("\n=== PART 2: Table 4 (2SLS effect of bombing) ===")
t4_models <- list(); t4_rf <- list(); t4_rows <- list(); rf_rows <- list()
for (i in seq_len(nrow(TABLE4))) {
  d <- if (TABLE4$horizon[i] == "immediate") D_IMM else D_CUM
  y <- TABLE4$var[i]; lab <- paste0("(", TABLE4$col[i], ") ", TABLE4$label[i])
  if (!y %in% names(d)) { logp("WARNING: ", y, " not in data, skipped."); next }
  t4_models[[lab]] <- run_iv(d, y)
  t4_rows[[lab]]   <- summ_model(t4_models[[lab]], d, y, "fit_fr_strikes_mean")
  t4_rf[[lab]]     <- run_ols(d, y)
  rf_rows[[lab]]   <- summ_model(t4_rf[[lab]], d, y, "below")
}
save_table(t4_models, t4_rows, c(fit_fr_strikes_mean = "Bombing"), "table4_main_outcomes",
           "Table 4: 2SLS effect of bombing (instrument: below threshold)", add_F = TRUE)
save_table(t4_rf, rf_rows, c(below = "Below"), "table4_reduced_form",
           "Reduced form: effect of being below the threshold")
t4 <- bind_rows(t4_rows, .id = "column")
print(t4, digits = 3)
write_csv(t4, tab("table4_main_outcomes.csv"))
write_csv(bind_rows(rf_rows, .id = "column"), tab("table4_reduced_form.csv"))

# rdrobust cross-check (pooled thresholds, no controls, robust bias-corrected CI)
rdr <- function(d, y, fuzzy = NULL, label) {
  ok <- !is.na(d[[y]]) & !is.na(d$min_dist)
  if (!is.null(fuzzy)) ok <- ok & !is.na(d[[fuzzy]])
  a <- list(y = d[[y]][ok], x = d$min_dist[ok], c = 0, cluster = d$villageid[ok])
  if (!is.null(fuzzy)) a$fuzzy <- d[[fuzzy]][ok]
  r <- tryCatch(do.call(rdrobust, a), error = function(e) NULL)
  if (is.null(r)) return(data.frame(label = label, estimate = NA))
  s <- if (is.null(fuzzy)) -1 else 1    # rdrobust measures above minus below
  ci <- sort(s * r$ci[3, ])
  data.frame(label = label, estimate = s * r$coef[1, 1], robust_ci_low = ci[1],
             robust_ci_high = ci[2], robust_p = r$pv[3, 1], bandwidth = r$bws[1, 1],
             n_effective = sum(r$N_h), row.names = NULL)
}
rdr_out <- bind_rows(
  rdr(D_IMM, "fr_strikes_mean", label = "First stage t+1"),
  rdr(D_CUM, "fr_strikes_mean", label = "First stage cumulative"),
  rdr(D_IMM, "sec_p1", "fr_strikes_mean", "Security LCA t+1 (fuzzy)"),
  rdr(D_CUM, "sec_p1", "fr_strikes_mean", "Security LCA cum (fuzzy)"))
write_csv(rdr_out, tab("rdrobust_crosscheck.csv"))
print(rdr_out, digits = 3)

# Figures (rd_plots.do)
rd_plot(D_IMM, "fr_strikes_mean", "First stage", "Bombing in period t+1", "fig_bomb_immed.png")
rd_plot(D_CUM, "fr_strikes_mean", "First stage", "Bombing until U.S. withdrawal", "fig_bomb_cum.png")
rd_plot(D_T,   "fr_strikes_mean", "Placebo", "Bombing in period t", "fig_bomb_t.png")
rd_plot(D_TM1, "fr_strikes_mean", "Placebo", "Bombing in period t-1", "fig_bomb_tm1.png")
rd_plot(D_PRE, "fr_strikes_mean", "Placebo", "Pre-period bombing", "fig_bomb_pre.png")
for (v in c("sec_p1", "en_pres", "vc_infr_vilg", "village_comm", "prim_access",
            "civic_org_part", "fw_init")) {
  if (v %in% names(D_CUM)) rd_plot(D_CUM, v, v, "Residual (cumulative)", paste0("fig_", v, "_cum.png"))
}


# =============================================================================
# PART 3. VALIDITY CHECKS
# =============================================================================

# --- 3a. Covariate balance (table1.do) ------------------------------------------
logp("\n=== PART 3a: Table 1 (balance) ===")
bal_one <- function(d, y, window) {
  if (!y %in% names(d) || all(is.na(d[[y]]))) return(NULL)
  m <- tryCatch(run_ols(d, y), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  cbind(var = y, window = window, summ_model(m, d, y, "below"))
}
t1 <- bind_rows(
  bal_one(D_TM1, "fr_strikes_mean", "t-1"),
  bal_one(D_PRE, "fr_strikes_mean", "pre"),
  bind_rows(lapply(TABLE1$var, function(v) bal_one(D_OUT1, v, "t-1"))),
  bind_rows(lapply(TABLE1$var, function(v) bal_one(D_OUT16, v, "pre"))))
t1 <- left_join(t1, rbind(data.frame(var = "fr_strikes_mean", label = "Bombing"), TABLE1), by = "var")
write_csv(t1, tab("table1_balance.csv"))
t1_wide <- t1 %>%
  mutate(cell = paste0(formatC(estimate, format = "f", digits = 3),
                       ifelse(p_value < .01, "***", ifelse(p_value < .05, "**", ifelse(p_value < .1, "*", ""))),
                       " (", formatC(std_error, format = "f", digits = 3), ")")) %>%
  select(label, window, cell) %>%
  pivot_wider(names_from = window, values_from = cell)
print(t1_wide, n = Inf)
n_sig <- sum(t1$p_value < 0.05, na.rm = TRUE)
logp("Balance: ", n_sig, " of ", nrow(t1), " coefficients significant at 5% (about ",
     round(0.05 * nrow(t1), 1), " expected by chance).")

# --- 3b. Density test (mccrary.do uses firstclose 1 1 1, i.e. the full range) ----
logp("\n=== PART 3b: Density test ===")
D_DENS <- build_firstclose(1, 1, 1)
dens <- rddensity(X = D_DENS$min_dist, c = 0)
dens_out <- data.frame(n = nrow(D_DENS), t_stat = dens$test$t_jk, p_value = dens$test$p_jk)
write_csv(dens_out, tab("density_test.csv"))
logp("rddensity: T = ", round(dens$test$t_jk, 3), ", p = ", round(dens$test$p_jk, 3))
inc <- 0.01
bins <- D_DENS %>%
  mutate(bin = ifelse(min_dist < 0, -(floor(-min_dist / inc) + 0.5) * inc,
                      (floor(min_dist / inc) + 0.5) * inc)) %>%
  count(bin)
p <- ggplot(bins, aes(bin, n)) + geom_point() +
  geom_smooth(data = filter(bins, bin < 0), method = "lm", formula = y ~ x, colour = "black", fill = "grey85") +
  geom_smooth(data = filter(bins, bin > 0), method = "lm", formula = y ~ x, colour = "black", fill = "grey85") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Density of the running variable (as in mccrary.do)",
       subtitle = sprintf("rddensity test: T = %.2f, p = %.3f", dens$test$t_jk, dens$test$p_jk),
       x = "Distance to threshold in period t", y = "Observations") +
  theme_bw()
ggsave(fig("fig_density.png"), p, width = 7, height = 4.5, dpi = 300)

# --- 3c. Bandwidth sensitivity ---------------------------------------------------
# The sample itself depends on the bandwidth (first time within bw), so the
# data are rebuilt for each bandwidth. Triangular weights are recomputed for
# each bandwidth; at BW the authors' oweight20 is used.
logp("\n=== PART 3c: Bandwidth sensitivity ===")
bw_rows <- list()
for (h in BW_GRID) {
  for (hz in c("immediate", "cumulative")) {
    win <- if (hz == "immediate") WIN_IMMEDIATE else WIN_CUMULATIVE
    d <- build_firstclose(h, win[1], win[2])
    d$w_h <- if (isTRUE(all.equal(h, BW))) d$oweight20 else
      pmax(0, 1 - abs(d$min_dist) / max(abs(d$min_dist)))
    fs <- summ_model(run_ols(d, "fr_strikes_mean", "w_h"), d, "fr_strikes_mean", "below", "w_h")
    bw_rows[[length(bw_rows) + 1]] <- cbind(bandwidth = h, label = paste("First stage,", hz), fs)
    for (i in which(TABLE4$horizon == hz)) {
      y <- TABLE4$var[i]
      if (!y %in% names(d)) next
      r <- tryCatch(summ_model(run_iv(d, y, "w_h"), d, y, "fit_fr_strikes_mean", "w_h"),
                    error = function(e) NULL)
      if (!is.null(r)) bw_rows[[length(bw_rows) + 1]] <- cbind(bandwidth = h, label = TABLE4$label[i], r)
    }
  }
}
bw_sens <- bind_rows(bw_rows)
write_csv(bw_sens, tab("bandwidth_sensitivity.csv"))
p <- ggplot(bw_sens, aes(bandwidth, estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = BW, colour = "grey60") +
  geom_pointrange(aes(ymin = estimate - 1.96 * std_error, ymax = estimate + 1.96 * std_error)) +
  facet_wrap(~ label, scales = "free_y") +
  labs(title = "Bandwidth sensitivity (grey line = paper's bandwidth)",
       x = "Bandwidth", y = "Estimate with 95% CI") + theme_bw()
ggsave(fig("fig_bandwidth_sensitivity.png"), p, width = 11, height = 7, dpi = 300)

# --- 3d. Placebo cutoffs ------------------------------------------------------------
# Pretend the threshold is at c. Only hamlets on the same side of the true
# threshold are used, so the real jump cannot leak into the placebo.
logp("\n=== PART 3d: Placebo cutoffs ===")
placebo_one <- function(d, y, c0) {
  s <- d[if (c0 < 0) d$min_dist < 0 else d$min_dist >= 0, ]
  s$min_dist <- s$min_dist - c0
  s <- s[abs(s$min_dist) < PLACEBO_BW, ]
  s$above <- as.integer(s$min_dist >= 0); s$below <- 1 - s$above
  for (t in c("ab", "bc", "cd", "de")) {
    s[[paste0("md_", t)]]     <- s$min_dist * s[[t]]
    s[[paste0("md_abv_", t)]] <- s$min_dist * s$above * s[[t]]
  }
  s$w_p <- pmax(0, 1 - abs(s$min_dist) / PLACEBO_BW)
  r <- tryCatch(summ_model(run_ols(s, y, "w_p"), s, y, "below", "w_p"), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  cbind(cutoff = c0, r)
}
pl <- list()
for (spec in list(list(D_IMM, "fr_strikes_mean", "First stage t+1"),
                  list(D_CUM, "fr_strikes_mean", "First stage cumulative"),
                  list(D_CUM, "sec_p1", "Security LCA cum (reduced form)"))) {
  true <- summ_model(run_ols(spec[[1]], spec[[2]]), spec[[1]], spec[[2]], "below")
  pl[[length(pl) + 1]] <- cbind(label = spec[[3]], cutoff = 0, true)
  for (c0 in PLACEBO_CUTOFFS) {
    r <- placebo_one(spec[[1]], spec[[2]], c0)
    if (!is.null(r)) pl[[length(pl) + 1]] <- cbind(label = spec[[3]], r)
  }
}
placebo <- bind_rows(pl)
write_csv(placebo, tab("placebo_cutoffs.csv"))
p <- ggplot(placebo, aes(factor(cutoff), estimate, colour = cutoff == 0)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(ymin = estimate - 1.96 * std_error, ymax = estimate + 1.96 * std_error)) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "grey55"),
                      labels = c(`TRUE` = "True threshold", `FALSE` = "Placebo"), name = NULL) +
  facet_wrap(~ label, scales = "free_y") +
  labs(title = "Placebo cutoffs", x = "Cutoff (distance to threshold)",
       y = "Coefficient on below, 95% CI") + theme_bw()
ggsave(fig("fig_placebo_cutoffs.png"), p, width = 10, height = 4.5, dpi = 300)


# =============================================================================
# DISCREPANCY LOG: replication next to the paper
# =============================================================================
logp("\n=== Comparison with the paper ===")
fmtn <- function(x, d = 3) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
judge <- function(pc, ps, oc, op, balance = FALSE) {
  if (is.na(pc)) return("Paper value not entered in Part 0")
  if (is.na(oc)) return("Not estimated")
  psig <- if (!is.na(ps)) abs(pc / ps) > 1.96 else NA
  osig <- op < 0.05
  if (balance) {
    if (is.na(psig)) return("")
    return(ifelse(psig == osig, "Matches (same significance)", "Significance differs"))
  }
  notes <- c()
  if (sign(oc) != sign(pc)) notes <- c(notes, "SIGN DIFFERS")
  ratio <- oc / pc
  if (abs(ratio) > 50 && abs(ratio) < 200) notes <- c(notes, "units differ (share vs %)")
  else if (abs(ratio - 1) > SIZE_TOLERANCE) notes <- c(notes, sprintf("size differs by %.0f%%", 100 * abs(ratio - 1)))
  if (!is.na(psig) && psig != osig) notes <- c(notes, "significance differs")
  if (length(notes) == 0) "Matches: sign, size and significance" else paste(notes, collapse = "; ")
}
cmp <- bind_rows(
  t2 %>% mutate(col = as.numeric(sub("^\\((\\d+)\\).*", "\\1", column))) %>%
    inner_join(TABLE2_PAPER, by = "col") %>% mutate(group = "Table 2", item = label),
  t4 %>% mutate(col = as.numeric(sub("^\\((\\d+)\\).*", "\\1", column))) %>%
    inner_join(TABLE4[, c("col", "label", "paper_coef", "paper_se")], by = "col") %>%
    mutate(group = "Table 4", item = label),
  t1 %>% inner_join(TABLE1_PAPER, by = c("var", "window")) %>%
    mutate(group = "Table 1", item = paste(label, window)))
cmp$note <- mapply(judge, cmp$paper_coef, cmp$paper_se, cmp$estimate, cmp$p_value,
                   cmp$group == "Table 1")
stars_of <- function(p) ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", "")))
md <- cmp %>% transmute(
  Table = group, Item = item,
  Paper = ifelse(is.na(paper_coef), "not entered",
                 paste0(fmtn(paper_coef), ifelse(is.na(paper_se), "", paste0(" (", fmtn(paper_se), ")")))),
  Replication = paste0(fmtn(estimate), stars_of(p_value), " (", fmtn(std_error), ")"),
  N = n, Clusters = clusters, Note = note)
lines <- c("## Replication results next to the paper", "",
           paste("|", paste(names(md), collapse = " | "), "|"),
           paste("|", paste(rep("---", ncol(md)), collapse = " | "), "|"),
           apply(md, 1, function(r) paste("|", paste(r, collapse = " | "), "|")), "",
           "Not translated: Table 2 columns 4 and 7 (1969 placebos, plac69.do).")
writeLines(lines, file.path(OUT, "results_vs_paper.md"))
write_csv(cmp %>% mutate(likely_reason = ""), file.path(OUT, "logs", "discrepancy_log.csv"))
cat(lines, sep = "\n")

writeLines(LOG, file.path(OUT, "logs", "run_log.txt"))
writeLines(capture.output(sessionInfo()), file.path(OUT, "logs", "sessionInfo.txt"))
cat("\nDone. Results are in:", OUT, "\n")

