# ============================================================
# Real Expenditure -> Real & Nominal Industry GVA
# build_io_model.R
#
# Maps expenditure-side aggregates (C, G, I, dI, X) to gross value
# added by industry, using a constant-price Leontief model built from
# the ABS 2023-24 Input-Output tables (5209.0.55.001).
#
#   E by component  --(domestic final demand, Table 5)-->
#   product final demand  --(Leontief inverse L_d)-->
#   gross output  --(value-added ratio v)-->  GVA by industry
#
# Runs the pipeline twice (real and nominal inputs) for dual output,
# and backtests modelled real GVA growth against ABS actuals (5204.0
# GVA by industry) to derive per-division bias corrections.
# ============================================================

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
log_con <- file("outputs/build_log.txt", open = "wt")
sink(log_con, split = TRUE); sink(log_con, type = "message", append = TRUE)

pkgs <- c("readxl")
new_pkgs <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs) > 0)
  install.packages(new_pkgs, repos = "https://cloud.r-project.org", quiet = TRUE)
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
options(scipen = 999, digits = 6)

# ── Helpers ───────────────────────────────────────────────────
to_num <- function(x) {
  x <- trimws(as.character(x)); x[x %in% c("-", "–", "—", "")] <- "0"
  suppressWarnings(as.numeric(x))
}
norm_lbl <- function(s) tolower(gsub("[[:space:]]+", " ", s))  # collapse embedded newlines

# ============================================================
# SECTION 1 — DOWNLOAD
# ============================================================
cat("\n════ SECTION 1 — DOWNLOAD ══════════════════════════════════\n")
dir.create("data", showWarnings = FALSE)

# IO base year (price & reference base). 2023-24 is the chain-volume reference
# year in the current 5204.0 release, so real levels need no rebasing.
base_fy  <- 2024L          # FY ending June 2024 = financial year 2023-24
base_lbl <- "2023-24"
abs_root <- "https://www.abs.gov.au/statistics/economy/national-accounts/"
io_url   <- paste0(abs_root, "australian-national-accounts-input-output-tables/2023-24/",
                   "5209055001DO001_202324.xlsx")
exp_url  <- paste0(abs_root, "australian-system-national-accounts/2024-25/",
                   "5204002_Expenditure_on_GDP.xlsx")
gva_url  <- paste0(abs_root, "australian-system-national-accounts/2024-25/",
                   "5204005_GVA_by_Industry.xlsx")
bop_url  <- paste0("https://www.abs.gov.au/statistics/economy/international-trade/",
                   "balance-payments-and-international-investment-position-australia/",
                   "mar-2026/530206.xlsx")   # 5302.0 Table 6 Goods credits (non-monetary gold)

io_file  <- "data/5209055001DO001_202324.xlsx"
exp_file <- "data/5204002_Expenditure_on_GDP.xlsx"
gva_file <- "data/5204005_GVA_by_Industry.xlsx"
bop_file <- "data/530206.xlsx"

safe_dl <- function(url, dest) {
  if (file.exists(dest)) { cat("  [SKIP]", basename(dest), "\n"); return() }
  cat("  [DL]", url, "\n")
  tryCatch(download.file(url, dest, mode = "wb", quiet = TRUE),
           error = function(e) stop("Download failed: ", e$message))
  cat(sprintf("  [OK]  %.2f MB\n", file.info(dest)$size / 1e6))
}
safe_dl(io_url,  io_file)
safe_dl(exp_url, exp_file)
safe_dl(gva_url, gva_file)
safe_dl(bop_url, bop_file)

# ============================================================
# SECTION 2 — PARSE IO TABLES (Table 5 domestic, Table 2 total)
# ============================================================
cat("\n════ SECTION 2 — PARSE IO TABLES ══════════════════════════\n")

# ABS symmetric IO sheets: industry rows (3-5 digit numeric code in col1),
# 2 label cols, ~115 industry value cols, then final-demand / primary-input
# blocks. Parser returns the intermediate matrix Z, the primary-input rows PI,
# the raw matrix (for final-demand column extraction) and index metadata.
parse_abs_io_sheet <- function(filepath, sheet, label = sheet) {
  cat(sprintf("  Parsing '%s'...\n", label))
  mat <- as.matrix(read_excel(filepath, sheet = sheet, col_names = FALSE,
                              col_types = "text", .name_repair = "minimal"))
  col1 <- trimws(as.character(mat[, 1])); col2 <- trimws(as.character(mat[, 2]))
  is_ind_row <- grepl("^[0-9]{3,5}$", col1); data_start <- min(which(is_ind_row))

  col_header_row <- NA_integer_; best <- 0L
  for (i in seq_len(data_start - 1)) {
    nn <- sum(grepl("^0?[0-9]{3,5}$", trimws(as.character(mat[i, -(1:2)]))), na.rm = TRUE)
    if (nn > best) { best <- nn; col_header_row <- i }
  }
  cc <- trimws(as.character(mat[col_header_row, ]))
  is_ind_col <- grepl("^0?[0-9]{3,4}$|^[0-9]{5}$", cc); is_ind_col[1:2] <- FALSE
  ind_col_idx <- which(is_ind_col)

  all_rows <- seq(data_start, nrow(mat)); ind_mask <- is_ind_row[all_rows]
  ind_row_idx <- all_rows[ind_mask]
  ind_codes <- col1[ind_row_idx]; ind_names <- col2[ind_row_idx]; n_ind <- length(ind_row_idx)

  last_ind <- max(which(ind_mask)); pi_row_idx <- integer(0); pi_names <- character(0)
  if (last_ind < length(all_rows)) {
    cand <- all_rows[(last_ind + 1):length(all_rows)]; c1 <- col1[cand]; c2 <- col2[cand]
    keep <- (!is.na(c2) & c2 != "" & c2 != "NA") | (!is.na(c1) & c1 != "" & c1 != "NA")
    pi_row_idx <- cand[keep]; pi_names <- c2[keep]
    pi_names[pi_names == "" | is.na(pi_names)] <- c1[keep][pi_names == "" | is.na(pi_names)]
  }
  ccn <- ifelse(nchar(cc) == 4 & startsWith(cc, "0"), substr(cc, 2, 4), cc)

  Z <- matrix(0, n_ind, length(ind_col_idx))
  for (j in seq_along(ind_col_idx)) Z[, j] <- to_num(mat[ind_row_idx, ind_col_idx[j]])
  rownames(Z) <- ind_codes; colnames(Z) <- ccn[ind_col_idx]
  np <- length(pi_row_idx); PI <- matrix(0, np, length(ind_col_idx))
  if (np > 0) { for (j in seq_along(ind_col_idx)) PI[, j] <- to_num(mat[pi_row_idx, ind_col_idx[j]]); rownames(PI) <- pi_names }

  list(Z = Z, PI = PI, pi_names = pi_names, ind_codes = ind_codes, ind_names = ind_names,
       col_codes_norm = ccn[ind_col_idx], ind_col_idx = ind_col_idx,
       ind_row_idx = ind_row_idx, mat = mat, n_ind = n_ind)
}

p5 <- parse_abs_io_sheet(io_file, "Table 5", "Table 5 (domestic flows + primary inputs)")
p2 <- parse_abs_io_sheet(io_file, "Table 2", "Table 2 (total use: final demand)")
industry_codes <- p5$ind_codes; industry_names <- p5$ind_names; n_ind <- p5$n_ind
cat(sprintf("  %d industries; Z_d is %d x %d\n", n_ind, nrow(p5$Z), ncol(p5$Z)))

# ── Final-demand column finders (shared by Table 2 and Table 5) ──
fd_labels <- function(p) {
  last <- max(p$ind_col_idx)
  ds <- min(which(grepl("^[0-9]{3,5}$", trimws(as.character(p$mat[, 1])))))
  hdr <- seq_len(ds - 1); out <- list()
  for (j in seq(last + 1, ncol(p$mat))) {
    l <- trimws(as.character(p$mat[hdr, j])); l <- l[!is.na(l) & l != "" & l != "NA"]
    if (length(l)) out[[as.character(j)]] <- paste(l, collapse = " | ")
  }
  out
}
find_cols <- function(lbls, kw, all = FALSE) {   # all=TRUE: every keyword must match
  kw <- tolower(kw); hits <- c()
  for (k in names(lbls)) {
    l <- norm_lbl(lbls[[k]])
    hit <- if (all) all(sapply(kw, function(x) grepl(x, l, fixed = TRUE)))
           else      any(sapply(kw, function(x) grepl(x, l, fixed = TRUE)))
    if (hit) hits <- c(hits, as.integer(k))
  }
  hits
}
get_col  <- function(j, mat, rows) { v <- to_num(mat[rows, j]); v[is.na(v)] <- 0; v }
sum_cols <- function(js, p) if (length(js)) rowSums(sapply(js, function(j) get_col(j, p$mat, p$ind_row_idx))) else rep(0, p$n_ind)
find_pi  <- function(names, kw) { kw <- tolower(kw); i <- which(sapply(tolower(names), function(x) any(sapply(kw, function(k) grepl(k, x, fixed = TRUE))))); if (length(i)) i[1] else NA }

# ── Primary inputs and gross output from Table 5 ──
xi_out <- find_pi(p5$pi_names, c("australian production", "total output", "gross output"))
xi_coe <- find_pi(p5$pi_names, c("compensation"))
xi_gos <- find_pi(p5$pi_names, c("gross operating surplus"))
xi_tax <- find_pi(p5$pi_names, c("other taxes less subsidies on production"))
xi_tpr <- find_pi(p5$pi_names, c("taxes less subsidies on products"))   # basic<->market wedge
x        <- p5$PI[xi_out, ]; names(x) <- industry_codes
CoE      <- p5$PI[xi_coe, ]; GOS <- p5$PI[xi_gos, ]; taxes_prod <- p5$PI[xi_tax, ]
taxes_on_products <- p5$PI[xi_tpr, ]
total_va <- CoE + GOS + taxes_prod              # GVA at basic prices, by industry
names(total_va) <- industry_codes
cat(sprintf("  Gross output sum=%.0f ; GVA(basic) sum=%.0f ; product taxes sum=%.0f $m\n",
            sum(x), sum(total_va), sum(taxes_on_products)))

# ============================================================
# SECTION 3 — A_d, LEONTIEF INVERSE, VALUE-ADDED RATIOS
# ============================================================
cat("\n════ SECTION 3 — LEONTIEF INVERSE & VA RATIOS ══════════════\n")
Z_d <- p5$Z; Z_d[is.na(Z_d)] <- 0
x_safe <- x; x_safe[x_safe <= 0] <- NA
A_d <- sweep(Z_d, 2, x_safe, "/"); A_d[is.na(A_d)] <- 0
L_d <- solve(diag(n_ind) - A_d)
rownames(L_d) <- colnames(L_d) <- industry_codes
v <- ifelse(x > 0, total_va / x, 0); names(v) <- industry_codes

col_sums_A <- colSums(A_d)
cat(sprintf("  A_d col sums: min=%.4f max=%.4f  (all<1: %s)\n",
            min(col_sums_A), max(col_sums_A), all(col_sums_A < 1)))
cat(sprintf("  L_d diagonal: min=%.4f max=%.4f  (all>=1: %s)\n",
            min(diag(L_d)), max(diag(L_d)), all(diag(L_d) >= 1)))
x_hat_chk <- as.numeric(L_d %*% (x - rowSums(Z_d)))
cat(sprintf("  Reconstruction L_d(x - Z_d.1) vs x: max dev=%.4g%%\n",
            max(abs((x_hat_chk - x) / x) * 100, na.rm = TRUE)))

# ============================================================
# SECTION 4 — DOMESTIC FINAL DEMAND (Table 5) & COMPOSITION
# ============================================================
# Table 5 carries DOMESTIC final demand by category (cols after the industry
# block). Sourcing it directly — instead of approximating Table 2 (total, incl.
# imports) by a single domestic-content ratio — reproduces published GVA exactly.
cat("\n════ SECTION 4 — DOMESTIC FINAL DEMAND & COMPOSITION ═══════\n")
l5 <- fd_labels(p5); l2 <- fd_labels(p2)
J5 <- list(C  = find_cols(l5, "household"),
           G  = find_cols(l5, c("general government", "final consumption"), all = TRUE),
           I  = find_cols(l5, "gross fixed cap"),
           dI = find_cols(l5, "inventor"),
           X  = find_cols(l5, "export"))
J2 <- list(C  = find_cols(l2, c("households", "final consumption"), all = TRUE),
           G  = find_cols(l2, c("general government", "final consumption"), all = TRUE),
           I  = find_cols(l2, "gross fixed cap"),
           dI = find_cols(l2, "inventor"),
           X  = find_cols(l2, "export"))
dom_fd <- lapply(J5, function(js) sum_cols(js, p5))          # domestic FD by product (Table 5)

m2 <- match(industry_codes, p2$ind_codes)                    # align Table 2 rows to Table 5 order
tot_fd <- lapply(J2, function(js) {
  v <- sum_cols(js, p2); o <- rep(0, n_ind); ok <- !is.na(m2); o[ok] <- v[m2[ok]]; o
})
cat_tot <- sapply(tot_fd, sum)                               # total (incl-import) category aggregates
cat_dom <- sapply(dom_fd, sum)
dom_share_cat <- cat_dom / cat_tot                           # category domestic fraction
phi <- lapply(dom_fd, function(d) d / sum(d))                # domestic composition within category (sums to 1)
for (k in names(phi)) names(phi[[k]]) <- industry_codes

cat("  Component       total(T2)$m   domestic(T5)$m   dom.share\n")
for (k in c("C", "G", "I", "dI", "X"))
  cat(sprintf("    %-3s %15.0f %16.0f %10.3f\n", k, cat_tot[k], cat_dom[k], dom_share_cat[k]))

# ============================================================
# SECTION 4b — DISAGGREGATED DEMAND STREAMS (optional finer splits)
# ============================================================
# Finer E-side splits route to different industries, so when a forecast moves
# the sub-components differently the mapping is more accurate. Two splits are
# provided, matching common BoP / macro-model categories:
#   exports     -> rural_goods, nonrural_commodities, manufactured, services, all_other
#   consumption -> rent (dwelling services), non_rent
# Each sub-stream gets its own base-year composition and domestic share, built by
# partitioning the export / consumption columns. The sub-streams sum back to the
# aggregate exactly, so the base year is still reproduced. Supplying the splits to
# the forecast is optional — omit them and the aggregate X / C path is used.
cat("\n════ SECTION 4b — DISAGGREGATED STREAMS ════════════════════\n")
grp <- as.integer(substr(industry_codes, 1, nchar(industry_codes) - 2))

# IO industry -> ANZSIC division concordance (used for aggregation & backtest)
division <- rep(NA_character_, n_ind)
rng <- function(a, b) which(grp >= a & grp <= b)
division[rng(1, 5)]   <- "A"; division[rng(6, 10)]  <- "B"; division[rng(11, 25)] <- "C"
division[rng(26, 29)] <- "D"; division[rng(30, 32)] <- "E"; division[grp == 33]   <- "F"
division[grp == 39]   <- "G"; division[rng(44, 45)] <- "H"; division[rng(46, 52)] <- "I"
division[rng(54, 60)] <- "J"; division[rng(62, 64)] <- "K"; division[grp == 66]   <- "L"
division[grp == 67]   <- "L"; division[rng(69, 70)] <- "M"; division[rng(72, 73)] <- "N"
division[rng(75, 77)] <- "O"; division[rng(80, 82)] <- "P"; division[rng(84, 86)] <- "Q"
division[rng(89, 92)] <- "R"; division[rng(94, 95)] <- "S"
division[industry_codes %in% c("6700", "6701")] <- "OD"   # imputed + actual dwelling rent
stopifnot(!any(is.na(division)))
div_names <- c(A="Agriculture", B="Mining", C="Manufacturing", D="Electricity/gas/water",
  E="Construction", F="Wholesale", G="Retail", H="Accommodation/food", I="Transport",
  J="Info media/telecom", K="Finance/insurance", L="Rental/real estate", M="Professional",
  N="Administrative", O="Public admin", P="Education", Q="Health", R="Arts/rec",
  S="Other services", OD="Ownership of dwellings")
agg_div <- function(x) sapply(names(div_names), function(d) sum(x[division == d]))

# Export product -> BoP bucket concordance (agreed boundary calls):
#   rural_goods          = agriculture + food/beverage/tobacco mfg
#   nonrural_commodities = mining + petroleum & coal products + basic metals (ex gold)
#   manufactured         = rest of manufacturing
#   services             = wholesale .. other services
#   all_other            = residual (utilities/construction) + non-monetary gold
xbucket <- rep("all_other", n_ind)
xbucket[grp %in% c(1:5, 11:12)]              <- "rural_goods"
xbucket[grp %in% c(6:10, 17, 21)]            <- "nonrural_commodities"
xbucket[grp %in% c(13:16, 18:20, 22:25)]     <- "manufactured"
xbucket[grp >= 33]                           <- "services"
xlev <- c("rural_goods", "nonrural_commodities", "manufactured", "services", "all_other")

# Gold is inside product 2102 (basic non-ferrous metals). Carve it out by value
# and move it from nonrural_commodities to all_other, using the base-year ABS
# Balance of Payments non-monetary gold export (5302.0 Table 6, current prices,
# original; summed over the four quarters of the base financial year).
read_bop_gold <- function(file, fy) {
  m <- as.matrix(read_excel(file, sheet = "Data1", col_names = FALSE,
                            col_types = "text", .name_repair = "minimal"))
  desc <- norm_lbl(trimws(as.character(m[1, ]))); stype <- norm_lbl(trimws(as.character(m[3, ])))
  gc <- which(grepl("current prices ; non-monetary gold", desc, fixed = TRUE) &
              grepl("original", stype, fixed = TRUE))[1]
  if (is.na(gc)) return(NA_real_)
  c1 <- suppressWarnings(as.numeric(m[, 1])); dr <- which(!is.na(c1) & c1 > 20000)
  mo <- as.integer(format(as.Date(c1[dr], origin = "1899-12-30"), "%m"))
  yr <- as.integer(format(as.Date(c1[dr], origin = "1899-12-30"), "%Y"))
  fy_of <- ifelse(mo >= 7, yr + 1, yr)            # Jul–Jun financial year
  sum(to_num(m[dr[fy_of == fy], gc]))
}
i2102 <- which(industry_codes == "2102")
gold_export_base <- read_bop_gold(bop_file, base_fy)
cat(sprintf("  Non-monetary gold export (BoP %s, current prices) = %.0f $m\n", base_lbl, gold_export_base))
gold_share_2102  <- if (length(i2102) && dom_fd$X[i2102] > 0)
  min(gold_export_base / dom_fd$X[i2102], 1) else 0

split_exports <- function(vec) {              # 115-vector -> 115 x 5 by bucket
  M <- sapply(xlev, function(b) ifelse(xbucket == b, vec, 0))
  g <- gold_share_2102 * vec[i2102]           # gold portion of product 2102
  M[i2102, "nonrural_commodities"] <- M[i2102, "nonrural_commodities"] - g
  M[i2102, "all_other"]            <- M[i2102, "all_other"] + g
  M
}
Xdom <- split_exports(dom_fd$X); Xtot <- split_exports(tot_fd$X)
phi_X <- apply(Xdom, 2, function(d) if (sum(d) > 0) d / sum(d) else d)
sX    <- ifelse(colSums(Xtot) > 0, colSums(Xdom) / colSums(Xtot), 1)
xbase <- colSums(Xtot)

# Consumption -> rent (dwelling services: imputed + actual) vs non_rent
rent  <- industry_codes %in% c("6700", "6701")
Cdom  <- cbind(rent = ifelse(rent, dom_fd$C, 0), non_rent = ifelse(!rent, dom_fd$C, 0))
Ctot  <- cbind(rent = ifelse(rent, tot_fd$C, 0), non_rent = ifelse(!rent, tot_fd$C, 0))
phi_C <- apply(Cdom, 2, function(d) d / sum(d))
sC    <- colSums(Cdom) / colSums(Ctot)
cbase <- colSums(Ctot)

cat(sprintf("  Export buckets ($m, dom.share):  %s\n",
  paste(sprintf("%s=%.0f(%.2f)", xlev, xbase, sX), collapse = "  ")))
cat(sprintf("  Consumption split ($m, dom.share): rent=%.0f(%.3f)  non_rent=%.0f(%.3f)\n",
  cbase["rent"], sC["rent"], cbase["non_rent"], sC["non_rent"]))
cat(sprintf("  [param] gold_export_base=%.0f -> %.0f%% of product 2102 routed to all_other\n",
  gold_export_base, gold_share_2102 * 100))

# ============================================================
# SECTION 5 — FORECAST FUNCTION (dual real / nominal)
# ============================================================
cat("\n════ SECTION 5 — FORECAST FUNCTION ═════════════════════════\n")
# Assemble the domestic final-demand vector from an expenditure spec E (named
# list). E may give the aggregate categories C, G, I, dI, X, and/or finer splits:
#   exports     -> any of rural_goods, nonrural_commodities, manufactured, services, all_other
#   consumption -> rent, non_rent
# Splits override their aggregate when present; otherwise the aggregate is used.
# intensity: import-penetration index (1 = base year). Each category's import share
#   (1 - domestic share) is scaled by `intensity`, so a forecast with rising imports
#   (intensity > 1) leaks more demand abroad and yields less domestic GVA.
assemble_fd <- function(E, intensity = 1) {
  ds <- function(s) 1 - pmin(1, intensity * (1 - s))     # import-adjusted domestic share
  fd <- rep(0, n_ind)
  for (k in c("G", "I", "dI")) if (!is.null(E[[k]])) fd <- fd + E[[k]] * ds(dom_share_cat[k]) * phi[[k]]
  if (any(c("rent", "non_rent") %in% names(E))) {
    for (b in c("rent", "non_rent")) if (!is.null(E[[b]])) fd <- fd + E[[b]] * ds(sC[b]) * phi_C[, b]
  } else if (!is.null(E[["C"]])) fd <- fd + E[["C"]] * ds(dom_share_cat["C"]) * phi[["C"]]
  if (any(xlev %in% names(E))) {
    for (b in xlev) if (!is.null(E[[b]])) fd <- fd + E[[b]] * ds(sX[b]) * phi_X[, b]
  } else if (!is.null(E[["X"]])) fd <- fd + E[["X"]] * ds(dom_share_cat["X"]) * phi[["X"]]
  fd
}
# E: named list of TOTAL (incl-import) expenditure levels (aggregate and/or splits).
#    For real GVA supply real levels in 2023-24 prices; for nominal, nominal levels.
# bias: optional per-industry multiplicative correction (default 1 = none).
# intensity: import-penetration index relative to the base year (default 1).
forecast_gva <- function(E, bias = rep(1, n_ind), intensity = 1) {
  x_hat <- as.numeric(L_d %*% assemble_fd(E, intensity))
  list(x = x_hat, gva = bias * v * x_hat)
}

# User-facing entry point: map an expenditure forecast to dual (real + nominal)
# industry GVA, plus a division-level summary with growth vs the 2023-24 base.
#   real_E    : named vector C,G,I,dI,X of REAL totals in 2023-24 prices ($m)
#   nominal_E : optional named vector of NOMINAL totals ($m) for the same period
#   horizon_years / apply_bias : if TRUE, subtract the backtested per-division
#                                growth bias (bias_annual * horizon) from real growth
forecast_industry_gva <- function(real_E, nominal_E = NULL,
                                   horizon_years = 1, apply_bias = FALSE) {
  rg <- forecast_gva(real_E)$gva
  ind <- data.frame(industry_code = industry_codes, industry_name = industry_names,
                    division = division, gva_real = rg, stringsAsFactors = FALSE)
  if (!is.null(nominal_E)) {
    ng <- forecast_gva(nominal_E)$gva
    ind$gva_nominal <- ng
    ind$deflator <- ifelse(rg != 0, ng / rg, NA)
  }
  base_div <- agg_div(as.numeric(total_va))
  g <- agg_div(rg) / base_div - 1
  if (apply_bias) g <- g - bias_annual / 100 * horizon_years
  div <- data.frame(division = names(div_names), division_name = div_names,
                    gva_real = agg_div(rg), base_gva = base_div,
                    real_growth_pct = g * 100, row.names = NULL)
  if (!is.null(nominal_E)) div$gva_nominal <- agg_div(ng)
  list(industry = ind, division = div)
}
cat("  forecast_gva() and forecast_industry_gva() defined.\n")

# ============================================================
# SECTION 5b — LINEAR MAPPING COEFFICIENTS (for EViews etc.)
# ============================================================
# The model is exactly linear in the expenditure drivers, so
#   GVA_j = sum_k beta[j,k] * E_k ,   beta[j,k] = v_j * s_k * (L_d %*% phi_k)_j
# where k ranges over the (optionally split) demand drivers. These constant
# coefficients are the portable form: GVA_agr = a*C + b*I + ... The same beta
# apply to real and nominal E (the model uses identical coefficients for both).
cat("\n════ SECTION 5b — LINEAR MAPPING COEFFICIENTS ══════════════\n")
# Drivers include both aggregate (C, X) and split alternatives. Use EITHER C OR
# {rent, non_rent}, and EITHER X OR {rural_goods..all_other} — not both (double-count).
drivers <- list(
  C                    = list(s = dom_share_cat["C"],         phi = phi$C),
  rent                 = list(s = sC["rent"],                 phi = phi_C[, "rent"]),
  non_rent             = list(s = sC["non_rent"],             phi = phi_C[, "non_rent"]),
  G                    = list(s = dom_share_cat["G"],         phi = phi$G),
  I                    = list(s = dom_share_cat["I"],         phi = phi$I),
  dI                   = list(s = dom_share_cat["dI"],        phi = phi$dI),
  X                    = list(s = dom_share_cat["X"],         phi = phi$X),
  rural_goods          = list(s = sX["rural_goods"],          phi = phi_X[, "rural_goods"]),
  nonrural_commodities = list(s = sX["nonrural_commodities"], phi = phi_X[, "nonrural_commodities"]),
  manufactured         = list(s = sX["manufactured"],         phi = phi_X[, "manufactured"]),
  services             = list(s = sX["services"],             phi = phi_X[, "services"]),
  all_other            = list(s = sX["all_other"],            phi = phi_X[, "all_other"]))
Beta_ind <- sapply(drivers, function(d) as.numeric(v * d$s * (L_d %*% d$phi)))  # 115 x 10
rownames(Beta_ind) <- industry_codes
Beta_div <- t(sapply(names(div_names), function(D) colSums(Beta_ind[division == D, , drop = FALSE])))

# Linearity check: beta %*% E reproduces forecast_gva for an arbitrary driver vector
Etest <- list(rent = 200000, non_rent = 900000, G = 600000, I = 600000, dI = 5000,
              rural_goods = 60000, nonrural_commodities = 360000, manufactured = 35000,
              services = 150000, all_other = 36000)
gva_fn  <- forecast_gva(Etest)$gva
Evec <- setNames(rep(0, ncol(Beta_ind)), colnames(Beta_ind))   # C, X left at 0 (split path)
Evec[names(Etest)] <- unlist(Etest)
gva_lin <- as.numeric(Beta_ind %*% Evec)
cat(sprintf("  Linearity check: max |beta·E − forecast_gva| = %.4g $m (should be ~0)\n",
            max(abs(gva_lin - gva_fn))))
cat(sprintf("  Coefficient matrices: industries %d x %d, divisions %d x %d\n",
            nrow(Beta_ind), ncol(Beta_ind), nrow(Beta_div), ncol(Beta_div)))

# ============================================================
# SECTION 6 — IN-SAMPLE VALIDATION (base-year reconstruction)
# ============================================================
cat("\n════ SECTION 6 — IN-SAMPLE VALIDATION ══════════════════════\n")
base_E <- as.list(cat_tot)                       # base-year totals reproduce the IO table
fc0 <- forecast_gva(base_E)
err0 <- (fc0$gva - total_va) / ifelse(total_va != 0, total_va, NA) * 100
cat(sprintf("  Base-year totals -> published GVA:\n"))
cat(sprintf("    aggregate err = %+.4f%%   median|err| = %.4f%%   max|err| = %.4f%%   within 1%% = %d/%d\n",
            (sum(fc0$gva) - sum(total_va)) / sum(total_va) * 100,
            median(abs(err0), na.rm = TRUE), max(abs(err0), na.rm = TRUE),
            sum(abs(err0) < 1, na.rm = TRUE), n_ind))

val_df <- data.frame(industry_code = industry_codes, industry_name = industry_names,
                     implied_gva = fc0$gva, published_gva = as.numeric(total_va),
                     pct_error = err0, stringsAsFactors = FALSE)

# ============================================================
# SECTION 7 — ANNUAL NATIONAL-ACCOUNTS READERS (5204.0)
# ============================================================
cat("\n════ SECTION 7 — READ 5204.0 ANNUAL SERIES ════════════════\n")
# Generic reader: returns description row, data matrix, and FY-end year per row.
read_asna <- function(file) {
  m <- as.matrix(read_excel(file, sheet = "Data1", col_names = FALSE,
                            col_types = "text", .name_repair = "minimal"))
  desc <- norm_lbl(trimws(as.character(m[1, ])))
  c1 <- suppressWarnings(as.numeric(trimws(as.character(m[, 1]))))
  drows <- which(!is.na(c1) & c1 > 20000)        # rows with an Excel date serial
  fy_end <- as.integer(format(as.Date(c1[drows], origin = "1899-12-30"), "%Y"))
  list(m = m, desc = desc, drows = drows, fy_end = fy_end)
}
# find the CVM-level and CP-level column for a component (exclude % change / contribution / sub-splits)
find_level_col <- function(desc, kw, price, exclude = c("percentage", "contribution", "per capita", "implicit")) {
  kw <- tolower(kw)
  cand <- which(sapply(seq_along(desc), function(i) {
    d <- desc[i]
    all(sapply(kw, function(k) grepl(k, d, fixed = TRUE))) &&
      grepl(price, d, fixed = TRUE) &&
      !any(sapply(exclude, function(e) grepl(e, d, fixed = TRUE)))
  }))
  if (length(cand)) cand[1] else NA_integer_
}
val_at <- function(rd, col, fy) {               # value of series `col` in FY ending `fy`
  if (is.na(col)) return(NA_real_)
  r <- rd$drows[match(fy, rd$fy_end)]; if (is.na(r)) return(NA_real_)
  to_num(rd$m[r, col])
}

exp_rd <- read_asna(exp_file)
comp_kw <- list(C  = c("households", "final consumption expenditure"),
                G  = c("general government", "final consumption expenditure"),
                I  = c("all sectors", "gross fixed capital formation"),
                dI = c("changes in inventories"),
                X  = c("exports of goods"),
                M  = c("imports of goods"))
exp_col <- list(
  cvm = sapply(comp_kw, function(k) find_level_col(exp_rd$desc, k, "chain volume",
              exclude = c("percentage", "contribution", "per capita", "implicit", "farm", "public", "private", "national", "state", "defence"))),
  cp  = sapply(comp_kw, function(k) find_level_col(exp_rd$desc, k, "current price",
              exclude = c("percentage", "contribution", "per capita", "implicit", "farm", "public", "private", "national", "state", "defence"))))
cat("  Expenditure component columns (CVM / CP):\n")
for (k in names(comp_kw))
  cat(sprintf("    %-3s  cvm col %3s  cp col %3s\n", k, exp_col$cvm[k], exp_col$cp[k]))

# GVA-by-industry division reader: division total = "(<letter>) ; chain volume measures"
gva_rd <- read_asna(gva_file)
div_letters <- c("A","B","C","D","E","F","G","H","I","J","K","L","M","N","O","P","Q","R","S")
div_col_cvm <- sapply(div_letters, function(L)
  { i <- which(grepl(sprintf("(%s) ; chain volume measures", tolower(L)), gva_rd$desc, fixed = TRUE)); if (length(i)) i[1] else NA })
od_col_cvm  <- which(grepl("ownership of dwellings ; chain volume measures", gva_rd$desc, fixed = TRUE))[1]
div_col_cvm <- c(div_col_cvm, OD = od_col_cvm)
cat(sprintf("  Division CVM columns found: %d / 20\n", sum(!is.na(div_col_cvm))))

# Available FY years common to both files (IO base = base_lbl, set in Section 1)
years_all <- sort(intersect(exp_rd$fy_end, gva_rd$fy_end))
cat(sprintf("  Annual data spans FY-end %d..%d ; IO base = %s\n",
            min(years_all), max(years_all), base_lbl))

# Import-penetration index: M / final demand (real, CVM), relative to the base year.
# Lets the domestic shares move with the data instead of being frozen at the base.
penet <- function(fy, cols) {
  fd <- sum(sapply(c("C", "G", "I", "dI", "X"), function(k) val_at(exp_rd, cols[k], fy)))
  val_at(exp_rd, cols["M"], fy) / fd
}
penet0      <- penet(base_fy, exp_col$cvm)                       # real (CVM) base penetration
penet0_cp   <- penet(base_fy, exp_col$cp)                        # nominal base (for market-price EViews)
imp_index   <- function(fy) penet(fy, exp_col$cvm) / penet0      # intensity for forecast_gva()
penet_tbl   <- data.frame(fy_end = years_all,
                          penetration = sapply(years_all, function(f) penet(f, exp_col$cvm)),
                          import_index = sapply(years_all, function(f) imp_index(f)))
cat(sprintf("  Import penetration (real M/FD): base %s = %.4f ; latest = %.4f (index %.4f)\n",
            base_lbl, penet0, tail(penet_tbl$penetration, 1), tail(penet_tbl$import_index, 1)))

# ============================================================
# SECTION 8 — BACKTEST: modelled vs actual real GVA growth
# ============================================================
cat("\n════ SECTION 9 — BACKTEST (real GVA growth by division) ════\n")
base_div_model <- agg_div(as.numeric(total_va))     # base-year modelled GVA by division
exp_ratio <- function(price_cols, fy) sapply(c("C","G","I","dI","X"),
  function(k) val_at(exp_rd, price_cols[k], fy) / val_at(exp_rd, price_cols[k], base_fy))
div_actual <- function(fy) sapply(names(div_names),
  function(d) val_at(gva_rd, div_col_cvm[d], fy))
base_div_actual <- div_actual(base_fy)

# test years: all available except base; flag COVID years (2020,2021) for exclusion from bias
test_years <- setdiff(years_all, base_fy)
covid_fy   <- c(2020, 2021)
bt_rows <- list(); tot_model <- c(); tot_actual <- c()
for (fy in test_years) {
  rr <- exp_ratio(exp_col$cvm, fy)
  if (any(is.na(rr))) next
  realE <- as.list(cat_tot); for (k in names(rr)) realE[[k]] <- cat_tot[k] * rr[k]
  model_div <- agg_div(forecast_gva(realE)$gva); actual_div <- div_actual(fy)
  phi_t     <- imp_index(fy)                                   # import-penetration index for fy
  model_div_adj <- agg_div(forecast_gva(realE, intensity = phi_t)$gva)
  g_model  <- model_div / base_div_model - 1
  g_model_adj <- model_div_adj / base_div_model - 1
  g_actual <- actual_div / base_div_actual - 1
  tot_model[as.character(fy)]  <- sum(model_div)  / sum(base_div_model)  - 1
  tot_actual[as.character(fy)] <- sum(actual_div) / sum(base_div_actual) - 1
  bt_rows[[as.character(fy)]] <- data.frame(
    fy_end = fy, division = names(div_names), horizon = fy - base_fy,
    import_index = phi_t,
    g_model = g_model * 100, g_model_adj = g_model_adj * 100, g_actual = g_actual * 100,
    gap_pp = (g_model - g_actual) * 100, gap_pp_adj = (g_model_adj - g_actual) * 100,
    row.names = NULL)
}
backtest <- do.call(rbind, bt_rows)
# Print only a recent window; distant years carry large coefficient drift (full table -> CSV).
cat("  (recent window; 2023-24-calibrated coefficients — full series in backtest_results.csv)\n")
for (fy in sort(test_years)) {
  if (abs(fy - base_fy) > 6) next
  sub <- backtest[backtest$fy_end == fy, ]; if (!nrow(sub)) next
  tag <- if (fy %in% covid_fy) " [COVID]" else ""
  cat(sprintf("  FY %d-%02d (h=%+d)%s : median|gap|=%.2fpp (imp-adj %.2fpp)  within2pp=%2d/20  total model=%+.2f%% actual=%+.2f%%\n",
      fy - 1, fy %% 100, fy - base_fy, tag, median(abs(sub$gap_pp)), median(abs(sub$gap_pp_adj)),
      sum(abs(sub$gap_pp) < 2), tot_model[as.character(fy)] * 100, tot_actual[as.character(fy)] * 100))
}

# ── Per-division bias: slope of cumulative gap vs horizon (regression through origin) ──
# over non-COVID years within ±3y of base. +ve => model over-predicts growth by pp/yr.
bias_src <- backtest[!(backtest$fy_end %in% covid_fy) & abs(backtest$horizon) <= 3 & backtest$horizon != 0, ]
bias_annual <- sapply(names(div_names), function(d) {
  s <- bias_src[bias_src$division == d, ]
  if (!nrow(s)) return(0)
  sum(s$gap_pp * s$horizon) / sum(s$horizon^2)         # slope through origin
})
bias_tbl <- data.frame(division = names(div_names), division_name = div_names,
                       bias_annual_pp = round(bias_annual, 3),
                       n_years = sapply(names(div_names), function(d) sum(bias_src$division == d)),
                       row.names = NULL)
cat("\n  Per-division annualised growth bias (model − actual, pp/yr; +ve = over-predicts):\n")
for (i in order(-abs(bias_tbl$bias_annual_pp))[1:8])
  cat(sprintf("    %-3s %-22s %+6.2f pp/yr (n=%d)\n", bias_tbl$division[i],
              bias_tbl$division_name[i], bias_tbl$bias_annual_pp[i], bias_tbl$n_years[i]))
cat(sprintf("  [NOTE] Bias factors from %d non-COVID year(s) within ±3y of base; treat as indicative.\n",
            length(unique(bias_src$fy_end))))

# ── Worked example: dual real/nominal GVA from the latest actual expenditure ──
cat("\n  Worked example — forecast_industry_gva() on latest-year actual expenditure:\n")
latest_fy <- max(test_years)
rE <- as.list(cat_tot); nE <- as.list(cat_tot)
rr <- exp_ratio(exp_col$cvm, latest_fy); nn <- exp_ratio(exp_col$cp, latest_fy)
for (k in names(rr)) { rE[[k]] <- cat_tot[k] * rr[k]; nE[[k]] <- cat_tot[k] * nn[k] }
ex <- forecast_industry_gva(rE, nE, horizon_years = latest_fy - base_fy, apply_bias = TRUE)
gva_real_tot <- sum(ex$industry$gva_real); gva_nom_tot <- sum(ex$industry$gva_nominal)
cat(sprintf("    FY %d-%02d:  real GVA = %.0f $m (2023-24 prices) | nominal GVA = %.0f $m | implied deflator = %.3f\n",
            latest_fy - 1, latest_fy %% 100, gva_real_tot, gva_nom_tot, gva_nom_tot / gva_real_tot))
cat("    Division real growth vs 2023-24 (bias-corrected): top movers\n")
dv <- ex$division[order(-ex$division$real_growth_pct), ]
for (i in c(1:3, (nrow(dv) - 2):nrow(dv)))
  cat(sprintf("      %-22s %+6.2f%%\n", dv$division_name[i], dv$real_growth_pct[i]))

# ── Disaggregated-export demonstration ──
cat("\n  Disaggregated exports — consistency and impact:\n")
base_full <- c(list(C = cat_tot["C"], G = cat_tot["G"], I = cat_tot["I"],
                    dI = cat_tot["dI"]), as.list(xbase))          # buckets sum back to X
mining0 <- agg_div(forecast_gva(base_full)$gva)["B"]
cat(sprintf("    consistency: split-base vs aggregate-base total GVA diff = %.4g $m\n",
            sum(forecast_gva(base_full)$gva) - sum(forecast_gva(as.list(cat_tot))$gva)))
d  <- 0.10 * xbase["nonrural_commodities"]                       # +10%% commodity exports
sp <- base_full; sp$nonrural_commodities <- sp$nonrural_commodities + d
ag <- list(C = cat_tot["C"], G = cat_tot["G"], I = cat_tot["I"],
           dI = cat_tot["dI"], X = sum(xbase) + d)               # same $ via aggregate X
dM_split <- agg_div(forecast_gva(sp)$gva)["B"] - mining0
dM_agg   <- agg_div(forecast_gva(ag)$gva)["B"] - mining0
cat(sprintf("    +$%.0fm commodity exports -> Mining GVA: %+.0f$m (split) vs %+.0f$m (aggregate-X)\n",
            d, dM_split, dM_agg))

# ============================================================
# SECTION 9 — MARKET-PRICE COEFFICIENTS & EVIEWS EXPORT
# ============================================================
# Industry GVA is at BASIC prices; the E-side drivers are at MARKET (purchasers')
# prices — higher by taxes-less-subsidies-on-products. Convert with
#   rho_k = basic / market   (from 5204.0 current-price aggregates)
# so the coefficients accept market-price series directly: beta_mkt = beta * rho_k.
# Imputed/actual rent carry no product tax (rho = 1); export buckets share X's basis.
cat("\n════ SECTION 9 — MARKET-PRICE COEFFICIENTS ═════════════════\n")
mkt <- sapply(c("C", "G", "I", "dI", "X"),
              function(k) as.numeric(val_at(exp_rd, exp_col$cp[k], base_fy)))
mkt <- setNames(as.numeric(mkt), names(mkt))    # drop carried names to avoid compound names
rentb <- as.numeric(cbase["non_rent"])
rho <- c(C        = as.numeric(cat_tot["C"]) / mkt[["C"]],
         rent     = 1,
         non_rent = rentb / (mkt[["C"]] - as.numeric(cbase["rent"])),
         G        = as.numeric(cat_tot["G"]) / mkt[["G"]],
         I        = as.numeric(cat_tot["I"]) / mkt[["I"]],
         dI       = 1,
         X        = as.numeric(cat_tot["X"]) / mkt[["X"]])
rho <- c(rho, setNames(rep(as.numeric(rho["X"]), length(xlev)), xlev))
rho <- rho[colnames(Beta_ind)]
Beta_ind_mkt <- sweep(Beta_ind, 2, rho, "*")
Beta_div_mkt <- sweep(Beta_div, 2, rho, "*")
gdp_mkt <- as.numeric(val_at(exp_rd, exp_col$cp["C"], base_fy)) +
           as.numeric(val_at(exp_rd, exp_col$cp["G"], base_fy)) +
           as.numeric(val_at(exp_rd, exp_col$cp["I"], base_fy)) +
           as.numeric(val_at(exp_rd, exp_col$cp["dI"], base_fy)) +
           as.numeric(val_at(exp_rd, exp_col$cp["X"], base_fy)) -
           as.numeric(val_at(exp_rd, exp_col$cp["M"], base_fy))
prod_tax_wedge <- gdp_mkt - sum(total_va)
cat(sprintf("  rho (basic/market): C=%.3f rent=%.3f non_rent=%.3f G=%.3f I=%.3f X=%.3f\n",
            rho["C"], rho["rent"], rho["non_rent"], rho["G"], rho["I"], rho["X"]))
cat(sprintf("  GDP(market)=%.0f = sum GVA(basic) %.0f + taxes on products %.0f (%.1f%%)\n",
            gdp_mkt, sum(total_va), prod_tax_wedge, prod_tax_wedge / gdp_mkt * 100))

# Ready-to-paste EViews program (market-price drivers -> basic-price GVA by division)
prg_map <- c(rent = "RENT", non_rent = "NONRENT", G = "GOV", I = "INV", dI = "DINV",
             rural_goods = "X_RURAL", nonrural_commodities = "X_COMM",
             manufactured = "X_MANUF", services = "X_SERV", all_other = "X_OTHER")
prg <- c("' EViews: market-price expenditure drivers -> industry GVA (basic prices)",
         "' Generated by build_io_model.R (ABS 2023-24 IO base). Coefficients accept",
         "' MARKET-price series; rename the RHS series to match your model.",
         "' GDP(market) = sum(GVA basic) + taxes on products (~6.3% of GDP).", "")
for (D in names(div_names)) {
  co <- Beta_div_mkt[D, names(prg_map)]; keep <- abs(co) > 1e-5
  signed <- sprintf("%s %.5f*%s", ifelse(co[keep] >= 0, "+", "-"), abs(co[keep]), prg_map[keep])
  rhs <- sub("^\\+ ", "", paste(signed, collapse = " "))   # drop leading "+ "
  nm <- substr(gsub("[^A-Za-z0-9]", "_", toupper(div_names[D])), 1, 20)
  prg <- c(prg, sprintf("genr GVA_%s = %s", nm, rhs))
}
prg <- c(prg, "", paste0("genr GVA_TOTAL_BASIC = ",
         paste(sprintf("GVA_%s", substr(gsub("[^A-Za-z0-9]", "_", toupper(div_names)), 1, 20)),
               collapse = " + ")))
writeLines(prg, "outputs/gva_mapping_eviews.prg")
cat("  [OK] gva_mapping_eviews.prg\n")

# ============================================================
# SECTION 9c — EMPLOYMENT & HOURS BY INDUSTRY
# ============================================================
# Industry GVA gives the cross-industry distribution; your aggregate hours and
# employment forecasts are the control totals; base-year labour productivity links
# them. Two-step reconciled allocation:
#   hours_i  = HOURS_agg * (GVA_i / p_i) / sum_j(GVA_j / p_j)        [p = GVA/hour]
#   persons_i= EMP_agg   * (hours_i / h_i) / sum_j(hours_j / h_j)    [h = hours/worker]
# Base-year labour by ANZSIC division: ABS Labour Account 6150.0.55.003, FY2023-24
# (persons '000, hours '000/yr). Override `lab` with your own base if preferred.
# Ownership of dwellings uses no labour and is excluded.
cat("\n════ SECTION 9c — EMPLOYMENT & HOURS ═══════════════════════\n")
lab <- read.csv(text = "division,persons_000,hours_000
A,432.5,807303
B,220.0,461872
C,916.6,1586997
D,137.1,251821
E,1242.4,2244721
F,596.8,1039204
G,1480.7,1903502
H,1204.1,1342025
I,697.7,1211321
J,207.5,349789
K,505.8,864246
L,290.4,494736
M,1270.9,2146773
N,952.8,1179429
O,827.7,1354563
P,1215.2,1740322
Q,2319.7,3224892
R,285.4,353635
S,544.4,862571", stringsAsFactors = FALSE)
base_gva_div <- agg_div(as.numeric(total_va))                 # basic-price GVA by division
lab$gva              <- base_gva_div[lab$division]
lab$gva_per_hour     <- lab$gva * 1000 / lab$hours_000        # $ per hour
lab$hours_per_worker <- lab$hours_000 / lab$persons_000       # hours/worker/yr
lab$hours_intensity  <- lab$hours_000 / lab$gva               # '000 hours per $m GVA
lab$emp_intensity    <- lab$persons_000 / lab$gva             # '000 persons per $m GVA
write.csv(lab, "outputs/employment_mapping.csv", row.names = FALSE)
cat("  [OK] employment_mapping.csv\n")
cat(sprintf("  Base-year: employment=%.0f'000  hours=%.0f'000  GVA/hour $%.0f–$%.0f\n",
            sum(lab$persons_000), sum(lab$hours_000),
            min(lab$gva_per_hour), max(lab$gva_per_hour)))

# EViews program: industry hours & persons (run after the GVA program)
gva_nm <- setNames(paste0("GVA_", substr(gsub("[^A-Za-z0-9]", "_",
            toupper(div_names[lab$division])), 1, 20)), lab$division)
D <- lab$division
ep <- c("' EViews: industry HOURS and PERSONS from GVA + your aggregate forecasts.",
        "' Run AFTER gva_mapping_eviews.prg (needs GVA_* series). Provide HOURS_AGG",
        "' (total hours) and EMP_AGG (total employment). Base-year labour: ABS Labour",
        "' Account 6150.0.55.003 FY2023-24; ownership of dwellings excluded (no labour).", "",
        "' Step 1 — distribute hours via GVA/productivity, scale to HOURS_AGG",
        sprintf("genr HH_%s = %.6f*%s", D, lab$hours_intensity, gva_nm[D]),
        paste0("genr HH_SUM = ", paste(sprintf("HH_%s", D), collapse = " + ")),
        sprintf("genr HOURS_%s = HOURS_AGG*HH_%s/HH_SUM", D, D), "",
        "' Step 2 — convert hours to persons via base hours/worker, scale to EMP_AGG",
        sprintf("genr EE_%s = HOURS_%s/%.3f", D, D, lab$hours_per_worker),
        paste0("genr EE_SUM = ", paste(sprintf("EE_%s", D), collapse = " + ")),
        sprintf("genr EMP_%s = EMP_AGG*EE_%s/EE_SUM", D, D))
writeLines(ep, "outputs/employment_eviews.prg")
cat("  [OK] employment_eviews.prg\n")

# ── Import-intensity adjustment (optional): make domestic shares move with the data ──
write.csv(penet_tbl, "outputs/import_intensity.csv", row.names = FALSE)
cat("  [OK] import_intensity.csv\n")
imp_map <- c(non_rent = "NONRENT", G = "GOV", I = "INV", dI = "DINV", rural_goods = "X_RURAL",
             nonrural_commodities = "X_COMM", manufactured = "X_MANUF", services = "X_SERV",
             all_other = "X_OTHER")
s_of <- c(non_rent = as.numeric(sC["non_rent"]), G = as.numeric(dom_share_cat["G"]),
          I = as.numeric(dom_share_cat["I"]), dI = as.numeric(dom_share_cat["dI"]),
          rural_goods = as.numeric(sX["rural_goods"]), nonrural_commodities = as.numeric(sX["nonrural_commodities"]),
          manufactured = as.numeric(sX["manufactured"]), services = as.numeric(sX["services"]),
          all_other = as.numeric(sX["all_other"]))
m_of <- 1 - s_of
ia <- c("' OPTIONAL import-intensity adjustment — run BEFORE gva_mapping_eviews.prg.",
        "' Scales import-heavy drivers in place so domestic content tracks your import",
        "' forecast (frozen at base if you skip this). Provide M_AGG (imports forecast).",
        sprintf("' PHI = import penetration index (1 at the %s base; >1 => imports rising).", base_lbl),
        sprintf("genr PHI = (M_AGG/(RENT+NONRENT+GOV+INV+DINV+X_RURAL+X_COMM+X_MANUF+X_SERV+X_OTHER)) / %.4f", penet0_cp),
        "' adjusted drivers (rent, government, exports barely move — near-100% domestic):")
for (k in names(imp_map)) if (m_of[k] > 0.005)
  ia <- c(ia, sprintf("genr %s = %s * (1 - PHI*%.4f)/%.4f", imp_map[k], imp_map[k], m_of[k], s_of[k]))
writeLines(ia, "outputs/import_adjust.prg")
cat("  [OK] import_adjust.prg\n")

# ============================================================
# SECTION 10 — SAVE OUTPUTS
# ============================================================
cat("\n════ SECTION 10 — SAVE OUTPUTS ═════════════════════════════\n")
io_model <- list(
  A_d = A_d, L_d = L_d, v = v, x = x, Z_d = Z_d, total_va = total_va,
  taxes_on_products = taxes_on_products, n_ind = n_ind,
  phi = phi, dom_share_cat = dom_share_cat, cat_tot = cat_tot,
  phi_X = phi_X, sX = sX, xbase = xbase, xlev = xlev, xbucket = xbucket,
  phi_C = phi_C, sC = sC, cbase = cbase,
  gold_export_base = gold_export_base, gold_share_2102 = gold_share_2102,
  industry_codes = industry_codes, industry_names = industry_names,
  division = division, div_names = div_names, bias_annual = bias_annual,
  rho_basic_to_market = rho, prod_tax_wedge = prod_tax_wedge, labour = lab,
  penetration = penet_tbl, penet0 = penet0, penet0_cp = penet0_cp,
  agg_div = agg_div, assemble_fd = assemble_fd, forecast_gva = forecast_gva,
  forecast_industry_gva = forecast_industry_gva)
# Rebind the saved functions to a self-contained environment so io_model.rds
# works standalone (readRDS in a fresh session keeps access to L_d, phi, v, ...).
model_env <- list2env(io_model)
for (fn in c("agg_div", "assemble_fd", "forecast_gva", "forecast_industry_gva")) {
  environment(model_env[[fn]]) <- model_env      # rebind the copy that lookups resolve to
  io_model[[fn]] <- model_env[[fn]]
}
saveRDS(io_model, "outputs/io_model.rds");           cat("  [OK] io_model.rds\n")
write.csv(val_df, "outputs/validation_results.csv", row.names = FALSE); cat("  [OK] validation_results.csv\n")
write.csv(backtest, "outputs/backtest_results.csv", row.names = FALSE); cat("  [OK] backtest_results.csv\n")
write.csv(bias_tbl, "outputs/bias_factors.csv", row.names = FALSE);     cat("  [OK] bias_factors.csv\n")
comp_df <- data.frame(industry_code = industry_codes, industry_name = industry_names,
                      division = division,
                      f_C = phi$C, f_G = phi$G, f_I = phi$I, f_dI = phi$dI, f_X = phi$X,
                      v = as.numeric(v), stringsAsFactors = FALSE)
write.csv(comp_df, "outputs/composition_vectors.csv", row.names = FALSE); cat("  [OK] composition_vectors.csv\n")
write.csv(data.frame(industry_code = industry_codes, industry_name = industry_names,
                     division = division, round(Beta_ind, 5), row.names = NULL),
          "outputs/gva_mapping_industry.csv", row.names = FALSE);  cat("  [OK] gva_mapping_industry.csv\n")
write.csv(data.frame(division = names(div_names), division_name = div_names,
                     round(Beta_div, 5), row.names = NULL),
          "outputs/gva_mapping_division.csv", row.names = FALSE);  cat("  [OK] gva_mapping_division.csv\n")
write.csv(data.frame(division = names(div_names), division_name = div_names,
                     round(Beta_div_mkt, 5), row.names = NULL),
          "outputs/gva_mapping_division_market.csv", row.names = FALSE); cat("  [OK] gva_mapping_division_market.csv (market-price inputs)\n")
write.csv(data.frame(industry_code = industry_codes, industry_name = industry_names,
                     division = division, round(Beta_ind_mkt, 5), row.names = NULL),
          "outputs/gva_mapping_industry_market.csv", row.names = FALSE); cat("  [OK] gva_mapping_industry_market.csv\n")
L_df <- as.data.frame(L_d); colnames(L_df) <- rownames(L_df) <- industry_names
write.csv(L_df, "outputs/leontief_inverse.csv", row.names = TRUE);      cat("  [OK] leontief_inverse.csv\n")

cat("\n════ SUMMARY ═══════════════════════════════════════════════\n")
cat(sprintf("  Industries: %d  |  In-sample GVA within 1%%: %d/%d  |  agg err %+.3f%%\n",
            n_ind, sum(abs(err0) < 1, na.rm = TRUE), n_ind,
            (sum(fc0$gva) - sum(total_va)) / sum(total_va) * 100))
post <- sort(test_years[test_years > base_fy])
if (length(post)) {
  med <- sapply(post, function(fy) median(abs(backtest$gap_pp[backtest$fy_end == fy])))
  cat(sprintf("  Backtest median|gap| (post-base yrs %s): %s pp\n",
              paste(post - 1, post %% 100, sep = "-", collapse = ", "),
              paste(sprintf("%.2f", med), collapse = ", ")))
}
sink(type = "message"); sink()
cat("Done.\n")
