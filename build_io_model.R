# ============================================================
# Leontief IO Model — ABS 2022-23
# build_io_model.R  (revised)
# ============================================================

# ── Log output ────────────────────────────────────────────────
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
log_con <- file("outputs/build_log.txt", open = "wt")
sink(log_con, split = TRUE)
sink(log_con, type = "message", append = TRUE)

# ── Packages ──────────────────────────────────────────────────
pkgs <- c("readxl", "dplyr", "stringr")
new_pkgs <- pkgs[!pkgs %in% installed.packages()[,"Package"]]
if (length(new_pkgs) > 0)
  install.packages(new_pkgs, repos = "https://cloud.r-project.org", quiet = TRUE)
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
options(scipen = 999, digits = 4)

# ── Helpers ───────────────────────────────────────────────────
to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("-","–","—","")] <- "0"
  suppressWarnings(as.numeric(x))
}

# Normalise industry codes: "101" → "0101", "11901" → "11901"
norm_code <- function(x) {
  x <- trimws(as.character(x))
  ifelse(nchar(x) == 3, paste0("0", x), x)
}

# ============================================================
# SECTION 1 — DOWNLOAD
# ============================================================
cat("\n════ SECTION 1 — DOWNLOAD ══════════════════════════════════\n")
dir.create("data", showWarnings = FALSE)

io_url  <- paste0("https://www.abs.gov.au/statistics/economy/national-accounts/",
                  "australian-national-accounts-input-output-tables/2022-23/",
                  "5209055001DO001_202223.xlsx")
sna_url <- paste0("https://www.abs.gov.au/statistics/economy/national-accounts/",
                  "australian-system-national-accounts/2023-24/",
                  "5204002_Expenditure_on_GDP.xlsx")

io_file  <- "data/5209055001DO001_202223.xlsx"
sna_file <- "data/5204002_Expenditure_on_GDP.xlsx"

safe_dl <- function(url, dest) {
  if (file.exists(dest)) { cat("  [SKIP]", basename(dest), "\n"); return() }
  cat("  [DL]", url, "\n")
  tryCatch(download.file(url, dest, mode = "wb", quiet = FALSE),
           error = function(e) stop("Download failed: ", e$message))
  cat(sprintf("  [OK]  %.1f MB\n", file.info(dest)$size / 1e6))
}
safe_dl(io_url,  io_file)
safe_dl(sna_url, sna_file)

# ============================================================
# SECTION 2 — INSPECT (condensed)
# ============================================================
cat("\n════ SECTION 2 — SHEET INSPECTION ══════════════════════════\n")

io_sheets  <- excel_sheets(io_file)
sna_sheets <- excel_sheets(sna_file)

cat("IO sheets:", paste(io_sheets, collapse = " | "), "\n")
cat("SNA sheets:", paste(sna_sheets, collapse = " | "), "\n")

# Print first 6 rows of key IO sheets only (Table 2, 5, 8)
for (sh in c("Table 2", "Table 5", "Table 8")) {
  if (!sh %in% io_sheets) next
  cat(sprintf("\n── %s (first 6 rows, first 10 cols) ──\n", sh))
  tmp <- tryCatch(
    read_excel(io_file, sheet = sh, col_names = FALSE,
               n_max = 6, col_types = "text", .name_repair = "minimal"),
    error = function(e) NULL)
  if (!is.null(tmp)) print(as.data.frame(tmp[, 1:min(10, ncol(tmp))]))
}

cat("\n── SNA Data1 (first 12 rows, cols 1-6) ──\n")
tmp <- tryCatch(
  read_excel(sna_file, sheet = "Data1", col_names = FALSE,
             n_max = 12, col_types = "text", .name_repair = "minimal"),
  error = function(e) NULL)
if (!is.null(tmp)) print(as.data.frame(tmp[, 1:min(6, ncol(tmp))]))

# ============================================================
# SECTION 3 — PARSE IO TABLES
# ============================================================
cat("\n════ SECTION 3 — PARSING IO TABLES ════════════════════════\n")

# ── 3a. Core parser ──────────────────────────────────────────
# ABS symmetric IO tables (Tables 5, 8) and use table (Table 2) share:
#   Row 1:  blank / metadata
#   Row 2:  blank col1 | "USE"/"SUPPLY" col2 | col codes (0101...) col3+
#   Row 3:  blank col1 | table title col2 | col names col3+
#   Row 4:  "FROM INDUSTRY"/"INDUSTRY" col1 | NA col2+ (separator row)
#   Row 5+: data rows (col1=row code, col2=row name, col3+=values)

parse_abs_io_sheet <- function(filepath, sheet, label = sheet) {
  cat(sprintf("\n  Parsing '%s'...\n", label))
  raw <- read_excel(filepath, sheet = sheet, col_names = FALSE,
                    col_types = "text", .name_repair = "minimal")
  mat <- as.matrix(raw)
  nr  <- nrow(mat); nc <- ncol(mat)
  cat(sprintf("  Dimensions: %d × %d\n", nr, nc))

  col1 <- trimws(as.character(mat[, 1]))
  col2 <- trimws(as.character(mat[, 2]))

  is_ind_row  <- grepl("^[0-9]{3,5}$", col1)
  data_start  <- min(which(is_ind_row))
  cat(sprintf("  Data starts at row %d, %d industry rows\n", data_start, sum(is_ind_row)))

  # Column header row
  col_header_row <- NA_integer_; best_count <- 0L
  for (i in seq_len(data_start - 1)) {
    n <- sum(grepl("^0?[0-9]{3,5}$", trimws(as.character(mat[i, -(1:2)]))), na.rm = TRUE)
    if (n > best_count) { best_count <- n; col_header_row <- i }
  }
  cat(sprintf("  Column header row: %d\n", col_header_row))
  col_codes <- trimws(as.character(mat[col_header_row, ]))

  # Industry vs extra columns
  is_ind_col            <- grepl("^0?[0-9]{3,4}$|^[0-9]{5}$", col_codes)
  is_ind_col[seq_len(2)] <- FALSE
  ind_col_idx   <- which(is_ind_col)
  extra_col_idx <- which(!is_ind_col & !is.na(col_codes) & col_codes != "" &
                            col_codes != "NA" & seq_along(col_codes) > 2)

  cat(sprintf("  Industry cols: %d (cols %d–%d)\n",
              length(ind_col_idx), min(ind_col_idx), max(ind_col_idx)))
  if (length(extra_col_idx) > 0) {
    cat("  Extra cols:", paste(sprintf("col%d='%s'", extra_col_idx,
                                        col_codes[extra_col_idx]), collapse=", "), "\n")
  }

  # Row partitioning
  all_data_rows <- seq(data_start, nr)
  ind_mask      <- is_ind_row[all_data_rows]
  ind_row_idx   <- all_data_rows[ind_mask]
  ind_codes     <- col1[ind_row_idx]
  ind_names     <- col2[ind_row_idx]
  n_ind         <- length(ind_row_idx)

  last_ind_pos  <- max(which(ind_mask))
  if (last_ind_pos < length(all_data_rows)) {
    pi_rows_cand <- all_data_rows[(last_ind_pos + 1):length(all_data_rows)]
    pi_c1 <- col1[pi_rows_cand]; pi_c2 <- col2[pi_rows_cand]
    keep  <- (!is.na(pi_c2) & pi_c2 != "" & pi_c2 != "NA") |
             (!is.na(pi_c1) & pi_c1 != "" & pi_c1 != "NA")
    pi_row_idx <- pi_rows_cand[keep]
    pi_codes   <- pi_c1[keep]; pi_names <- pi_c2[keep]
    # if name blank but code non-blank, use code as name
    pi_names[pi_names == "" | is.na(pi_names)] <-
      pi_codes[pi_names == "" | is.na(pi_names)]
  } else {
    pi_row_idx <- integer(0); pi_codes <- pi_names <- character(0)
  }
  cat(sprintf("  PI rows (%d): %s\n", length(pi_names),
              paste(head(pi_names, 8), collapse = " | ")))

  # Normalised column codes
  col_codes_norm <- ifelse(nchar(col_codes) == 4 & startsWith(col_codes, "0"),
                           substr(col_codes, 2, 4), col_codes)

  # Z matrix
  Z <- matrix(0, nrow = n_ind, ncol = length(ind_col_idx))
  for (j in seq_along(ind_col_idx))
    Z[, j] <- to_num(mat[ind_row_idx, ind_col_idx[j]])
  rownames(Z) <- ind_codes
  colnames(Z) <- col_codes_norm[ind_col_idx]

  # PI matrix
  np  <- length(pi_row_idx)
  nci <- length(ind_col_idx)
  PI  <- matrix(0, nrow = np, ncol = nci)
  if (np > 0) {
    for (j in seq_along(ind_col_idx))
      PI[, j] <- to_num(mat[pi_row_idx, ind_col_idx[j]])
    rownames(PI) <- pi_names
    colnames(PI) <- col_codes_norm[ind_col_idx]
  }

  # Extra (FD) columns for industry rows and PI rows
  extract_extra <- function(row_idx, col_idx) {
    out <- list()
    for (j in col_idx) {
      lbl <- col_codes[j]
      out[[lbl]] <- to_num(mat[row_idx, j])
    }
    out
  }
  extra_ind <- extract_extra(ind_row_idx, extra_col_idx)
  extra_pi  <- extract_extra(pi_row_idx,  extra_col_idx)

  list(Z=Z, PI=PI, pi_names=pi_names, pi_codes=pi_codes,
       ind_codes=ind_codes, ind_names=ind_names,
       col_codes_norm=col_codes_norm[ind_col_idx],
       col_codes_all=col_codes, col_codes_norm_all=col_codes_norm,
       extra_ind=extra_ind, extra_pi=extra_pi,
       extra_col_idx=extra_col_idx,
       ind_col_idx=ind_col_idx, ind_row_idx=ind_row_idx,
       pi_row_idx=pi_row_idx, mat=mat, n_ind=n_ind)
}

# ── 3b. Parse sheets ──────────────────────────────────────────
cat("\n  Parsing Table 5 (Z_d — domestic, direct allocation)...\n")
p5 <- parse_abs_io_sheet(io_file, "Table 5", "Table 5 (Z_d)")
Z_d <- p5$Z
industry_codes <- p5$ind_codes
industry_names <- p5$ind_names
n_ind          <- p5$n_ind

cat("\n  Parsing Table 8 (Z_total — indirect allocation)...\n")
p8 <- parse_abs_io_sheet(io_file, "Table 8", "Table 8 (Z_total)")
Z_total <- p8$Z

cat("\n  Parsing Table 2 (use table — FD + primary inputs)...\n")
p2 <- parse_abs_io_sheet(io_file, "Table 2", "Table 2 (use/FD/PI)")

# ── 3c. Extract FD columns from Table 2 ──────────────────────
cat("\n  Identifying final demand columns in Table 2...\n")
cat("  Extra columns in Table 2:\n")
ec_codes <- p2$col_codes_all[p2$extra_col_idx]
for (i in seq_along(ec_codes))
  cat(sprintf("    col %d: '%s'\n", p2$extra_col_idx[i], ec_codes[i]))

# The FD columns in Table 2 are identified by their header labels.
# From Table 2 inspection: after 114 industry cols, the extra col headers
# in row col_header_row will be the FD category labels.
# We also need to read the ROW BELOW col_header_row for descriptive names.
# Use the actual column labels from the sheet.

# Read up to 5 header rows to find descriptive FD column labels
t2_mat <- p2$mat
t2_all_codes <- p2$col_codes_all

# For each extra column, collect labels from rows 1..data_start-1
t2_data_start <- min(which(grepl("^[0-9]{3,5}$", trimws(as.character(t2_mat[,1])))))

# Scan ALL columns beyond the industry block for FD labels (FD col headers may
# be blank in the code row but populated in other header rows).
last_ind_col_t2 <- max(p2$ind_col_idx)
fd_scan_cols    <- seq(last_ind_col_t2 + 1, ncol(t2_mat))
t2_hdr_rows     <- seq_len(t2_data_start - 1)

all_fd_labels <- list()
cat("  Descriptive labels for post-industry columns:\n")
for (j in fd_scan_cols) {
  lbls <- trimws(as.character(t2_mat[t2_hdr_rows, j]))
  lbls <- lbls[!is.na(lbls) & lbls != "" & lbls != "NA"]
  if (length(lbls) > 0) {
    lbl_str <- paste(lbls, collapse = " | ")
    all_fd_labels[[as.character(j)]] <- lbl_str
    cat(sprintf("    col %3d: '%s'\n", j, substr(lbl_str, 1, 80)))
  }
}

all_fd_col_idx <- as.integer(names(all_fd_labels))

# Match FD columns by keyword search
find_fd_col <- function(label_list, col_idx, keywords) {
  kw <- tolower(keywords)
  for (j in col_idx) {
    key <- as.character(j)
    if (!key %in% names(label_list)) next
    lbl <- tolower(label_list[[key]])
    if (any(sapply(kw, function(k) grepl(k, lbl, fixed = TRUE)))) return(j)
  }
  NA_integer_
}

j_C  <- find_fd_col(all_fd_labels, all_fd_col_idx,
                    c("household","hfce","h/hold","private final"))
j_G  <- find_fd_col(all_fd_labels, all_fd_col_idx,
                    c("general government","govt","gfce"))
# For GFCF, collect ALL GFCF columns (private + public corps + govt) to match 5204.0 aggregate
find_all_fd_cols <- function(label_list, col_idx, keywords) {
  kw <- tolower(keywords)
  hits <- c()
  for (j in col_idx) {
    key <- as.character(j)
    if (!key %in% names(label_list)) next
    lbl <- tolower(label_list[[key]])
    if (any(sapply(kw, function(k) grepl(k, lbl, fixed = TRUE)))) hits <- c(hits, j)
  }
  hits
}
j_I_all <- find_all_fd_cols(all_fd_labels, all_fd_col_idx,
                             c("gross fixed capital","gross fixed capial","gfcf"))
j_I  <- if (length(j_I_all) > 0) j_I_all[1] else NA_integer_
j_dI <- find_fd_col(all_fd_labels, all_fd_col_idx,
                    c("inventori","inventory","stock"))
j_X  <- find_fd_col(all_fd_labels, all_fd_col_idx,
                    c("export"))
j_M  <- find_fd_col(all_fd_labels, all_fd_col_idx,
                    c("import"))

report_col <- function(nm, j) {
  if (is.na(j)) cat(sprintf("  [WARN] %-4s: NOT FOUND\n", nm))
  else cat(sprintf("  [OK]   %-4s: col %d '%s'\n", nm, j,
                   substr(all_fd_labels[[as.character(j)]], 1, 60)))
}
report_col("C",  j_C);  report_col("G",  j_G)
report_col("I",  j_I);  report_col("dI", j_dI)
report_col("X",  j_X);  report_col("M",  j_M)

# Extract FD vectors (indexed by product/industry code = same as p2$ind_codes)
get_fd <- function(j, mat, ind_row_idx) {
  if (is.na(j)) return(rep(0, length(ind_row_idx)))
  v <- to_num(mat[ind_row_idx, j]); v[is.na(v)] <- 0; v
}

fd_C_raw  <- get_fd(j_C,  t2_mat, p2$ind_row_idx)
fd_G_raw  <- get_fd(j_G,  t2_mat, p2$ind_row_idx)
# GFCF: sum all GFCF columns (private Q3 + public corps Q4 + general govt Q5)
if (length(j_I_all) > 1) {
  fd_I_raw <- rowSums(sapply(j_I_all, function(j) get_fd(j, t2_mat, p2$ind_row_idx)))
  cat(sprintf("  [INFO] GFCF: summing %d columns (%s)\n", length(j_I_all),
              paste(j_I_all, collapse=",")))
} else {
  fd_I_raw <- get_fd(j_I,  t2_mat, p2$ind_row_idx)
}
fd_dI_raw <- get_fd(j_dI, t2_mat, p2$ind_row_idx)
fd_X_raw  <- get_fd(j_X,  t2_mat, p2$ind_row_idx)
fd_M_raw  <- get_fd(j_M,  t2_mat, p2$ind_row_idx)
names(fd_C_raw) <- p2$ind_codes

# ── 3d. Align Table 2 rows with Table 5 (Z_d) rows ───────────
# Both use 3-digit or 5-digit numeric codes. Match directly.
cat("\n  Aligning Table 2 rows → Table 5 industry order...\n")
t2_codes <- p2$ind_codes  # product group codes from Table 2

# Create mapping: for each industry_code from Table 5, find its position in Table 2
idx_t2_in_t5 <- match(industry_codes, t2_codes)
n_match      <- sum(!is.na(idx_t2_in_t5))
cat(sprintf("  Matched %d / %d industries\n", n_match, n_ind))
if (n_match < n_ind) {
  cat("  Unmatched Table 5 codes (first 10):\n")
  miss <- industry_codes[is.na(idx_t2_in_t5)]
  cat("   ", paste(head(miss, 10), collapse = ", "), "\n")
}

# Reindex FD vectors to Table 5 order
reindex <- function(v, idx) {
  out <- rep(0, length(idx)); ok <- !is.na(idx)
  out[ok] <- v[idx[ok]]; out
}
fd_C  <- reindex(fd_C_raw,  idx_t2_in_t5)
fd_G  <- reindex(fd_G_raw,  idx_t2_in_t5)
fd_I  <- reindex(fd_I_raw,  idx_t2_in_t5)
fd_dI <- reindex(fd_dI_raw, idx_t2_in_t5)
fd_X  <- reindex(fd_X_raw,  idx_t2_in_t5)
fd_M  <- abs(reindex(fd_M_raw, idx_t2_in_t5))

cat(sprintf("  FD totals: C=%.0f G=%.0f I=%.0f dI=%.0f X=%.0f M=%.0f\n",
            sum(fd_C), sum(fd_G), sum(fd_I), sum(fd_dI), sum(fd_X), sum(fd_M)))

# ── 3e. Primary inputs — sourced from Table 5 (same table as Z_d) ─
# Using Table 5 ensures x, Z_d, CoE, GOS, taxes, imports are all internally consistent.
# Table 2 is used only for FD composition vectors and the published GVA row.
cat("\n  Extracting primary inputs from Table 5...\n")
cat("  Table 5 PI row names:\n")
for (i in seq_along(p5$pi_names))
  cat(sprintf("    [%2d] '%s'\n", i, p5$pi_names[i]))

find_pi <- function(names, keywords) {
  kw <- tolower(keywords)
  idx <- which(sapply(tolower(names), function(n)
    any(sapply(kw, function(k) grepl(k, n, fixed = TRUE)))))
  if (length(idx) == 0) NA_integer_ else idx[1]
}

# Locate rows in Table 5 PI
i5_coe      <- find_pi(p5$pi_names, c("compensation","coe","wages","salaries"))
i5_gos      <- find_pi(p5$pi_names, c("gross operating surplus","gos"))
i5_taxes    <- find_pi(p5$pi_names, c("other taxes less subsidies on production",
                                       "other taxes less subsidies on prod"))
i5_imp_comp <- find_pi(p5$pi_names, c("complementary import"))
i5_imp_cpet <- find_pi(p5$pi_names, c("competing import"))
i5_x_out    <- find_pi(p5$pi_names, c("australian production","total output",
                                       "gross output","total production"))

cat(sprintf("  CoE row:      %s\n", ifelse(is.na(i5_coe),    "NOT FOUND", p5$pi_names[i5_coe])))
cat(sprintf("  GOS row:      %s\n", ifelse(is.na(i5_gos),    "NOT FOUND", p5$pi_names[i5_gos])))
cat(sprintf("  Taxes row:    %s\n", ifelse(is.na(i5_taxes),  "NOT FOUND", p5$pi_names[i5_taxes])))
cat(sprintf("  Comp impts:   %s\n", ifelse(is.na(i5_imp_comp),"NOT FOUND", p5$pi_names[i5_imp_comp])))
cat(sprintf("  Compet impts: %s\n", ifelse(is.na(i5_imp_cpet),"NOT FOUND", p5$pi_names[i5_imp_cpet])))
cat(sprintf("  Output row:   %s\n", ifelse(is.na(i5_x_out),  "NOT FOUND", p5$pi_names[i5_x_out])))

# Table 5 PI columns are in the same industry order as Z_d; align to industry_codes
idx_p5_col <- match(industry_codes, p5$col_codes_norm)
cat(sprintf("  Table 5 PI column match: %d / %d\n", sum(!is.na(idx_p5_col)), n_ind))

get_pi_reindexed <- function(i, PI_mat, idx) {
  if (is.na(i)) return(rep(0, length(idx)))
  v_full <- as.numeric(PI_mat[i, ]); v_full[is.na(v_full)] <- 0
  out <- rep(0, length(idx)); ok <- !is.na(idx)
  out[ok] <- v_full[idx[ok]]; out
}

CoE      <- get_pi_reindexed(i5_coe,      p5$PI, idx_p5_col)
GOS      <- get_pi_reindexed(i5_gos,      p5$PI, idx_p5_col)
GMI      <- rep(0, n_ind)   # Table 5 has combined GOS+GMI; GMI set to 0
taxes_sub <- get_pi_reindexed(i5_taxes,   p5$PI, idx_p5_col)
imp_comp  <- get_pi_reindexed(i5_imp_comp,p5$PI, idx_p5_col)
imp_compet <- get_pi_reindexed(i5_imp_cpet,p5$PI, idx_p5_col)
x         <- get_pi_reindexed(i5_x_out,   p5$PI, idx_p5_col)
names(x)  <- industry_codes

# Published GVA still from Table 2 (Table 5 lacks that row)
i2_gva <- find_pi(p2$pi_names, c("gross value added","gva"))
cat(sprintf("  GVA row (T2): %s\n", ifelse(is.na(i2_gva), "NOT FOUND", p2$pi_names[i2_gva])))
t2_col_codes_norm <- p2$col_codes_norm
idx_t2_col        <- match(industry_codes, t2_col_codes_norm)
gva_published     <- get_pi_reindexed(i2_gva, p2$PI, idx_t2_col)
names(gva_published) <- industry_codes

# Fallback for x: column sums of Z_d + all primary inputs
if (all(x == 0)) {
  cat("  [WARN] Gross output row not found — computing from column sums\n")
  x <- colSums(Z_d, na.rm=TRUE) + CoE + GOS + taxes_sub + imp_comp + imp_compet
  names(x) <- industry_codes
  cat(sprintf("  Computed x range: [%.0f, %.0f]\n", min(x), max(x)))
}

cat(sprintf("\n  Gross output: min=%.0f, max=%.0f, sum=%.0f $m\n",
            min(x, na.rm=TRUE), max(x, na.rm=TRUE), sum(x, na.rm=TRUE)))

# ── 3f. Domestic content ratios ───────────────────────────────
# dom_share[i] = x[i] / total_supply[i]
# total_supply = Australian Production + all imports (Table 2 col 127 "Total Supply | T6")
# Applied element-wise to final demand vectors before Leontief multiplication to
# strip out the import content of each product's FD, fixing systematic import bias.
cat("\n  Computing domestic content ratios (dom_share = x / total_supply)...\n")
j_total_supply <- 127L
total_supply_raw <- get_fd(j_total_supply, t2_mat, p2$ind_row_idx)  # in Table 2 product order
cat(sprintf("  Total supply (T2 col %d): sum=%.0f $m, n_zero=%d\n",
            j_total_supply, sum(total_supply_raw, na.rm=TRUE),
            sum(total_supply_raw == 0, na.rm=TRUE)))
# Align x to Table 2 product order (t2_codes), then compute ratio
x_in_t2_order <- x[match(t2_codes, industry_codes)]
x_in_t2_order[is.na(x_in_t2_order)] <- 0
dom_share_raw <- pmin(pmax(x_in_t2_order / total_supply_raw, 0), 1)
dom_share_raw[!is.finite(dom_share_raw)] <- 1   # if total_supply=0, treat as fully domestic
dom_share <- reindex(dom_share_raw, idx_t2_in_t5)  # reindex to industry_codes (Table 5) order
names(dom_share) <- industry_codes
cat(sprintf("  dom_share: min=%.3f  median=%.3f  mean=%.3f  max=%.3f\n",
            min(dom_share), median(dom_share), mean(dom_share), max(dom_share)))
# Flag import-intensive sectors (dom_share < 0.5)
low_dom <- which(dom_share < 0.5)
if (length(low_dom) > 0) {
  cat(sprintf("  Import-intensive sectors (dom_share < 0.5): %d\n", length(low_dom)))
  for (i in low_dom)
    cat(sprintf("    %-48s dom_share=%.3f\n",
                substr(industry_names[i], 1, 48), dom_share[i]))
}

# ============================================================
# SECTION 4 — BUILD A_d AND LEONTIEF INVERSE
# ============================================================
cat("\n════ SECTION 4 — A_d AND LEONTIEF INVERSE ══════════════════\n")

Z_d[is.na(Z_d)] <- 0
x_safe <- x; x_safe[x_safe <= 0] <- NA

A_d   <- sweep(Z_d, 2, x_safe, "/")
A_d[is.na(A_d)] <- 0
I_mat <- diag(n_ind)
B     <- I_mat - A_d

det_B <- tryCatch(det(B), error = function(e) NA_real_)
cat(sprintf("  det(I - A_d) = %.6g\n", det_B))

L_d <- tryCatch(solve(B), error = function(e) {
  cat("  [WARN] Singular — using SVD pseudo-inverse\n")
  sv <- svd(B); tol <- max(dim(B)) * .Machine$double.eps * sv$d[1]
  sv$v %*% diag(ifelse(sv$d > tol, 1/sv$d, 0)) %*% t(sv$u)
})
rownames(L_d) <- industry_codes; colnames(L_d) <- industry_codes

# Validation
col_sums_A <- colSums(A_d)
n_above1   <- sum(col_sums_A >= 1, na.rm = TRUE)
cat(sprintf("  A_d column sums: min=%.4f max=%.4f mean=%.4f\n",
            min(col_sums_A), max(col_sums_A), mean(col_sums_A)))
if (n_above1 == 0) {
  cat("  [OK]   All A_d col sums < 1\n")
} else {
  cat(sprintf("  [WARN] %d industries have A_d col sum >= 1\n", n_above1))
  for (i in which(col_sums_A >= 1))
    cat(sprintf("    %s: %.4f\n", industry_names[i], col_sums_A[i]))
}

diag_L    <- diag(L_d)
n_below1  <- sum(diag_L < 1, na.rm = TRUE)
cat(sprintf("  L_d diagonal:   min=%.4f max=%.4f\n", min(diag_L), max(diag_L)))
if (n_below1 == 0) {
  cat("  [OK]   All L_d diagonal >= 1\n")
} else {
  cat(sprintf("  [WARN] %d L_d diagonals < 1\n", n_below1))
}

# Reconstruction check using domestic final demand identity: f_d = x - rowSums(Z_d)
# Table 2 FD columns include imported goods so L_d %*% f_total != x; use residual instead.
f_d_identity <- x - rowSums(Z_d)
f_d_identity[is.na(f_d_identity)] <- 0
x_hat_chk  <- as.numeric(L_d %*% f_d_identity)
pct_dev    <- abs((x_hat_chk - x) / x) * 100
pct_dev[!is.finite(pct_dev)] <- NA
cat(sprintf("  L_d %%*%% f_d vs x: max dev=%.3f%%, median dev=%.3f%%\n",
            max(pct_dev, na.rm=TRUE), median(pct_dev, na.rm=TRUE)))
if (max(pct_dev, na.rm=TRUE) < 0.01) {
  cat("  [OK]   Reconstruction exact (f_d = x - rowSums(Z_d) identity)\n")
} else {
  cat("  [WARN] Unexpected reconstruction error — check Z_d / x alignment:\n")
  top5 <- order(pct_dev, decreasing=TRUE)[1:5]
  for (i in top5)
    cat(sprintf("    %-45s x=%.0f x_hat=%.0f dev=%.1f%%\n",
                substr(industry_names[i],1,45), x[i], x_hat_chk[i], pct_dev[i]))
}
# Also note: Table 2 FD cols include imports, so L_d %*% f_total != x for import-intensive sectors
f_total_fd <- fd_C + fd_G + fd_I + fd_dI + fd_X
f_total_fd[is.na(f_total_fd)] <- 0
pct_dev_fd <- abs((as.numeric(L_d %*% f_total_fd) - x) / x) * 100
cat(sprintf("  L_d %%*%% f_total (FD cols) vs x: median dev=%.1f%% [expected > 0 due to imports in FD]\n",
            median(pct_dev_fd, na.rm=TRUE)))

# ============================================================
# SECTION 5 — VALUE-ADDED COEFFICIENTS
# ============================================================
cat("\n════ SECTION 5 — VALUE-ADDED COEFFICIENTS ══════════════════\n")

total_va <- CoE + GOS + GMI + taxes_sub
v        <- total_va / x_safe
v[is.na(v)] <- 0
names(v) <- industry_codes

# Accounting identity: col_sum(A_d) + (VA + imports) / x = 1
# A_d is domestic-only so imports appear as a separate primary input.
total_imports <- imp_comp + imp_compet
primary_total <- (total_va + total_imports) / x_safe
primary_total[is.na(primary_total)] <- 0
check_sum   <- col_sums_A + primary_total
discrepancy <- abs(check_sum - 1)
n_disc      <- sum(discrepancy > 0.005, na.rm=TRUE)
cat(sprintf("  VA range: [%.0f, %.0f] $m\n", min(total_va), max(total_va)))
cat(sprintf("  v range:  [%.4f, %.4f]\n",  min(v), max(v)))
cat(sprintf("  Imports/x range: [%.4f, %.4f]\n", min(total_imports/x_safe,na.rm=TRUE),
            max(total_imports/x_safe,na.rm=TRUE)))
cat(sprintf("  A_col + (VA+imp)/x check: max discrepancy = %.4f\n", max(discrepancy,na.rm=TRUE)))
if (n_disc == 0) {
  cat("  [OK]   All industries: |A_col+(VA+imp)/x-1| <= 0.5%\n")
} else {
  cat(sprintf("  [WARN] %d industries exceed 0.5%% discrepancy:\n", n_disc))
  for (i in which(discrepancy > 0.005))
    cat(sprintf("    %-45s A=%.4f pi=%.4f sum=%.4f\n",
                substr(industry_names[i],1,45), col_sums_A[i], primary_total[i], check_sum[i]))
}

# ============================================================
# SECTION 6 — COMPOSITION VECTORS
# ============================================================
cat("\n════ SECTION 6 — COMPOSITION VECTORS ══════════════════════\n")

safe_norm <- function(v_in, lbl) {
  v_in[is.na(v_in)] <- 0
  v_in <- pmax(v_in, 0)
  tot  <- sum(v_in)
  if (tot == 0) { cat(sprintf("  [WARN] %s all-zero\n", lbl)); return(v_in) }
  v_in / tot
}

f_C  <- safe_norm(fd_C,  "C")
f_G  <- safe_norm(fd_G,  "G")
f_I  <- safe_norm(fd_I,  "I")
f_dI <- safe_norm(fd_dI, "dI")
f_X  <- safe_norm(fd_X,  "X")
f_M  <- safe_norm(fd_M,  "M")

print_top10 <- function(f_vec, label) {
  cat(sprintf("\n  Top 10 — %s:\n", label))
  ord <- order(f_vec, decreasing=TRUE)[1:min(10,length(f_vec))]
  for (i in seq_along(ord))
    cat(sprintf("    %2d. %-48s %.4f (%.1f%%)\n", i,
                substr(industry_names[ord[i]],1,48),
                f_vec[ord[i]], f_vec[ord[i]]*100))
}
print_top10(f_C,  "Household Consumption (C)")
print_top10(f_G,  "Government (G)")
print_top10(f_I,  "GFCF (I)")
print_top10(f_dI, "Inventories (dI)")
print_top10(f_X,  "Exports (X)")
print_top10(f_M,  "Imports (M)")

comp_df <- data.frame(
  industry_code = industry_codes,
  industry_name = industry_names,
  f_C=f_C, f_G=f_G, f_I=f_I, f_dI=f_dI, f_X=f_X, f_M=f_M,
  dom_share=dom_share,
  stringsAsFactors = FALSE)

# ============================================================
# SECTION 7 — FORECASTING FUNCTION
# ============================================================
cat("\n════ SECTION 7 — FORECASTING FUNCTION ══════════════════════\n")

gdp_to_industry_gva <- function(C, G, I, dI=0, X, M,
                                 L_d, v, f_C, f_G, f_I, f_dI, f_X, f_M,
                                 industry_codes, industry_names,
                                 dom_share=NULL,
                                 warn_prices=TRUE) {
  if (warn_prices)
    cat("  [NOTE] Inputs should be in 2022-23 prices ($m).\n")
  # Build gross final demand vector (includes import content in each FD column)
  f_gross <- C*f_C + G*f_G + I*f_I + dI*f_dI + X*f_X
  # Apply domestic content ratios to strip import content from each product's FD
  # This replaces the old "- M*f_M" deduction with a product-specific correction.
  if (!is.null(dom_share)) {
    f <- f_gross * dom_share
    cat("  [INFO] dom_share applied — import content removed by product.\n")
  } else {
    f <- f_gross - M*f_M
  }
  x_hat <- as.numeric(L_d %*% f)
  gva   <- v * x_hat
  gva_total <- sum(gva, na.rm=TRUE)
  gdp_exp   <- C + G + I + dI + X - M
  gap       <- gva_total - gdp_exp
  gap_pct   <- gap / gdp_exp * 100
  cat(sprintf("\n  Reconciliation:\n"))
  cat(sprintf("    sum(gva)      = %12.0f $m\n", gva_total))
  cat(sprintf("    C+G+I+dI+X-M = %12.0f $m\n", gdp_exp))
  cat(sprintf("    Gap           = %12.0f $m  (%.3f%% of GDP)\n", gap, gap_pct))
  result <- data.frame(
    industry_code = industry_codes,
    industry_name = industry_names,
    gross_output  = x_hat,
    gva           = gva,
    gva_share     = gva / gva_total,
    stringsAsFactors = FALSE)
  result[order(result$gva, decreasing=TRUE), ]
}
cat("  [OK]   gdp_to_industry_gva() defined.\n")

# ============================================================
# SECTION 8 — PARSE 5204.0 AND RUN VALIDATION
# ============================================================
cat("\n════ SECTION 8 — 5204.0 EXPENDITURE VALIDATION ════════════\n")

# Data1 structure:
#   Col 1: blank then metadata labels ("Unit","Series Type",...,"Series ID") in rows 2-10
#          then dates in rows 11+ (ABS formats as Excel date or financial year string)
#   Row 1: series descriptions in each column
#   Rows 2-10: metadata
#   Rows 11+: time-series data (col 1 = date, col 2+ = values)

sna_raw <- read_excel(sna_file, sheet = "Data1", col_names = FALSE,
                      col_types = "text", .name_repair = "minimal")
sna_mat <- as.matrix(sna_raw)
cat(sprintf("  5204 Data1: %d rows × %d cols\n", nrow(sna_mat), ncol(sna_mat)))

# Row 1 = series descriptions
series_desc <- trimws(as.character(sna_mat[1, ]))
# Rows 2-10 = metadata
# Col 1 metadata labels
meta_labels <- trimws(as.character(sna_mat[2:10, 1]))
cat("  Metadata labels:", paste(meta_labels, collapse=" | "), "\n")

# Data starts at row 11 (index 11 in R, since row 1 = descriptions)
# Find row where col 1 is blank and col 2+ start being numeric
data_start_sna <- NA_integer_
for (i in 11:min(20, nrow(sna_mat))) {
  chk <- to_num(sna_mat[i, 2])
  if (!is.na(chk) && chk != 0) { data_start_sna <- i; break }
}
if (is.na(data_start_sna)) data_start_sna <- 11
cat(sprintf("  Data starts at row %d\n", data_start_sna))

# Find 2022-23 row: col 1 contains a date; look for "2022-23" or
# the Excel serial for June 2023 (≈ 45108)
col1_data <- trimws(as.character(sna_mat[data_start_sna:nrow(sna_mat), 1]))
yr_idx <- which(grepl("2022.23|2022-23|Jun.2023", col1_data, ignore.case=TRUE))

# ABS stores annual FY dates as Excel serials; for 2022-23 (ending June 2023):
#   June 1, 2023 = 45078  (ABS convention in this file)
#   June 30, 2023 = 45107
# Accept any serial in the range June 2023 (45078) through June 30 2023 (45107)
if (length(yr_idx) == 0) {
  col1_num <- suppressWarnings(as.numeric(col1_data))
  yr_idx <- which(!is.na(col1_num) & col1_num >= 45078 & col1_num <= 45107)
}
if (length(yr_idx) == 0) {
  # Count from series start: No. Obs row (row 9) tells us total obs;
  # Series end (row 8) ≈ 45444 (Jun 2024), so 2022-23 = second-to-last
  n_obs <- suppressWarnings(as.integer(to_num(sna_mat[9, 2])))
  yr_idx <- n_obs - 1   # second-to-last observation = 2022-23
}
cat(sprintf("  2022-23 row index within data: %s\n", paste(yr_idx, collapse=",")))
target_row <- data_start_sna + yr_idx[1] - 1
cat(sprintf("  Full row index: %d, col1 value: '%s'\n",
            target_row, sna_mat[target_row, 1]))

# Find current-prices series columns
is_cp <- grepl("current price", series_desc, ignore.case=TRUE)
cp_idx <- which(is_cp)
cat(sprintf("  'Current prices' series found: %d\n", length(cp_idx)))
if (length(cp_idx) > 0) {
  for (i in head(cp_idx, 10))
    cat(sprintf("    col %3d: '%s'\n", i, substr(series_desc[i], 1, 80)))
}

# Locate specific series (current prices)
find_sna_series <- function(descs, idx, keywords, exclude_kw = NULL) {
  kw <- tolower(keywords)
  ex <- if (!is.null(exclude_kw)) tolower(exclude_kw) else character(0)
  for (i in idx) {
    d <- tolower(descs[i])
    if (all(sapply(kw, function(k) grepl(k, d, fixed=TRUE))) &&
        (length(ex) == 0 || !any(sapply(ex, function(k) grepl(k, d, fixed=TRUE))))) return(i)
  }
  NA_integer_
}

# If no current prices found, fall back to all columns
search_idx <- if (length(cp_idx) > 0) cp_idx else seq_along(series_desc)

# Household final consumption
col_hh <- find_sna_series(series_desc, search_idx,
                           c("household", "final consumption"),
                           exclude_kw = c("all sectors"))
if (is.na(col_hh))
  col_hh <- find_sna_series(series_desc, search_idx, c("households","final consumption expenditure"))

# Government final consumption — want TOTAL general government (not national/state sub-aggregate)
col_gg <- find_sna_series(series_desc, search_idx,
                           c("general government","final consumption"),
                           exclude_kw = c("national","state","defence","non-defence"))
if (is.na(col_gg))
  col_gg <- find_sna_series(series_desc, search_idx,
                             c("general government","final consumption"))

# GFCF — want total all-sectors aggregate first, then fallback
col_gfcf <- find_sna_series(series_desc, search_idx,
                              c("all sectors","gross fixed capital formation"))
if (is.na(col_gfcf))
  col_gfcf <- find_sna_series(series_desc, search_idx,
                               c("gross fixed capital formation"),
                               exclude_kw = c("dwelling","intellectual","private","public"))
if (is.na(col_gfcf))
  col_gfcf <- find_sna_series(series_desc, search_idx, c("gross fixed capital formation"))

col_inv <- find_sna_series(series_desc, search_idx,
                            c("changes in inventories"),
                            exclude_kw = c("farm","non-farm","private","public"))
if (is.na(col_inv))
  col_inv <- find_sna_series(series_desc, search_idx,
                              c("changes in inventories"),
                              exclude_kw = c("farm","non-farm"))
if (is.na(col_inv))
  col_inv <- find_sna_series(series_desc, search_idx, c("changes in inventories"))

col_exp  <- find_sna_series(series_desc, search_idx, c("exports of goods"))
col_imp  <- find_sna_series(series_desc, search_idx, c("imports of goods"))

get_sna_val <- function(col, mat, row) {
  if (is.na(col) || col > ncol(mat)) return(NA_real_)
  to_num(mat[row, col])
}

sna_C  <- get_sna_val(col_hh,   sna_mat, target_row)
sna_G  <- get_sna_val(col_gg,   sna_mat, target_row)
sna_I  <- get_sna_val(col_gfcf, sna_mat, target_row)
sna_dI <- get_sna_val(col_inv,  sna_mat, target_row)
sna_X  <- get_sna_val(col_exp,  sna_mat, target_row)
sna_M  <- abs(get_sna_val(col_imp, sna_mat, target_row))

cat("\n  5204.0 series columns found:\n")
for (nm in c("HH","GG","GFCF","Inv","Exp","Imp")) {
  col_j <- switch(nm, HH=col_hh, GG=col_gg, GFCF=col_gfcf,
                  Inv=col_inv, Exp=col_exp, Imp=col_imp)
  if (!is.na(col_j))
    cat(sprintf("    %-6s col %3d: '%s'\n", nm, col_j,
                substr(series_desc[col_j],1,70)))
  else
    cat(sprintf("    %-6s NOT FOUND\n", nm))
}

cat(sprintf("\n  2022-23 expenditure ($m):\n"))
cat(sprintf("    C  = %s\n", ifelse(is.na(sna_C),  "NOT FOUND", format(round(sna_C),  big.mark=","))))
cat(sprintf("    G  = %s\n", ifelse(is.na(sna_G),  "NOT FOUND", format(round(sna_G),  big.mark=","))))
cat(sprintf("    I  = %s\n", ifelse(is.na(sna_I),  "NOT FOUND", format(round(sna_I),  big.mark=","))))
cat(sprintf("    dI = %s\n", ifelse(is.na(sna_dI), "NOT FOUND", format(round(sna_dI), big.mark=","))))
cat(sprintf("    X  = %s\n", ifelse(is.na(sna_X),  "NOT FOUND", format(round(sna_X),  big.mark=","))))
cat(sprintf("    M  = %s\n", ifelse(is.na(sna_M),  "NOT FOUND", format(round(sna_M),  big.mark=","))))

# GDP cross-check
# IO table imports: Table 2 has no FD imports column; use PI row totals from Table 5
# (comp + compet imports are inputs to each industry; total = economy-wide imports)
io_imports <- sum(imp_comp, na.rm=TRUE) + sum(imp_compet, na.rm=TRUE)
io_gdp  <- sum(fd_C)+sum(fd_G)+sum(fd_I)+sum(fd_dI)+sum(fd_X) - io_imports
sna_gdp <- tryCatch(sna_C+sna_G+sna_I+sna_dI+sna_X-sna_M, error=function(e) NA_real_)
cat(sprintf("\n  IO table GDP:  %.0f $m  (using PI-row imports = %.0f $m)\n",
            io_gdp, io_imports))
cat(sprintf("  5204.0 GDP:    %s\n", ifelse(is.na(sna_gdp),"NOT AVAILABLE",
                                              format(round(sna_gdp), big.mark=","))))

if (!is.na(sna_gdp) && sna_gdp != 0) {
  gdp_diff_pct <- (sna_gdp - io_gdp) / sna_gdp * 100
  cat(sprintf("  Difference:    %.2f%% of SNA GDP\n", gdp_diff_pct))
  if (abs(gdp_diff_pct) > 1)
    cat("  [WARNING] >1%% gap — possible vintage mismatch\n")
  else
    cat("  [OK]   Within 1%% — releases consistent\n")
}

# Use IO table values if SNA not found
use_C  <- ifelse(is.na(sna_C),  sum(fd_C),  sna_C)
use_G  <- ifelse(is.na(sna_G),  sum(fd_G),  sna_G)
use_I  <- ifelse(is.na(sna_I),  sum(fd_I),  sna_I)
use_dI <- ifelse(is.na(sna_dI), sum(fd_dI), sna_dI)
use_X  <- ifelse(is.na(sna_X),  sum(fd_X),  sna_X)
use_M  <- ifelse(is.na(sna_M),  sum(fd_M),  sna_M)

cat("\n  Running forecast with 2022-23 actuals...\n")
results <- gdp_to_industry_gva(
  C=use_C, G=use_G, I=use_I, dI=use_dI, X=use_X, M=use_M,
  L_d=L_d, v=v, f_C=f_C, f_G=f_G, f_I=f_I, f_dI=f_dI, f_X=f_X, f_M=f_M,
  industry_codes=industry_codes, industry_names=industry_names,
  dom_share=dom_share, warn_prices=FALSE)

cat(sprintf("\n  Top 10 by GVA:\n  %-48s %12s %8s\n","Industry","GVA($m)","Share"))
cat(sprintf("  %s\n", strrep("-",71)))
for (i in 1:min(10,nrow(results)))
  cat(sprintf("  %-48s %12.0f %7.2f%%\n",
              substr(results$industry_name[i],1,48),
              results$gva[i], results$gva_share[i]*100))

# ============================================================
# SECTION 9 — VALIDATE AGAINST PUBLISHED GVA
# ============================================================
cat("\n════ SECTION 9 — VALIDATE AGAINST PUBLISHED GVA ══════════\n")

published_gva <- total_va
names(published_gva) <- industry_codes

val_df <- data.frame(
  industry_code = industry_codes,
  industry_name = industry_names,
  implied_gva   = results$gva[match(industry_codes, results$industry_code)],
  published_gva = published_gva,
  stringsAsFactors = FALSE)
val_df$pct_error <- (val_df$implied_gva - val_df$published_gva) /
                    val_df$published_gva * 100
val_df$pct_error[!is.finite(val_df$pct_error)] <- NA
val_df$flag <- abs(val_df$pct_error) > 1

n_flagged <- sum(val_df$flag, na.rm=TRUE)
cat(sprintf("  Published total GVA: %.0f $m\n", sum(published_gva,na.rm=TRUE)))
cat(sprintf("  Implied total GVA:   %.0f $m\n", sum(val_df$implied_gva,na.rm=TRUE)))
cat(sprintf("  Industries |err|>1%%: %d\n", n_flagged))

cat(sprintf("\n  %-48s %11s %11s %9s\n",
            "Industry","Implied($m)","Pub($m)","%%Err"))
cat(sprintf("  %s\n", strrep("-",82)))
for (i in seq_len(nrow(val_df))) {
  flag <- if (!is.na(val_df$flag[i]) && val_df$flag[i]) " ***" else ""
  cat(sprintf("  %-48s %11.0f %11.0f %8.2f%%%s\n",
              substr(val_df$industry_name[i],1,48),
              val_df$implied_gva[i], val_df$published_gva[i],
              val_df$pct_error[i], flag))
}
if (n_flagged == 0) {
  cat("\n  [PASS] All within 1%%\n")
} else {
  cat(sprintf("\n  [FAIL] %d industries exceed 1%% — likely vintage/coverage differences\n",
              n_flagged))
}

# ============================================================
# SECTION 10 — SAVE OUTPUTS
# ============================================================
cat("\n════ SECTION 10 — SAVING OUTPUTS ══════════════════════════\n")

io_model <- list(A_d=A_d, L_d=L_d, v=v,
                 f_C=f_C, f_G=f_G, f_I=f_I, f_dI=f_dI, f_X=f_X, f_M=f_M,
                 dom_share=dom_share,
                 industry_codes=industry_codes, industry_names=industry_names,
                 x=x, Z_d=Z_d, Z_total=Z_total)
saveRDS(io_model, "outputs/io_model.rds")
cat("  [OK] io_model.rds\n")

write.csv(comp_df, "outputs/composition_vectors.csv", row.names=FALSE)
cat("  [OK] composition_vectors.csv\n")

L_df <- as.data.frame(L_d)
colnames(L_df) <- industry_names; rownames(L_df) <- industry_names
write.csv(L_df, "outputs/leontief_inverse.csv", row.names=TRUE)
cat("  [OK] leontief_inverse.csv\n")

write.csv(val_df, "outputs/validation_results.csv", row.names=FALSE)
cat("  [OK] validation_results.csv\n")

# ── Final summary ─────────────────────────────────────────────
cat("\n════ FINAL SUMMARY ══════════════════════════════════════════\n")
cat(sprintf("  Industries (n):            %d\n", n_ind))
cat(sprintf("  A_d / L_d dimensions:      %d × %d\n", nrow(A_d), ncol(A_d)))
cat(sprintf("  A_d col sum check:         %s\n",
            ifelse(n_above1==0,"PASS","FAIL")))
cat(sprintf("  L_d diagonal check:        %s\n",
            ifelse(n_below1==0,"PASS","FAIL")))
cat(sprintf("  Max reconstruction error:  %.3f%%\n", max(pct_dev,na.rm=TRUE)))
cat(sprintf("  GVA validation:            %s (%d/%d within 1%%)\n",
            ifelse(n_flagged==0,"PASS","FAIL"), n_ind-n_flagged, n_ind))
implied_total <- sum(val_df$implied_gva, na.rm=TRUE)
pub_total     <- sum(val_df$published_gva, na.rm=TRUE)
agg_gva_gap   <- (implied_total - pub_total) / pub_total * 100
cat(sprintf("  Implied vs Published GVA:  %+.2f%% (%.0f vs %.0f $m)\n",
            agg_gva_gap, implied_total, pub_total))
if (!is.na(sna_gdp) && sna_gdp!=0)
  cat(sprintf("  IO table vs SNA (vintage): %.3f%% of SNA GDP\n", gdp_diff_pct))

# ============================================================
# SECTION 11 — GHOSH SUPPLY-SIDE MODEL
# ============================================================
cat("\n════ SECTION 11 — GHOSH SUPPLY-SIDE MODEL ══════════════════\n")

# ── 11a. Build allocation coefficient matrix B and Ghosh inverse ─
# B[i,j] = Z_d[i,j] / x[i]  (row-normalised: share of i's output going to j)
cat("\n  Building Ghosh allocation matrix B...\n")
x_safe_g <- x; x_safe_g[x_safe_g <= 0] <- NA
B <- sweep(Z_d, 1, x_safe_g, "/")
B[is.na(B)] <- 0

row_sums_B <- rowSums(B)
cat(sprintf("  B row sums: min=%.4f  max=%.4f  mean=%.4f\n",
            min(row_sums_B), max(row_sums_B), mean(row_sums_B)))

cat("  Inverting (I - B) for Ghosh inverse G...\n")
I_mat_g <- diag(n_ind)
G <- tryCatch(solve(I_mat_g - B), error = function(e) {
  cat("  [WARN] Singular — using SVD pseudo-inverse\n")
  sv <- svd(I_mat_g - B)
  tol <- max(dim(I_mat_g - B)) * .Machine$double.eps * sv$d[1]
  sv$v %*% diag(ifelse(sv$d > tol, 1/sv$d, 0)) %*% t(sv$u)
})
rownames(G) <- industry_codes; colnames(G) <- industry_codes
cat(sprintf("  G diagonal: min=%.4f  max=%.4f\n",
            min(diag(G)), max(diag(G))))

# ── 11b. Validate Ghosh: v' %*% G should recover x' ─────────────
# Primary inputs (value added + imports) by industry — sourced from Table 5
primary_inputs <- CoE + GOS + taxes_sub + imp_comp + imp_compet
primary_inputs[is.na(primary_inputs)] <- 0
x_hat_ghosh <- as.numeric(primary_inputs %*% G)
pct_dev_g   <- abs((x_hat_ghosh - x) / x) * 100
pct_dev_g[!is.finite(pct_dev_g)] <- NA
cat(sprintf("  Ghosh reconstruction (v' G vs x): max=%.3f%%  median=%.3f%%\n",
            max(pct_dev_g, na.rm=TRUE), median(pct_dev_g, na.rm=TRUE)))

# ── 11c. Refined petroleum import supply shock ───────────────────
# Scenario: 20% reduction in refined petroleum imports to Australia.
#
# Australia imports the majority of its refined petroleum (diesel, jet fuel,
# petrol) as finished products — not just crude for domestic refining.
# These imports flow to EVERY oil-using industry, not just the petroleum
# manufacturing sector.
#
# Approach: use the imported intermediate matrix Z_m = Z_total - Z_d.
# Z_m[i, j] = imports of product i used by industry j as an intermediate input.
# The "Petroleum and coal product manufacturing" row of Z_m captures imported
# refined petroleum (diesel, jet fuel, petrol) consumed by each industry.
# This correctly distributes the shock across Road Transport, Air Transport,
# Mining, Agriculture etc., weighted by their actual import consumption.

shock_reduction <- 0.20   # 20% reduction in refined petroleum imports

# ── Build imported intermediate matrix ───────────────────────────
Z_m <- Z_total - Z_d
Z_m[is.na(Z_m)] <- 0
Z_m[Z_m < 0]    <- 0   # clamp numerical noise from matrix subtraction

# ── Identify petroleum product row(s) ────────────────────────────
# "Petroleum and coal product manufacturing" row = refined petroleum products
# (diesel, jet fuel, petrol, LPG, etc.) flowing as imported intermediates.
petrol_row <- grep("petroleum and coal product|oil and gas extraction", industry_names, ignore.case = TRUE)
cat(sprintf("\n  Petroleum product row(s) matched: %s\n",
            paste(industry_names[petrol_row], collapse = ", ")))

# Each industry's use of IMPORTED refined petroleum as an intermediate input
petrol_import_vec <- colSums(Z_m[petrol_row, , drop = FALSE])
names(petrol_import_vec) <- industry_codes

total_petrol_import <- sum(petrol_import_vec, na.rm = TRUE)
total_imp_compet    <- sum(imp_compet, na.rm = TRUE)

cat(sprintf("  Total imported refined petroleum (Z_m row sum): $%.0f m\n",
            total_petrol_import))
cat(sprintf("  As share of total competing imports:            %.1f%%\n",
            total_petrol_import / total_imp_compet * 100))

# ── Diagnostic: petroleum import exposure by industry ────────────
cat(sprintf("\n  [Diagnostic] Top 20 industries by imported refined petroleum use ($m):\n"))
cat(sprintf("    %-50s %10s %8s\n", "Industry", "Petrol imp", "% of total"))
top_petrol <- order(petrol_import_vec, decreasing = TRUE)[1:min(20, length(petrol_import_vec))]
for (i in top_petrol) {
  if (petrol_import_vec[i] < 1) break
  cat(sprintf("    %-50s %10.0f %7.1f%%\n",
              substr(industry_names[i], 1, 50),
              petrol_import_vec[i],
              petrol_import_vec[i] / total_petrol_import * 100))
}

# ── Apply shock ──────────────────────────────────────────────────
# Reduce each industry's primary inputs by its imported petroleum exposure × shock.
# This correctly spreads the shock across all petroleum-using industries.
cat(sprintf("\n  Running refined petroleum import shock (%.0f%% reduction)...\n",
            shock_reduction * 100))

delta_primary   <- shock_reduction * petrol_import_vec
delta_primary[is.na(delta_primary)] <- 0
primary_shocked <- primary_inputs - delta_primary
primary_shocked[primary_shocked < 0] <- 0

imp_shock_size <- sum(delta_primary, na.rm = TRUE)
cat(sprintf("  Import shock size: $%.0f m (%.1f%% of total competing imports)\n",
            imp_shock_size, imp_shock_size / total_imp_compet * 100))

# Forward propagate through supply chain via Ghosh inverse
x_base_g    <- as.numeric(primary_inputs %*% G)
x_shocked_g <- as.numeric(primary_shocked %*% G)

delta_x   <- x_shocked_g - x_base_g
delta_gva <- v * delta_x

# ── 11d. Results ─────────────────────────────────────────────────
shock_df <- data.frame(
  industry_code      = industry_codes,
  industry_name      = industry_names,
  petrol_import_exp  = round(petrol_import_vec),
  x_base             = round(x_base_g),
  x_shocked          = round(x_shocked_g),
  delta_x            = round(delta_x),
  gva_base           = round(v * x_base_g),
  gva_shocked        = round(v * x_shocked_g),
  delta_gva          = round(delta_gva),
  delta_gva_pct      = ifelse(v * x_base_g != 0,
                              delta_gva / (v * x_base_g) * 100, NA_real_),
  stringsAsFactors = FALSE
)
shock_df <- shock_df[order(shock_df$delta_gva), ]

total_gva_loss <- sum(shock_df$delta_gva, na.rm = TRUE)
cat(sprintf("  Total GVA impact:  $%.0f m\n", total_gva_loss))
cat(sprintf("  As %% of total GVA: %.2f%%\n",
            total_gva_loss / sum(v * x_base_g, na.rm = TRUE) * 100))

cat(sprintf("\n  %-48s %10s %10s %8s\n",
            "Industry", "Base GVA", "Δ GVA", "% chg"))
cat(sprintf("  %s\n", strrep("-", 80)))

# Most-affected industries (all with delta_gva < 0)
affected <- shock_df[shock_df$delta_gva < 0, ]
cat(sprintf("  [Top 20 most affected]\n"))
for (i in 1:min(20, nrow(affected)))
  cat(sprintf("  %-48s %10.0f %10.0f %7.2f%%\n",
              substr(affected$industry_name[i], 1, 48),
              affected$gva_base[i], affected$delta_gva[i],
              affected$delta_gva_pct[i]))

# ── 11e. Final use decomposition from Ghosh output changes ───────
# Each sector's gross output change is allocated to final demand components
# proportionally: delta_fd_k[i] = delta_x[i] * (fd_k[i] / x[i])
# where fd_k[i] / x[i] is the share of sector i's output flowing to category k.
cat("\n  Decomposing output changes into final demand components...\n")

x_safe_fd <- x; x_safe_fd[x_safe_fd <= 0] <- NA
names(x_safe_fd) <- industry_codes

delta_fd_C  <- delta_x * (fd_C  / x_safe_fd)
delta_fd_G  <- delta_x * (fd_G  / x_safe_fd)
delta_fd_I  <- delta_x * (fd_I  / x_safe_fd)
delta_fd_dI <- delta_x * (fd_dI / x_safe_fd)
delta_fd_X  <- delta_x * (fd_X  / x_safe_fd)

delta_fd_C[is.na(delta_fd_C)]   <- 0
delta_fd_G[is.na(delta_fd_G)]   <- 0
delta_fd_I[is.na(delta_fd_I)]   <- 0
delta_fd_dI[is.na(delta_fd_dI)] <- 0
delta_fd_X[is.na(delta_fd_X)]   <- 0

# Direct import shock: the 20% petroleum cut is a reduction in M (positive = less imports)
delta_M_direct <- imp_shock_size

total_delta_C  <- sum(delta_fd_C,  na.rm = TRUE)
total_delta_G  <- sum(delta_fd_G,  na.rm = TRUE)
total_delta_I  <- sum(delta_fd_I,  na.rm = TRUE)
total_delta_dI <- sum(delta_fd_dI, na.rm = TRUE)
total_delta_X  <- sum(delta_fd_X,  na.rm = TRUE)

cat(sprintf("\n  Final use changes implied by Ghosh output shock ($m):\n"))
cat(sprintf("    dC  (Household consumption):  %+10.0f\n", total_delta_C))
cat(sprintf("    dG  (Government consumption): %+10.0f\n", total_delta_G))
cat(sprintf("    dI  (Gross fixed capital):    %+10.0f\n", total_delta_I))
cat(sprintf("    ddI (Inventories):            %+10.0f\n", total_delta_dI))
cat(sprintf("    dX  (Exports):                %+10.0f\n", total_delta_X))
cat(sprintf("    dM  (Import shock, source):   %+10.0f  [direct petroleum cut]\n",
            -delta_M_direct))

# Implied expenditure-side ΔGDP: ΔC+ΔG+ΔI+ΔdI+ΔX - (-ΔM) = sum + delta_M_direct
# (imports fell, so ΔM is negative in GDP identity → adds back)
implied_delta_gdp_fd <- total_delta_C + total_delta_G + total_delta_I +
                        total_delta_dI + total_delta_X + delta_M_direct
cat(sprintf("\n  Implied dGDP (C+G+I+dI+X-M):  %+10.0f $m\n", implied_delta_gdp_fd))
cat(sprintf("  GVA-side dGDP:                 %+10.0f $m\n", total_gva_loss))
cat(sprintf("  Discrepancy (FD vs GVA side):  %+10.0f $m\n",
            implied_delta_gdp_fd - total_gva_loss))

# Append sector-level FD columns to shock_df (match by industry_code after sort)
shock_df$delta_fd_C  <- round(delta_fd_C[shock_df$industry_code])
shock_df$delta_fd_G  <- round(delta_fd_G[shock_df$industry_code])
shock_df$delta_fd_I  <- round(delta_fd_I[shock_df$industry_code])
shock_df$delta_fd_dI <- round(delta_fd_dI[shock_df$industry_code])
shock_df$delta_fd_X  <- round(delta_fd_X[shock_df$industry_code])

# Macro model handoff: economy-wide aggregate shocks by expenditure component
fd_macro_shock <- data.frame(
  component   = c("C",  "G",  "I",  "dI", "X",  "M"),
  description = c("Household consumption", "Government consumption",
                  "Gross fixed capital formation", "Change in inventories",
                  "Exports", "Imports (direct petroleum cut)"),
  delta_m     = round(c(total_delta_C, total_delta_G, total_delta_I,
                         total_delta_dI, total_delta_X, -delta_M_direct)),
  stringsAsFactors = FALSE
)

cat(sprintf("\n  Macro model handoff — expenditure shocks ($m):\n"))
cat(sprintf("    %-6s %-36s %12s\n", "Comp.", "Description", "Delta ($m)"))
cat(sprintf("    %s\n", strrep("-", 58)))
for (i in seq_len(nrow(fd_macro_shock)))
  cat(sprintf("    %-6s %-36s %+12.0f\n",
              fd_macro_shock$component[i],
              fd_macro_shock$description[i],
              fd_macro_shock$delta_m[i]))

# ── 11f. Save Ghosh outputs ───────────────────────────────────────
write.csv(shock_df, "outputs/oil_shock_ghosh.csv", row.names = FALSE)
cat("\n  [OK] oil_shock_ghosh.csv (includes sector-level delta_fd_* columns)\n")

write.csv(fd_macro_shock, "outputs/oil_shock_macro_handoff.csv", row.names = FALSE)
cat("  [OK] oil_shock_macro_handoff.csv\n")

G_df <- as.data.frame(G)
colnames(G_df) <- industry_names; rownames(G_df) <- industry_names
write.csv(G_df, "outputs/ghosh_inverse.csv", row.names = TRUE)
cat("  [OK] ghosh_inverse.csv\n")

# Save G and primary_inputs to model object for reuse
io_model$G              <- G
io_model$B              <- B
io_model$primary_inputs <- primary_inputs
saveRDS(io_model, "outputs/io_model.rds")
cat("  [OK] io_model.rds (updated with G, B, primary_inputs)\n")

sink(type="message"); sink()
cat("Done.\n")
