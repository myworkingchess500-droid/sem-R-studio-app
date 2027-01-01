# ==============================================================================
#  SEM_26.R — SEM Version 2.6 
# ==============================================================================
# 1. PACKAGE MANAGEMENT & SYSTEM INITIALIZATION
# ==============================================================================
required_packages <- c(
  "shiny", "bslib", "shinyjs", "data.table", "tidyverse", "plotly", "DT",
  "jsonlite", "janitor", "tools", "openxlsx", "ggplot2", "scales",
  "lavaan", "lavaan.mi", "visNetwork", "htmlwidgets", "readxl", "zip",
  "mice", "naniar", "haven"
)

missing_packages <- required_packages[!(required_packages %in% rownames(installed.packages()))]
if (length(missing_packages) > 0) {
  options(repos = c(CRAN = "https://cloud.r-project.org/"))
  install.packages(
    missing_packages,
    dependencies = TRUE,
    Ncpus = max(1L, parallel::detectCores() - 1L)
  )
}

suppressPackageStartupMessages({
  lapply(required_packages, library, character.only = TRUE)
})

options(shiny.maxRequestSize = 100 * 1024^2)
options(scipen = 999)
set.seed(20261226L)

# ==============================================================================
# 2. STATISTICAL, IMPUTATION, VALIDITY & DIAGRAM HELPERS
# ==============================================================================

# --- 2.1 Multi-format safe file ingestion ---
parse_na_codes <- function(na_text = "") {
  defaults <- c("", "NA", "NaN", "NULL", "null", ".")
  if (is.null(na_text) || !nzchar(trimws(na_text))) return(defaults)
  extra <- trimws(unlist(strsplit(as.character(na_text), ",")))
  unique(c(defaults, extra[nzchar(extra)]))
}

empty_latent_blocks <- function() {
  tibble::tibble(latent = character(), indicators = character(), weights = character())
}

detect_excel_data_sheet <- function(file_path) {
  sheets <- tryCatch(readxl::excel_sheets(file_path), error = function(e) character())
  if (length(sheets) == 0L) stop("Excel workbook contains no sheets.")
  if (length(sheets) == 1L) return(sheets[1L])
  nm_low <- tolower(trimws(sheets))
  # Ignore metadata / instruction / model-specification sheets when auto-selecting data sheet
  skip_pat <- c(
    "model_syntax", "modelsyntax", "sem_syntax", "lavaan_syntax",
    "model_spec", "modelspec", "spec", "settings", "config",
    "positions", "node_positions", "layout", "hypotheses", "hypothesis",
    "ai_instructions", "instructions", "readme", "codebook", "dictionary",
    "cover", "summary", "notes", "metadata", "guide", "audit_log"
  )
  # 1) Prefer exact well-known data sheet names
  pref_names <- c("data", "raw_data", "rawdata", "dataset", "responses", "survey_data", "sem_data", "sheet1")
  for (pn in pref_names) {
    hit <- which(nm_low == pn)
    if (length(hit) > 0L) return(sheets[hit[1L]])
  }
  # 2) Otherwise choose the non-metadata sheet with the most rows x cols
  cand_idx <- which(!(nm_low %in% skip_pat))
  if (length(cand_idx) == 0L) cand_idx <- seq_along(sheets)
  scores <- vapply(cand_idx, function(idx) {
    d <- tryCatch(suppressMessages(readxl::read_excel(file_path, sheet = sheets[idx], n_max = 200)), error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0L || ncol(d) == 0L) return(0)
    as.numeric(nrow(d)) * as.numeric(ncol(d))
  }, numeric(1))
  sheets[cand_idx[which.max(scores)]]
}

parse_sem_upload <- function(file_path, file_name = NULL, na_strings = parse_na_codes(), sheet_name = NULL) {
  if (is.null(file_path) || !file.exists(file_path)) {
    stop("Upload file path does not exist.")
  }
  ref_name <- if (!is.null(file_name) && nzchar(file_name)) file_name else file_path
  ext <- tolower(tools::file_ext(ref_name))
  chosen_sheet <- NULL

  df <- switch(
    ext,
    "csv"  = as.data.frame(data.table::fread(file_path, data.table = FALSE, na.strings = na_strings)),
    "tsv"  = as.data.frame(data.table::fread(file_path, sep = "\t", data.table = FALSE, na.strings = na_strings)),
    "txt"  = as.data.frame(data.table::fread(file_path, data.table = FALSE, na.strings = na_strings)),
    "xlsx" = , "xls" = {
      all_sh <- readxl::excel_sheets(file_path)
      chosen_sheet <- if (!is.null(sheet_name) && sheet_name %in% all_sh) sheet_name else detect_excel_data_sheet(file_path)
      as.data.frame(readxl::read_excel(file_path, sheet = chosen_sheet, na = na_strings))
    },
    "rds"  = as.data.frame(readRDS(file_path)),
    "sav"  = , "dta" = {
      d <- as.data.frame(haven::zap_labels(if (ext == "sav") haven::read_sav(file_path) else haven::read_dta(file_path)))
      d[] <- lapply(d, function(x) { x[as.character(x) %in% na_strings] <- NA; x }); d
    },
    "json" = as.data.frame(jsonlite::fromJSON(file_path, flatten = TRUE)),
    stop(sprintf("Unsupported file extension: .%s (use CSV, TSV, TXT, XLSX, XLS, RDS, JSON, SAV, or DTA).", ext))
  )

  if (nrow(df) == 0 || ncol(df) == 0) {
    stop("Uploaded dataset has zero rows or zero columns.")
  }

  # Strip completely blank trailing rows sometimes added by Excel/AI exports (type-safe across all column classes)
  non_empty_mat <- vapply(df, function(col) {
    if (is.character(col) || is.factor(col)) {
      ch <- as.character(col)
      !is.na(ch) & nzchar(trimws(ch))
    } else {
      !is.na(col)
    }
  }, logical(nrow(df)))
  if (is.null(dim(non_empty_mat))) non_empty_mat <- matrix(non_empty_mat, nrow = nrow(df))
  non_empty_rows <- rowSums(non_empty_mat) > 0L
  if (any(non_empty_rows) && !all(non_empty_rows)) df <- df[non_empty_rows, , drop = FALSE]

  orig_names <- names(df)
  out <- tibble::as_tibble(janitor::clean_names(df))
  attr(out, "orig_names") <- orig_names
  attr(out, "sheet_name") <- chosen_sheet
  out
}

# Build an exact/case-insensitive/cleaned-name lookup dictionary for AI-generated Excel specs
align_var_name <- function(nm, avail_cols) {
  nm_t <- trimws(as.character(nm))
  if (!nzchar(nm_t) || length(avail_cols) == 0L) return(nm_t)
  if (nm_t %in% avail_cols) return(nm_t)
  low_map <- stats::setNames(avail_cols, tolower(avail_cols))
  if (tolower(nm_t) %in% names(low_map)) return(unname(low_map[tolower(nm_t)]))
  clean_nm <- tryCatch(janitor::make_clean_names(nm_t), error = function(e) tolower(gsub("[^a-zA-Z0-9]+", "_", nm_t)))
  if (clean_nm %in% avail_cols) return(clean_nm)
  nm_t
}

# Opt-in smoke-test presets (explicit user selection only; logged as Source = "demo")
make_demo_dataset <- function(which_demo = "hs39") {
  if (identical(which_demo, "lgcm_na")) {
    set.seed(20261231L)
    n <- 280L
    i_lat <- rnorm(n, mean = 5.0, sd = 1.1)
    s_lat <- 0.55 + 0.25 * (i_lat - 5.0) + rnorm(n, sd = 0.45)
    t1 <- round(i_lat + 0 * s_lat + rnorm(n, sd = 0.65), 2)
    t2 <- round(i_lat + 1 * s_lat + rnorm(n, sd = 0.65), 2)
    t3 <- round(i_lat + 2 * s_lat + rnorm(n, sd = 0.65), 2)
    t4 <- round(i_lat + 3 * s_lat + rnorm(n, sd = 0.65), 2)
    # Introduce ~8% MAR missingness in later waves (smoke-tests FIML and MICE/lavaan.mi)
    t2[runif(n) < stats::plogis(-2.9 + 0.4 * (t1 - 5.0))] <- NA_real_
    t3[runif(n) < stats::plogis(-2.4 + 0.4 * (t1 - 5.0))] <- NA_real_
    t4[runif(n) < stats::plogis(-2.1 + 0.5 * (t1 - 5.0))] <- NA_real_
    df <- tibble::tibble(id = seq_len(n), t1 = t1, t2 = t2, t3 = t3, t4 = t4)
    syn <- paste(
      "i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4",
      "s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4",
      sep = "\n"
    )
    return(list(name = "Demo: LGCM + Missingness (N=280)", df = df, syntax = syn))
  }
  if (identical(which_demo, "mediation")) {
    set.seed(20261230L)
    n <- 350L
    X <- rnorm(n)
    M <- 0.55 * X + rnorm(n, sd = 0.8)
    Y <- 0.25 * X + 0.50 * M + rnorm(n, sd = 0.75)
    gen_items <- function(f, k = 4L, prefix = "x", load = 0.80) {
      out <- lapply(seq_len(k), function(j) round(pmin(7, pmax(1, 4 + load * f + rnorm(n, sd = sqrt(max(0.05, 1 - load^2))))), 0))
      stats::setNames(as.data.frame(out), paste0(prefix, seq_len(k)))
    }
    df <- dplyr::bind_cols(
      tibble::tibble(id = seq_len(n), group = sample(c("Control", "Treatment"), n, replace = TRUE)),
      gen_items(X, 4L, "lead_", 0.82),
      gen_items(M, 4L, "eng_",  0.80),
      gen_items(Y, 4L, "perf_", 0.83)
    )
    syn <- paste(
      "Leadership =~ lead_1 + lead_2 + lead_3 + lead_4",
      "Engagement =~ eng_1 + eng_2 + eng_3 + eng_4",
      "Performance =~ perf_1 + perf_2 + perf_3 + perf_4",
      "Engagement ~ Leadership",
      "Performance ~ Leadership + Engagement",
      sep = "\n"
    )
    return(list(name = "Demo: Mediation SEM (N=350)", df = df, syntax = syn))
  }
  # Default: Classic Holzinger-Swineford (1939) 3-factor CFA
  df <- tibble::as_tibble(janitor::clean_names(lavaan::HolzingerSwineford1939))
  syn <- paste(
    "Visual =~ x1 + x2 + x3",
    "Textual =~ x4 + x5 + x6",
    "Speed =~ x7 + x8 + x9",
    sep = "\n"
  )
  list(name = "Demo: Holzinger-Swineford 1939 (N=301)", df = df, syntax = syn)
}

# --- 2.2 Auto-detect column prefix groups ---
detect_column_groups <- function(col_names) {
  if (is.null(col_names) || length(col_names) == 0) return(list())
  prefixes <- sub("[_.-]*[0-9]+$", "", col_names)
  grp <- split(col_names, prefixes)
  grp[names(grp) != "" & vapply(grp, length, integer(1)) >= 2L]
}

# --- 2.2b Numeric safety helpers ---
# Strip lavaan's S3 column classes: dplyr cannot combine <double> with <lavaan.vector>
plain_df <- function(x) {
  if (is.null(x)) return(x)
  out <- as.data.frame(x)
  for (j in seq_along(out)) {
    v <- out[[j]]
    if (is.numeric(v)) out[[j]] <- as.numeric(v) else if (is.character(v)) out[[j]] <- as.character(v)
  }
  class(out) <- "data.frame"
  out
}

# Factor -> the ORIGINAL numbers (as.numeric() alone returns level positions: 0,1,2 would become 1,2,3)
as_num <- function(x) {
  if (is.factor(x)) {
    v <- suppressWarnings(as.numeric(as.character(x)))
    if (all(is.na(v) == is.na(x))) return(v)
  }
  as.numeric(x)
}

restore_numeric_cols <- function(df, ref, ordinal_vars = character()) {
  if (is.null(df) || is.null(ref)) return(df)
  out <- as.data.frame(df)
  for (col in setdiff(intersect(names(out), names(ref)), ordinal_vars)) {
    if (is.numeric(ref[[col]]) && !is.numeric(out[[col]])) out[[col]] <- as_num(out[[col]])
  }
  tibble::as_tibble(out)
}

# Row-identifier columns carry no information and must not be imputation predictors
find_id_like_cols <- function(df) {
  if (nrow(df) < 10L) return(character())
  names(df)[vapply(names(df), function(nm) {
    v <- df[[nm]]; ob <- v[!is.na(v)]
    if (length(ob) == 0L || anyDuplicated(ob) > 0L) return(FALSE)
    is.character(v) || is.factor(v) ||
      (grepl("(^|_)(id|no|number|respondent|index)($|_)", nm) && is.numeric(v) && all(ob == round(ob)))
  }, logical(1))]
}

# stats::vcov() does not dispatch on lavaan's S4 objects, so ask each class directly
get_vcov_plain <- function(fit) {
  V <- tryCatch(if (methods::is(fit, "lavaan.mi")) stats4::vcov(fit) else lavaan::lavInspect(fit, "vcov"),
                error = function(e) NULL)
  if (is.null(V)) return(NULL)
  matrix(as.numeric(V), nrow = nrow(V), dimnames = dimnames(V))
}

# Scale-free positive-definiteness check: smallest eigenvalue of the correlation matrix
min_cor_eig <- function(df_num, use = "pairwise.complete.obs") {
  S <- stats::cov(df_num, use = use)
  d <- sqrt(diag(S))
  if (any(!is.finite(d) | d <= 0)) return(NA_real_)
  R <- S / outer(d, d)
  if (any(!is.finite(R))) return(NA_real_)
  min(eigen(R, symmetric = TRUE, only.values = TRUE)$values)
}

# Power of the test of close fit (MacCallum, Browne & Sugawara, 1996)
rmsea_close_fit_power <- function(N, df, rmsea0 = 0.05, rmsea_a = 0.08, alpha = 0.05) {
  if (!is.finite(N) || !is.finite(df) || df < 1 || N < 2) return(NA_real_)
  crit <- stats::qchisq(1 - alpha, df, ncp = (N - 1) * df * rmsea0^2)
  stats::pchisq(crit, df, ncp = (N - 1) * df * rmsea_a^2, lower.tail = FALSE)
}

# Improper solutions that variance/loading checks alone miss
flag_improper_solution <- function(std_sol, fit = NULL) {
  out <- std_sol[std_sol$op == "~~" & std_sol$lhs != std_sol$rhs & is.finite(std_sol$est.std) & abs(std_sol$est.std) > 1, , drop = FALSE]
  if (nrow(out) > 0L) out$Flag <- "IMPROPER (|correlation| > 1)"
  if (!is.null(fit) && methods::is(fit, "lavaan")) {
    for (what in c("cov.lv", "theta")) {
      M <- tryCatch(lavaan::lavInspect(fit, what), error = function(e) NULL)
      if (is.matrix(M) && nrow(M) > 0L) {
        mn <- min(eigen(unclass(M), symmetric = TRUE, only.values = TRUE)$values)
        if (is.finite(mn) && mn < -1e-8) {
          out <- dplyr::bind_rows(out, data.frame(lhs = what, op = "eigen", rhs = what, Flag = sprintf("NON-POSITIVE-DEFINITE (min eigenvalue %.4g)", mn)))
        }
      }
    }
  }
  out
}

# lavaan < 0.7 paired with lavaan.mi 0.1-1 returns an EMPTY vector unless the newer argument name is given
mi_fit_measures <- function(fit) {
  fm <- lavaan.mi::fitMeasures(fit)
  if (length(fm) == 0L) fm <- lavaan.mi::fitMeasures(fit, fit_measures = "all")
  if (length(fm) == 0L) stop("No pooled fit measures returned. Update both packages: install.packages(c('lavaan', 'lavaan.mi')), then restart R.")
  fm
}

# lavaan's parameter-table df ignores equality constraints, so add the independent constraints back
model_df <- function(fit_skel) {
  neq <- if (isTRUE(fit_skel@Model@eq.constraints)) nrow(fit_skel@Model@eq.constraints.K) - ncol(fit_skel@Model@eq.constraints.K) else 0L
  as.integer(lavaan::lav_partable_df(lavaan::parTable(fit_skel)) + neq)
}

# lavResiduals.mi() errors on some pooled mean-structure models (e.g. growth); fall back to pooled moments
mi_residuals <- function(fit) {
  Sigma <- unclass(fitted(fit)$cov)
  S <- Reduce("+", lapply(fit@SampleStatsList, function(x) unclass(x$cov))) / length(fit@SampleStatsList)
  if (!identical(dim(S), dim(Sigma))) stop("Pooled sample and implied covariance matrices do not match.")
  dimnames(S) <- dimnames(Sigma)
  raw <- tryCatch(lavaan.mi::lavResiduals.mi(fit, type = "raw")$cov, error = function(e) S - Sigma)
  cor <- tryCatch(lavaan.mi::lavResiduals.mi(fit, type = "cor")$cov, error = function(e) stats::cov2cor(S) - stats::cov2cor(Sigma))
  list(S = S, Sigma = Sigma, raw = raw, cor = cor)
}

check_ordinal_estimator <- function(estimator, ord_use) {
  if (length(ord_use) > 0L && estimator %in% c("ML", "MLR", "MLM")) {
    stop(sprintf("%s cannot fit ordered-categorical items. Select WLSMV (recommended), DWLS or ULS, or unmark the ordinal items.", estimator))
  }
  invisible(TRUE)
}

split_weights <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[1]) || !nzchar(trimws(x[1]))) return(character(0))
  w <- trimws(strsplit(paste0(x[1], ",."), ",")[[1]])
  w[-length(w)]
}

# --- 2.3 HITL Imputation Engine Primitives (MICE + Little's MCAR) ---
calc_mode <- function(x) {
  clean_x <- stats::na.omit(x)
  if (length(clean_x) == 0) return(NA)
  tbl <- table(clean_x)
  mod_val <- names(tbl)[which.max(tbl)]
  if (is.numeric(x)) return(as.numeric(mod_val))
  if (is.factor(x))  return(factor(mod_val, levels = levels(x)))
  mod_val
}

mice.impute.mode <- function(y, ry, x, ...) rep(calc_mode(y[ry]), sum(!ry))

mice.impute.polyreg_num <- function(y, ry, x, ...) {
  y_fac <- as.factor(y)
  imp_fac <- mice::mice.impute.polyreg(y_fac, ry, x, ...)
  if (is.numeric(y)) {
    res_num <- suppressWarnings(as.numeric(as.character(imp_fac)))
    if (any(is.na(res_num) & !is.na(imp_fac))) return(as.numeric(imp_fac))
    return(res_num)
  }
  imp_fac
}

recommend_imputation_algorithm <- function(vec, is_ordinal = FALSE) {
  if (is.null(vec) || all(!is.na(vec))) return("none")
  if (isTRUE(is_ordinal) || is.ordered(vec)) {
    u_len <- length(unique(stats::na.omit(vec)))
    if (u_len == 2L) return("logreg")
    if (is.ordered(vec)) return("polr")
    return("pmm")
  }
  if (is.numeric(vec)) {
    if (length(unique(stats::na.omit(vec))) == 2L) return("logreg")
    clean_v <- stats::na.omit(vec)
    # Discrete scales: "norm" would invent impossible values (e.g. 5.4 on a 1-5 item)
    if (length(unique(clean_v)) <= 10L) return("pmm")
    skew <- tryCatch({
      sk <- calc_skew(clean_v)
      if (is.finite(sk)) sk else 0
    }, error = function(e) 0)
    if (abs(skew) > 1.0) return("pmm") else return("norm")
  } else if (is.factor(vec) || is.character(vec)) {
    if (length(unique(stats::na.omit(vec))) == 2L) return("logreg") else return("polyreg")
  }
  "pmm"
}

build_imputation_plan <- function(df, ordinal_vars = character()) {
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
  ord_set <- intersect(ordinal_vars, names(df))
  purrr::map_dfr(names(df), function(col) {
    v <- df[[col]]; n_miss <- sum(is.na(v))
    is_ord <- col %in% ord_set || is.ordered(v)
    rec <- recommend_imputation_algorithm(v, is_ordinal = is_ord)
    rationale <- dplyr::case_when(
      n_miss == 0       ~ "No missing values.",
      is_ord && rec == "polr"   ~ "Marked ordinal (ordered factor) -> Proportional odds (polr).",
      is_ord && rec == "pmm"    ~ "Marked ordinal (numeric/Likert) -> PMM (never norm).",
      is_ord && rec == "logreg" ~ "Marked ordinal binary -> Logistic regression (logreg).",
      rec == "pmm"      ~ "Skewed (|skew| > 1.0) or discrete (<= 10 values) numeric -> PMM.",
      rec == "norm"     ~ "Symmetric numeric -> Bayesian linear regression.",
      rec == "logreg"   ~ "Binary variable -> Logistic regression.",
      rec == "polr"     ~ "Ordered factor -> Proportional odds.",
      rec == "polyreg"  ~ "Multiclass factor -> Polytomous regression.",
      TRUE              ~ "Fallback -> PMM."
    )
    tibble::tibble(Variable = col, Type = paste(class(v), collapse = "/"),
                   Ordinal_Flag = ifelse(is_ord, "YES", "NO"),
                   N_Missing = n_miss,
                   Pct_Missing = round(mean(is.na(v)) * 100, 2),
                   Recommended_Method = rec, Rationale = rationale)
  })
}

run_littles_mcar_fast <- function(df, max_full_rows = 5000L, max_full_cols = 15L) {
  empty_out <- function(msg, scope = "N/A") {
    tibble::tibble(Statistic = NA_real_, df = NA_real_, p_value = NA_real_,
                   Rows_Used = 0L, Cols_Used = 0L, Scope = scope, Interpretation = msg)
  }
  if (is.null(df) || nrow(df) == 0) return(empty_out("No dataset loaded."))
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num_cols) < 2L) return(empty_out("Need at least 2 numeric columns."))
  num_df <- df[, num_cols, drop = FALSE]
  if (sum(is.na(num_df)) == 0L) return(empty_out("No missing values in numeric columns.", sprintf("FULL (%d rows x %d numeric cols)", nrow(num_df), length(num_cols))))

  n_orig <- nrow(num_df)
  p_orig <- length(num_cols)
  sub_df <- num_df
  sampled_notes <- character()

  if (p_orig > max_full_cols) {
    miss_cnt <- vapply(num_df, function(x) sum(is.na(x)), integer(1))
    with_miss <- names(sort(miss_cnt[miss_cnt > 0L], decreasing = TRUE))
    pick_cols <- unique(c(with_miss, num_cols))[seq_len(max_full_cols)]
    sub_df <- sub_df[, pick_cols, drop = FALSE]
    sampled_notes <- c(sampled_notes, sprintf("%d/%d numeric cols (%s)", length(pick_cols), p_orig, paste(pick_cols, collapse = ", ")))
  } else {
    pick_cols <- num_cols
  }

  if (n_orig > max_full_rows) {
    set.seed(123L)
    idx <- sort(sample.int(n_orig, max_full_rows))
    sub_df <- sub_df[idx, , drop = FALSE]
    sampled_notes <- c(sampled_notes, sprintf("%d/%d rows (seed=123)", max_full_rows, n_orig))
  }

  scope_txt <- if (length(sampled_notes) == 0L) {
    sprintf("FULL: all %d rows x %d numeric cols", nrow(sub_df), ncol(sub_df))
  } else {
    sprintf("SAMPLED: %s", paste(sampled_notes, collapse = "; "))
  }

  tryCatch({
    res <- naniar::mcar_test(sub_df); pv <- res$p.value
    interp <- if (is.na(pv)) "Undetermined" else if (pv > 0.05) "No evidence against MCAR (p > 0.05; does not prove MCAR)" else "Reject MCAR — use FIML or MICE (both assume MAR; MNAR cannot be tested)"
    tibble::tibble(Statistic = round(res$statistic, 4), df = res$df, p_value = signif(pv, 4),
                   Rows_Used = nrow(sub_df), Cols_Used = ncol(sub_df), Scope = scope_txt, Interpretation = interp)
  }, error = function(e) {
    tibble::tibble(Statistic = NA_real_, df = NA_real_, p_value = NA_real_,
                   Rows_Used = nrow(sub_df), Cols_Used = ncol(sub_df), Scope = scope_txt,
                   Interpretation = paste("MCAR skipped:", conditionMessage(e)))
  })
}

generate_imputation_profile <- function(df_orig, df_imp) {
  if (is.null(df_orig) || is.null(df_imp)) return(tibble::tibble())
  imps <- if (is.data.frame(df_imp)) list(df_imp) else df_imp
  num_cols <- intersect(names(df_orig)[vapply(df_orig, is.numeric, logical(1))], names(imps[[1L]]))
  if (length(num_cols) == 0) return(tibble::tibble())
  purrr::map_dfr(num_cols, function(col) {
    vo <- df_orig[[col]]
    vals <- lapply(imps, function(d) as_num(d[[col]]))
    # Rubin: statistic per completed dataset, then pool. (Averaging imputed cells first shrinks the SD.)
    tibble::tibble(Variable = col, Missing_Before = sum(is.na(vo)), Missing_After = max(vapply(vals, function(v) sum(is.na(v)), integer(1))),
                   Obs_Mean = round(mean(vo, na.rm = TRUE), 3), Imp_Mean = round(mean(vapply(vals, mean, numeric(1), na.rm = TRUE)), 3),
                   Obs_SD = round(stats::sd(vo, na.rm = TRUE), 3), Imp_SD = round(sqrt(mean(vapply(vals, stats::var, numeric(1), na.rm = TRUE))), 3),
                   Obs_Median = round(stats::median(vo, na.rm = TRUE), 3), Imp_Median = round(stats::median(unlist(vals), na.rm = TRUE), 3))
  })
}

coerce_ordinal_cols <- function(df, ordinal_vars = character()) {
  if (is.null(df) || length(ordinal_vars) == 0L) return(df)
  out <- as.data.frame(df)
  ord_set <- intersect(ordinal_vars, names(out))
  for (col in ord_set) {
    v <- out[[col]]
    if (is.ordered(v)) next
    if (is.character(v)) stop(sprintf("'%s' is text. Recode the answers to numbers (e.g. 1-5) before marking it ordinal.", col))
    if (is.numeric(v) || is.integer(v)) {
      lvls <- sort(unique(stats::na.omit(v)))
      out[[col]] <- ordered(v, levels = lvls)
    } else {
      out[[col]] <- ordered(v)
    }
  }
  tibble::as_tibble(out)
}

run_hitl_mice_engine <- function(df, m = 5L, maxit = 5L, seed = 20261226L, ordinal_vars = character(), ord_mice_method = "polr") {
  ord_set <- intersect(ordinal_vars, names(df))
  plan_tbl <- build_imputation_plan(df, ordinal_vars = ord_set)
  if (sum(plan_tbl$N_Missing) == 0L) {
    df_out <- if (length(ord_set) > 0L) coerce_ordinal_cols(df, ord_set) else df
    return(list(completed = df_out, imp_list = list(as.data.frame(df_out)), imp_obj = NULL,
                methods_used = stats::setNames(rep("", ncol(df)), names(df)),
                ordinal_vars = ord_set, plan = plan_tbl,
                profile = generate_imputation_profile(df, df_out), used_mice = FALSE,
                m = 0L, maxit = as.integer(maxit), seed = as.integer(seed),
                note = "Dataset already has zero missing values."))
  }
  work_df <- as.data.frame(df)
  if (length(ord_set) > 0L && identical(ord_mice_method, "polr")) {
    work_df <- as.data.frame(coerce_ordinal_cols(work_df, ord_set))
  }
  meth <- mice::make.method(work_df)
  for (i in seq_len(nrow(plan_tbl))) {
    col <- plan_tbl$Variable[i]
    n_miss <- plan_tbl$N_Missing[i]
    if (n_miss == 0L) {
      meth[col] <- ""
      next
    }
    if (col %in% ord_set) {
      u_len <- length(unique(stats::na.omit(work_df[[col]])))
      if (u_len == 2L) {
        if (!is.factor(work_df[[col]])) work_df[[col]] <- as.factor(work_df[[col]])
        meth[col] <- "logreg"
      } else if (identical(ord_mice_method, "polr")) {
        if (!is.ordered(work_df[[col]])) work_df[[col]] <- ordered(work_df[[col]], levels = sort(unique(stats::na.omit(work_df[[col]]))))
        meth[col] <- "polr"
      } else {
        # Numeric PMM fallback for ordinal items (never norm)
        if (!is.numeric(work_df[[col]])) work_df[[col]] <- as.numeric(work_df[[col]])
        meth[col] <- "pmm"
      }
      next
    }
    rec <- plan_tbl$Recommended_Method[i]
    meth[col] <- if (rec == "none") "" else rec
    if (is.character(work_df[[col]])) work_df[[col]] <- as.factor(work_df[[col]])
    if (is.numeric(work_df[[col]]) && meth[col] == "logreg") work_df[[col]] <- as.factor(work_df[[col]])
  }
  m_int <- max(2L, as.integer(m))   # pooling needs at least two imputations
  id_cols <- find_id_like_cols(work_df)
  pred <- mice::make.predictorMatrix(work_df)
  if (length(id_cols) > 0L) { meth[id_cols] <- ""; pred[, id_cols] <- 0 }
  imp_obj <- mice::mice(data = work_df, m = m_int, maxit = as.integer(maxit), method = meth, predictorMatrix = pred, seed = as.integer(seed), printFlag = FALSE)
  imp_list <- lapply(seq_len(m_int), function(k) {
    comp_k <- mice::complete(imp_obj, action = k)
    for (col in names(df)) {
      if (col %in% ord_set) {
        lvls <- sort(unique(stats::na.omit(work_df[[col]])))
        if (is.ordered(comp_k[[col]])) {
          next
        } else if (is.numeric(comp_k[[col]])) {
          comp_k[[col]] <- ordered(comp_k[[col]], levels = sort(unique(c(lvls, comp_k[[col]]))))
        } else {
          comp_k[[col]] <- ordered(comp_k[[col]])
        }
      } else if (is.numeric(df[[col]]) && !is.numeric(comp_k[[col]])) {
        comp_k[[col]] <- suppressWarnings(as.numeric(as.character(comp_k[[col]])))
      }
    }
    as.data.frame(comp_k)
  })
  comp_tbl <- tibble::as_tibble(imp_list[[1L]])
  list(completed = comp_tbl, imp_list = imp_list, imp_obj = imp_obj,
       methods_used = meth, ordinal_vars = ord_set, plan = plan_tbl,
       profile = generate_imputation_profile(df, imp_list),
       used_mice = TRUE, m = m_int, maxit = as.integer(maxit), seed = as.integer(seed),
       note = paste0(sprintf("MICE complete: %d imputed datasets retained for lavaan.mi pooling (maxit=%d, seed=%d%s).",
                             m_int, as.integer(maxit), as.integer(seed),
                             if (length(ord_set) > 0L) sprintf(", %d ordinal via %s", length(ord_set), ord_mice_method) else ""),
                     if (length(id_cols) > 0L) sprintf(" ID-like columns excluded as predictors: %s.", paste(id_cols, collapse = ", ")) else "",
                     if (!is.null(imp_obj$loggedEvents)) sprintf(" %d mice logged event(s): check for constant or collinear columns.", nrow(imp_obj$loggedEvents)) else ""))
}

# --- 2.4 Normality, Outliers & Reliability/Validity (CR / AVE / HTMT) ---
calc_skew <- function(x) {
  x <- x[is.finite(x)]; n <- length(x); if (n < 3) return(NA_real_)
  d <- x - mean(x); m2 <- mean(d^2); if (!is.finite(m2) || m2 <= 0) return(NA_real_)
  mean(d^3) / m2^1.5 * sqrt(n * (n - 1)) / (n - 2)
}

calc_excess_kurt <- function(x) {
  x <- x[is.finite(x)]; n <- length(x); if (n < 4) return(NA_real_)
  d <- x - mean(x); m2 <- mean(d^2); if (!is.finite(m2) || m2 <= 0) return(NA_real_)
  g2 <- mean(d^4) / m2^2 - 3
  ((n - 1) / ((n - 2) * (n - 3))) * ((n + 1) * g2 + 6)
}

compute_mardia_guarded <- function(df_num) {
  mat <- as.matrix(df_num); mat <- mat[stats::complete.cases(mat), , drop = FALSE]
  n <- nrow(mat); p <- ncol(mat)
  empty_res <- tibble::tibble(Metric = c("Mardia Skewness (b1,p)", "Mardia Kurtosis (b2,p)"),
                              Statistic = c(NA_real_, NA_real_), Test_Value = c(NA_real_, NA_real_),
                              Test_Type = c("Chi-sq", "z"), df = c(NA_real_, NA_real_),
                              p_value = c(NA_real_, NA_real_), Status = c("UNAVAILABLE", "UNAVAILABLE"),
                              Note = c("Insufficient data", "Insufficient data"))
  if (p < 2 || n < max(10L, p + 3L)) { empty_res$Note <- sprintf("Need p>=2, n>=max(10,p+3); got n=%d, p=%d", n, p); return(empty_res) }
  S <- stats::cov(mat) * ((n - 1) / n)
  ev <- eigen(S, symmetric = TRUE, only.values = TRUE)$values
  if (any(!is.finite(ev)) || min(ev) <= 1e-10) { empty_res$Note <- "Singular S; Mardia guarded."; empty_res$Status <- "GUARDED_SINGULAR"; return(empty_res) }
  S_inv <- tryCatch(solve(S), error = function(e) NULL)
  if (is.null(S_inv)) { empty_res$Note <- "Inversion failed."; empty_res$Status <- "GUARDED_SINGULAR"; return(empty_res) }
  centered <- scale(mat, center = TRUE, scale = FALSE)
  if (n <= 2000L) {
    G <- centered %*% S_inv %*% t(centered)
    b1p <- sum(G^3) / (n^2)
    b2p <- sum(diag(G)^2) / n
  } else {
    # Exact row-block chunking avoids O(N^2) memory blowup on large samples
    M_s <- centered %*% S_inv
    d2_vec <- rowSums(M_s * centered)
    b2p <- sum(d2_vec^2) / n
    ct <- t(centered)
    block_sz <- 400L
    b1_acc <- 0.0
    for (start_i in seq.int(1L, n, by = block_sz)) {
      end_i <- min(n, start_i + block_sz - 1L)
      G_blk <- M_s[start_i:end_i, , drop = FALSE] %*% ct
      b1_acc <- b1_acc + sum(G_blk^3)
    }
    b1p <- b1_acc / (n^2)
  }
  chi_skew <- if (n < 20) ((p + 1) * (n + 1) * (n + 3)) / (6 * ((n + 1) * (p + 1) - 6)) * b1p else (n / 6) * b1p
  df_skew <- p * (p + 1) * (p + 2) / 6
  p_skew <- stats::pchisq(chi_skew, df = df_skew, lower.tail = FALSE)
  z_kurt <- (b2p - p * (p + 2)) / sqrt(8 * p * (p + 2) / n)
  p_kurt <- 2 * stats::pnorm(abs(z_kurt), lower.tail = FALSE)
  tibble::tibble(Metric = c("Mardia Skewness (b1,p)", "Mardia Kurtosis (b2,p)"),
                 Statistic = round(c(b1p, b2p), 4), Test_Value = round(c(chi_skew, z_kurt), 4),
                 Test_Type = c("Chi-sq", "z"), df = c(df_skew, NA_real_), p_value = signif(c(p_skew, p_kurt), 4),
                 Status = c(ifelse(p_skew < 0.05, "NON-NORMAL", "PASS"), ifelse(p_kurt < 0.05, "NON-NORMAL", "PASS")),
                 Note = c(ifelse(p_skew < 0.05, "Use MLR/MLM for robust SEs.", "Acceptable."),
                          ifelse(p_kurt < 0.05, "Use MLR/MLM for robust SEs.", "Acceptable.")))
}

compute_mahalanobis_audit <- function(df_num, alpha = 0.001) {
  mat <- as.matrix(df_num); complete_idx <- which(stats::complete.cases(mat))
  mat_cc <- mat[complete_idx, , drop = FALSE]; n_cc <- nrow(mat_cc); p <- ncol(mat_cc)
  if (n_cc < p + 2 || p < 1) {
    return(list(tbl = tibble::tibble(Row_Index = integer(), Mahalanobis_D2 = numeric(), Cutoff_ChiSq = numeric(), p_value = numeric(),
                                     p_Bonf = numeric(), p_FDR = numeric(), Flag = character(), Flag_p05 = character(), Flag_Bonf = character(), Flag_FDR = character()),
                cutoff = NA_real_, n_flagged = 0L, n_p05 = 0L, n_bonf = 0L, n_fdr = 0L, n_complete = n_cc, note = "Insufficient complete cases."))
  }
  S <- stats::cov(mat_cc); ev <- eigen(S, symmetric = TRUE, only.values = TRUE)$values
  reg_note <- "Standard sample covariance used."
  if (any(!is.finite(ev)) || min(ev) <= 1e-10) { S <- S + diag(1e-6, p); reg_note <- "Ridge jitter (1e-6) applied." }
  d2 <- tryCatch(stats::mahalanobis(mat_cc, center = colMeans(mat_cc), cov = S), error = function(e) rep(NA_real_, n_cc))
  cutoff <- stats::qchisq(1 - alpha, df = p); pval <- stats::pchisq(d2, df = p, lower.tail = FALSE)
  p_bonf <- pmin(1, pval * n_cc)
  p_fdr  <- stats::p.adjust(pval, method = "BH")
  tbl <- tibble::tibble(
    Row_Index = complete_idx,
    Mahalanobis_D2 = round(d2, 4),
    Cutoff_ChiSq = round(cutoff, 4),
    p_value = signif(pval, 4),
    p_Bonf = signif(p_bonf, 4),
    p_FDR = signif(p_fdr, 4),
    Flag = ifelse(!is.na(d2) & d2 > cutoff, "OUTLIER", "OK"),
    Flag_p05 = ifelse(!is.na(pval) & pval < 0.05, "FLAG_p<0.05", "OK"),
    Flag_Bonf = ifelse(!is.na(p_bonf) & p_bonf < 0.05, "FLAG_BONF", "OK"),
    Flag_FDR = ifelse(!is.na(p_fdr) & p_fdr < 0.05, "FLAG_FDR", "OK")
  ) %>%
    dplyr::arrange(dplyr::desc(Mahalanobis_D2))
  list(
    tbl = tbl, cutoff = cutoff,
    n_flagged = sum(tbl$Flag == "OUTLIER", na.rm = TRUE),
    n_p05 = sum(tbl$Flag_p05 != "OK", na.rm = TRUE),
    n_bonf = sum(tbl$Flag_Bonf != "OK", na.rm = TRUE),
    n_fdr = sum(tbl$Flag_FDR != "OK", na.rm = TRUE),
    n_complete = n_cc, note = reg_note
  )
}

compute_cronbach_alpha <- function(df_items) {
  if (is.null(df_items) || ncol(df_items) < 2L) return(NA_real_)
  mat <- tryCatch(as.data.frame(lapply(df_items, as_num)), error = function(e) return(NULL))
  if (is.null(mat)) return(NA_real_)
  mat <- mat[stats::complete.cases(mat), , drop = FALSE]
  if (nrow(mat) < 5L) return(NA_real_)
  k <- ncol(mat)
  v_items <- sum(vapply(mat, stats::var, numeric(1)), na.rm = TRUE)
  v_total <- stats::var(rowSums(mat), na.rm = TRUE)
  if (!is.finite(v_total) || v_total <= 0) return(NA_real_)
  round((k / (k - 1)) * (1 - v_items / v_total), 3)
}

compute_fornell_larcker_matrix <- function(cr_ave_df, std_sol) {
  if (is.null(cr_ave_df) || nrow(cr_ave_df) < 2L || is.null(std_sol) || nrow(std_sol) == 0L) return(NULL)
  lvs <- cr_ave_df$Latent_Construct
  lvs <- lvs[is.finite(cr_ave_df$Sqrt_AVE)]
  if (length(lvs) < 2L) return(NULL)
  sqrt_map <- stats::setNames(cr_ave_df$Sqrt_AVE, cr_ave_df$Latent_Construct)
  fl <- matrix(NA_real_, nrow = length(lvs), ncol = length(lvs), dimnames = list(lvs, lvs))
  diag(fl) <- round(unname(sqrt_map[lvs]), 3)
  covs <- std_sol[std_sol$op == "~~" & std_sol$lhs != std_sol$rhs & std_sol$lhs %in% lvs & std_sol$rhs %in% lvs, , drop = FALSE]
  for (k in seq_len(nrow(covs))) {
    a <- covs$lhs[k]; b <- covs$rhs[k]; val <- round(covs$est.std[k], 3)
    if (is.finite(val)) { fl[a, b] <- val; fl[b, a] <- val }
  }
  status <- vapply(seq_along(lvs), function(i) {
    off <- fl[i, -i]; off <- abs(off[is.finite(off)])
    if (length(off) == 0L) return("N/A")
    if (is.finite(fl[i, i]) && fl[i, i] > max(off)) "PASS (Sqrt(AVE) > max |r|)" else "REVIEW (Sqrt(AVE) <= |r|)"
  }, character(1))
  out <- as.data.frame(fl) %>% tibble::rownames_to_column("Construct")
  out$FL_Status <- status
  out
}

interpret_fit_measures <- function(fm_df) {
  if (is.null(fm_df) || nrow(fm_df) == 0L) return(fm_df)
  get_v <- function(m) suppressWarnings(as.numeric(fm_df$Value[fm_df$Metric == m][1L]))
  chisq <- get_v("CHISQ"); df_v <- get_v("DF")
  if (is.finite(chisq) && is.finite(df_v) && df_v > 0 && !("CMIN_DF" %in% fm_df$Metric)) {
    fm_df <- dplyr::bind_rows(
      fm_df,
      tibble::tibble(Metric = "CMIN_DF", Value = round(chisq / df_v, 3), Version = "chisq/df")
    )
  }
  fm_df$Judgment <- vapply(seq_len(nrow(fm_df)), function(i) {
    m <- fm_df$Metric[i]; v <- suppressWarnings(as.numeric(fm_df$Value[i]))
    if (!is.finite(v)) return("N/A")
    switch(m,
      "CFI" = , "TLI" = , "IFI" = , "RNI" = , "NFI" = {
        if (v >= 0.95) "EXCELLENT (>= .95)" else if (v >= 0.90) "ACCEPTABLE (>= .90)" else "POOR (< .90)"
      },
      "GFI" = , "AGFI" = {
        if (v >= 0.90) "ACCEPTABLE (>= .90)" else if (v >= 0.85) "MARGINAL (.85-.90)" else "POOR (< .85)"
      },
      "RMSEA" = {
        if (v <= 0.05) "EXCELLENT (<= .05)" else if (v <= 0.08) "ACCEPTABLE (<= .08)" else if (v <= 0.10) "MARGINAL (.08-.10)" else "POOR (> .10)"
      },
      "SRMR" = {
        if (v <= 0.06) "EXCELLENT (<= .06)" else if (v <= 0.08) "ACCEPTABLE (<= .08)" else if (v <= 0.10) "MARGINAL (.08-.10)" else "POOR (> .10)"
      },
      "CMIN_DF" = {
        if (v <= 2.0) "EXCELLENT (<= 2.0)" else if (v <= 3.0) "ACCEPTABLE (<= 3.0)" else if (v <= 5.0) "MARGINAL (3.0-5.0)" else "POOR (> 5.0)"
      },
      "INFO"
    )
  }, character(1))
  fm_df
}

generate_apa_report <- function(rf) {
  if (is.null(rf) || is.null(rf$fm_df)) return("Fit an SEM model first to generate the APA 7th Edition results narrative.")
  gv <- function(m) suppressWarnings(as.numeric(rf$fm_df$Value[rf$fm_df$Metric == m][1L]))
  chisq <- gv("CHISQ"); df_v <- gv("DF"); pval <- gv("PVALUE")
  cfi <- gv("CFI"); tli <- gv("TLI"); rmsea <- gv("RMSEA")
  rl <- gv("RMSEA.CI.LOWER"); ru <- gv("RMSEA.CI.UPPER"); srmr <- gv("SRMR")
  n_used <- gv("N_USED")
  p_txt <- if (!is.finite(pval)) "p = NA" else if (pval < 0.001) "p < .001" else sprintf("p = %s", sub("^0", "", sprintf("%.3f", pval)))
  fmt3 <- function(x) if (!is.finite(x)) "NA" else sub("^0", "", sprintf("%.3f", x))
  fit_qual <- if (is.finite(cfi) && cfi >= 0.95 && is.finite(rmsea) && rmsea <= 0.06 && is.finite(srmr) && srmr <= 0.08) {
    "good-to-excellent"
  } else if (is.finite(cfi) && cfi >= 0.90 && is.finite(rmsea) && rmsea <= 0.08) {
    "acceptable"
  } else {
    "marginal-to-poor"
  }
  s1 <- sprintf(
    "A structural equation model (N = %s) was estimated using %s %s%s. Global model fit was %s: χ²(%.0f) = %.2f, %s, CFI = %s, TLI = %s, RMSEA = %s (90%% CI [%s, %s]), and SRMR = %s.",
    ifelse(is.finite(n_used), sprintf("%.0f", n_used), "NA"),
    rf$estimator_used, if (isFALSE(rf$any_missing)) "(no missing data on the model variables)" else sprintf("with %s missing-data handling", rf$missing_used),
    ifelse(isTRUE(rf$is_mi_fit), " across multiply imputed datasets", ""),
    fit_qual, df_v, chisq, p_txt, fmt3(cfi), fmt3(tli), fmt3(rmsea), fmt3(rl), fmt3(ru), fmt3(srmr)
  )
  # Measurement model sentence
  s2 <- ""
  if (!is.null(rf$cr_ave_df) && nrow(rf$cr_ave_df) > 0L) {
    valid_cr <- rf$cr_ave_df$CR[is.finite(rf$cr_ave_df$CR)]
    valid_ave <- rf$cr_ave_df$AVE[is.finite(rf$cr_ave_df$AVE)]
    valid_alpha <- if ("Cronbach_Alpha" %in% names(rf$cr_ave_df)) rf$cr_ave_df$Cronbach_Alpha[is.finite(rf$cr_ave_df$Cronbach_Alpha)] else numeric()
    if (length(valid_cr) > 0L && length(valid_ave) > 0L) {
      a_part <- if (length(valid_alpha) > 0L) sprintf("Cronbach's α ranged from %s to %s, ", fmt3(min(valid_alpha)), fmt3(max(valid_alpha))) else ""
      s2 <- sprintf("In the measurement model, %scomposite reliability (CR) ranged from %s to %s, and average variance extracted (AVE) ranged from %s to %s.",
                    a_part, fmt3(min(valid_cr)), fmt3(max(valid_cr)), fmt3(min(valid_ave)), fmt3(max(valid_ave)))
    }
  }
  # Structural paths sentence
  s3 <- ""
  if (!is.null(rf$std_sol) && nrow(rf$std_sol) > 0L) {
    regs <- rf$std_sol[rf$std_sol$op == "~", , drop = FALSE]
    if (nrow(regs) > 0L) {
      sig_regs <- regs[is.finite(regs$pvalue) & regs$pvalue < 0.05, , drop = FALSE]
      parts <- vapply(seq_len(min(nrow(regs), 8L)), function(i) {
        pv <- regs$pvalue[i]
        pt <- if (!is.finite(pv)) "p = NA" else if (pv < 0.001) "p < .001" else sprintf("p = %s", sub("^0", "", sprintf("%.3f", pv)))
        sprintf("%s → %s (β = %.3f, %s)", regs$rhs[i], regs$lhs[i], regs$est.std[i], pt)
      }, character(1))
      s3 <- sprintf("In the structural model (%d of %d direct paths statistically significant at α = .05), estimated standardized paths were: %s.",
                    nrow(sig_regs), nrow(regs), paste(parts, collapse = "; "))
    }
  }
  # Mediation sentence
  s4 <- ""
  if (!is.null(rf$med_df) && nrow(rf$med_df) > 0L) {
    sig_m <- rf$med_df[grepl("^YES", rf$med_df$Significant), , drop = FALSE]
    m_parts <- vapply(seq_len(min(nrow(rf$med_df), 5L)), function(i) {
      m <- rf$med_df[i, ]
      sprintf("%s (b_ind = %.3f, β_ind = %.3f, 95%% CI [%.3f, %.3f])", m$Chain, m$Indirect_Unstd, m$Indirect_Std, m$CI_Lower_95, m$CI_Upper_95)
    }, character(1))
    s4 <- sprintf("Indirect-effect analysis identified %d of %d significant mediation path(s): %s.",
                  nrow(sig_m), nrow(rf$med_df), paste(m_parts, collapse = "; "))
  }
  # Heywood / Caution sentence
  s5 <- if (isTRUE(rf$heywood$has_heywood)) {
    "Caution: Improper estimates or Heywood cases were detected and must be resolved before substantive interpretation."
  } else {
    "No Heywood cases or improper standardized estimates were detected."
  }
  paste(Filter(nzchar, c(s1, s2, s3, s4, s5)), collapse = "\n\n")
}

compute_cr_ave <- function(std_load_df, std_sol = NULL, ordinal_vars = character(), data_df = NULL) {
  if (is.null(std_load_df) || nrow(std_load_df) == 0) return(tibble::tibble())
  err_var_tbl <- if (!is.null(std_sol) && all(c("op", "lhs", "rhs", "est.std") %in% names(std_sol))) {
    std_sol %>% dplyr::filter(.data$op == "~~", .data$lhs == .data$rhs)
  } else NULL
  err_cov_tbl <- if (!is.null(std_sol) && all(c("op", "lhs", "rhs", "est.std") %in% names(std_sol))) {
    std_sol %>% dplyr::filter(.data$op == "~~", .data$lhs != .data$rhs)
  } else NULL

  lvs <- unique(std_load_df$lhs)
  purrr::map_dfr(lvs, function(lv) {
    sub_df <- std_load_df[std_load_df$lhs == lv, , drop = FALSE]
    inds <- sub_df$rhs
    lams <- sub_df$est.std
    n_items <- length(lams)
    has_heywood_load <- any(!is.finite(lams) | abs(lams) > 1.0, na.rm = TRUE)
    mixed_signs <- any(lams > 0, na.rm = TRUE) && any(lams < 0, na.rm = TRUE)

    # Exact standardized error variances (theta_ii) with 1 - lambda^2 fallback
    thetas <- vapply(seq_along(inds), function(i) {
      if (!is.null(err_var_tbl)) {
        ev <- err_var_tbl$est.std[err_var_tbl$lhs == inds[i]]
        if (length(ev) > 0L && is.finite(ev[1])) return(ev[1])
      }
      1 - lams[i]^2
    }, numeric(1))

    # Exact correlated error residuals (2 * sum_{i<j} theta_ij) within the same construct
    cov_sum <- 0.0
    n_corr_err <- 0L
    if (!is.null(err_cov_tbl) && nrow(err_cov_tbl) > 0L && length(inds) >= 2L) {
      in_pair <- (err_cov_tbl$lhs %in% inds) & (err_cov_tbl$rhs %in% inds)
      sub_cov <- err_cov_tbl[in_pair, , drop = FALSE]
      if (nrow(sub_cov) > 0L) {
        # Deduplicate symmetric pairs (a,b) vs (b,a)
        pair_keys <- vapply(seq_len(nrow(sub_cov)), function(k) {
          paste(sort(c(sub_cov$lhs[k], sub_cov$rhs[k])), collapse = "||")
        }, character(1))
        sub_cov <- sub_cov[!duplicated(pair_keys), , drop = FALSE]
        # std.all of a residual covariance is the residual CORRELATION; rescale to the standardized-item metric
        th <- stats::setNames(pmax(thetas, 0), inds)
        cov_std <- sub_cov$est.std * sqrt(th[sub_cov$lhs] * th[sub_cov$rhs])
        valid_c <- unname(cov_std[is.finite(cov_std)])
        cov_sum <- 2.0 * sum(valid_c)
        n_corr_err <- length(valid_c)
      }
    }

    # Mathematical definitions (standardized-item metric):
    #   - Note on lavaan std.all: for endogenous observed residual covariances (~~),
    #     est.std is the residual correlation r_{e_i,e_j}; multiplying by sqrt(theta_ii * theta_jj)
    #     recovers the standardized-item residual covariance theta*_ij.
    #   - CR (Joreskog / Fornell-Larcker): assumes uncorrelated errors:
    #       CR = (sum lambda_i)^2 / ((sum lambda_i)^2 + sum theta_ii)
    #   - McDonald_Omega / CR_Adj_CorrErr (Bollen 1980 / Raykov 2001): adjusts for
    #     within-construct correlated errors:
    #       Omega = (sum lambda_i)^2 / ((sum lambda_i)^2 + sum theta_ii + 2 * sum_{i<j} theta*_ij)
    #   - AVE (Fornell-Larcker 1981): assumes uncorrelated errors:
    #       AVE = sum(lambda_i^2) / (sum(lambda_i^2) + sum theta_ii)
    #     When Correlated_Errors_N > 0, Convergent_Validity flags that AVE ignores off-diagonal theta*_ij.
    has_neg_theta <- any(!is.finite(thetas) | thetas < 0, na.rm = TRUE)
    cr_num <- sum(lams, na.rm = TRUE)^2
    cr_err_unadj <- sum(thetas, na.rm = TRUE)
    cr_err_adj   <- cr_err_unadj + cov_sum
    cr_val <- if (n_items < 2L || has_heywood_load || has_neg_theta || !is.finite(cr_num + cr_err_unadj) || (cr_num + cr_err_unadj) <= 0) {
      NA_real_
    } else {
      round(cr_num / (cr_num + cr_err_unadj), 3)
    }
    omega_val <- if (n_items < 2L || has_heywood_load || has_neg_theta || !is.finite(cr_num + cr_err_adj) || (cr_num + cr_err_adj) <= 0) {
      NA_real_
    } else {
      round(cr_num / (cr_num + cr_err_adj), 3)
    }
    ave_den <- sum(lams^2, na.rm = TRUE) + sum(thetas, na.rm = TRUE)
    ave_val <- if (n_items < 2L || has_heywood_load || has_neg_theta || !is.finite(ave_den) || ave_den <= 0) {
      NA_real_
    } else {
      round(sum(lams^2, na.rm = TRUE) / ave_den, 3)
    }
    sqrt_ave <- if (is.na(ave_val) || ave_val < 0) NA_real_ else round(sqrt(ave_val), 3)

    rel_status <- dplyr::case_when(
      n_items < 2L     ~ "N/A (single indicator)",
      has_heywood_load ~ "INVALID (Heywood |std| > 1)",
      has_neg_theta    ~ "INVALID (Negative residual variance)",
      mixed_signs      ~ "REVIEW (Mixed loading signs)",
      !is.na(omega_val) & omega_val >= 0.70 ~ if (n_corr_err > 0L) "PASS (>= 0.70, Omega adj. corr. err.)" else "PASS (>= 0.70)",
      TRUE             ~ "LOW (< 0.70)"
    )
    conv_status <- dplyr::case_when(
      n_items < 2L     ~ "N/A (single indicator)",
      has_heywood_load ~ "INVALID (Heywood |std| > 1)",
      has_neg_theta    ~ "INVALID (Negative residual variance)",
      !is.na(ave_val) & ave_val >= 0.50 ~ if (n_corr_err > 0L) "PASS (>= 0.50; note: unadj. corr. err.)" else "PASS (>= 0.50)",
      TRUE             ~ if (n_corr_err > 0L) "LOW (< 0.50; note: unadj. corr. err.)" else "LOW (< 0.50)"
    )
    alpha_val <- if (!is.null(data_df) && all(inds %in% names(data_df)) && n_items >= 2L) {
      compute_cronbach_alpha(data_df[, inds, drop = FALSE])
    } else NA_real_
    tibble::tibble(
      Latent_Construct = lv,
      N_Items = n_items,
      Correlated_Errors_N = n_corr_err,
      Cronbach_Alpha = alpha_val,
      McDonald_Omega = omega_val,
      CR = cr_val,
      CR_Adj_CorrErr = omega_val,
      AVE = ave_val,
      Sqrt_AVE = sqrt_ave,
      Reliability = rel_status,
      Convergent_Validity = conv_status,
      Metric_Basis = if (any(inds %in% ordinal_vars)) "Latent-response (ordinal; not observed-score reliability)" else "Observed variables"
    )
  })
}

compute_htmt_matrix <- function(latent_tbl, df_proc, ordinal_vars = character(), round_digits = 3L) {
  if (is.null(latent_tbl) || nrow(latent_tbl) < 2 || is.null(df_proc)) return(NULL)
  lvs <- latent_tbl$latent
  grp_items <- lapply(seq_len(nrow(latent_tbl)), function(i) {
    inds <- trimws(unlist(strsplit(latent_tbl$indicators[i], ",")))
    intersect(inds[nzchar(inds)], names(df_proc))
  })
  names(grp_items) <- lvs
  keep <- vapply(grp_items, length, integer(1)) >= 2L
  if (sum(keep) < 2L) return(NULL)
  grp_items <- grp_items[keep]; lvs <- names(grp_items)
  all_inds <- unique(unlist(grp_items))
  ord_present <- intersect(ordinal_vars, all_inds)
  if (length(ord_present) > 0L) {
    cor_df <- as.data.frame(coerce_ordinal_cols(df_proc[, all_inds, drop = FALSE], ord_present))
    R <- tryCatch(
      abs(as.matrix(lavaan::lavCor(cor_df, ordered = ord_present, missing = "pairwise", output = "cor"))),
      error = function(e) {
        num_df <- df_proc[, all_inds, drop = FALSE] %>% dplyr::mutate(dplyr::across(dplyr::everything(), as_num))
        tryCatch(abs(stats::cor(num_df, use = "pairwise.complete.obs")), error = function(e2) NULL)
      }
    )
  } else {
    num_df <- df_proc[, all_inds, drop = FALSE] %>% dplyr::mutate(dplyr::across(dplyr::everything(), as_num))
    R <- tryCatch(abs(stats::cor(num_df, use = "pairwise.complete.obs")), error = function(e) NULL)
  }
  if (is.null(R)) return(NULL)

  htmt <- matrix(NA_real_, nrow = length(lvs), ncol = length(lvs), dimnames = list(lvs, lvs))
  diag(htmt) <- 1.0
  for (i in seq_len(length(lvs) - 1L)) {
    for (j in (i + 1L):length(lvs)) {
      vi <- grp_items[[i]]; vj <- grp_items[[j]]
      het <- mean(R[vi, vj], na.rm = TRUE)
      mi <- mean(R[vi, vi][upper.tri(R[vi, vi])], na.rm = TRUE)
      mj <- mean(R[vj, vj][upper.tri(R[vj, vj])], na.rm = TRUE)
      val <- if (is.finite(mi) && is.finite(mj) && mi > 0 && mj > 0) het / sqrt(mi * mj) else NA_real_
      val_out <- if (!is.null(round_digits)) round(val, as.integer(round_digits)) else val
      htmt[i, j] <- val_out; htmt[j, i] <- val_out
    }
  }
  as.data.frame(htmt) %>% tibble::rownames_to_column("Construct")
}

# --- 2.4b SEM 17 Fit/Residual Integrity, Exogenous Moments & LGCM Plot Helpers ---
status_sheet_df <- function(status, reason, note = "") {
  tibble::tibble(Status = as.character(status), Reason = as.character(reason), Note = as.character(note))
}

run_invariance <- function(syntax, d, group, estimator, allow_listwise = FALSE) {
  d <- d[!is.na(d[[group]]), , drop = FALSE]
  vars <- intersect(lavaan::lavNames(lavaan::lavaanify(syntax, auto = TRUE), "ov"), names(d))
  has_na_inv <- length(vars) > 0L && anyNA(d[, vars, drop = FALSE])
  miss <- if (has_na_inv && estimator %in% c("ML", "MLR")) "fiml" else "listwise"
  if (has_na_inv && identical(miss, "listwise")) {
    n_drop <- sum(!stats::complete.cases(d[, vars, drop = FALSE]))
    if (!isTRUE(allow_listwise)) {
      stop(sprintf("BLOCKED: Invariance under %s uses listwise deletion and would drop %d of %d rows. Check the listwise confirmation box in Tab 2 to proceed.", estimator, n_drop, nrow(d)))
    }
  }
  levels <- list(Configural = "", Metric = "loadings", Scalar = c("loadings", "intercepts"), Strict = c("loadings", "intercepts", "residuals"))
  fits <- list(); rows <- list(); prev <- NULL; broken <- FALSE
  for (nm in names(levels)) {
    f <- tryCatch(lavaan::sem(syntax, data = d, group = group, group.equal = levels[[nm]], estimator = estimator, missing = miss), error = function(e) NULL)
    if (is.null(f) || !lavaan::lavInspect(f, "converged")) { rows[[nm]] <- data.frame(Model = nm, Verdict = "Did not converge"); break }
    m <- lavaan::fitMeasures(f)
    pick <- function(k) { v <- m[paste0(k, c(".robust", ".scaled", ""))]; unname(v[!is.na(v)][1L]) }
    n_obs_f <- tryCatch(as.integer(sum(unlist(lavaan::lavInspect(f, "nobs")))), error = function(e) NA_integer_)
    r <- data.frame(Model = nm, N_Used = n_obs_f, Missing = miss, ChiSq = pick("chisq"), df = pick("df"), CFI = pick("cfi"), RMSEA = pick("rmsea"), SRMR = unname(m["srmr"]),
                    Delta_CFI = NA_real_, Delta_RMSEA = NA_real_, LRT_p = NA_real_, Verdict = "Baseline: judge its own fit")
    if (!is.null(prev)) {
      r$Delta_CFI <- r$CFI - prev$CFI; r$Delta_RMSEA <- r$RMSEA - prev$RMSEA
      r$LRT_p <- tryCatch(lavaan::lavTestLRT(fits[[length(fits)]], f)[["Pr(>Chisq)"]][2L], error = function(e) NA_real_)
      ok <- isTRUE(r$Delta_CFI >= -0.010 && r$Delta_RMSEA <= 0.015)
      r$Verdict <- if (broken) "Not interpretable (earlier step failed)" else if (ok) "Holds" else "Not supported"
      broken <- broken || !ok
    }
    fits[[nm]] <- f; rows[[nm]] <- r; prev <- r
  }
  est <- data.frame()
  if (length(fits)) {
    f <- fits[[1L]]; est <- as.data.frame(lavaan::standardizedSolution(f))
    est <- est[est$op %in% c("=~", "~"), c("group", "lhs", "op", "rhs", "est.std", "se", "pvalue")]
    est$group <- lavaan::lavInspect(f, "group.label")[est$group]
  }
  round_num <- function(x) { i <- vapply(x, is.numeric, logical(1)); x[i] <- lapply(x[i], round, 4); x }
  list(table = round_num(dplyr::bind_rows(rows)), estimates = round_num(est))
}

audit_exogenous_moments <- function(df_raw_in, df_fit_in, exo_vars, pe_df = NULL) {
  if (nrow(df_raw_in) == nrow(df_fit_in)) for (v in intersect(exo_vars, intersect(names(df_raw_in), names(df_fit_in)))) df_fit_in[[v]][is.na(df_raw_in[[v]])] <- NA
  exo_vars <- intersect(unique(exo_vars), intersect(names(df_raw_in), names(df_fit_in)))
  if (length(exo_vars) == 0L) {
    return(tibble::tibble(Check = "Exogenous_Moments", Variable_Pair = "None", Raw_Mean = NA_real_, Fit_Mean = NA_real_,
                          Raw_Min = NA_real_, Raw_Max = NA_real_, Fit_Min = NA_real_, Fit_Max = NA_real_,
                          Raw_SD = NA_real_, Fit_SD = NA_real_, Raw_Cov_Var = NA_real_, Fit_Cov_Var = NA_real_,
                          Model_Est = NA_real_, Status = "N/A", Note = "No observed exogenous predictors."))
  }
  rows <- list()
  for (v in exo_vars) {
    xr <- as_num(df_raw_in[[v]]); xf <- as_num(df_fit_in[[v]])
    mr <- mean(xr, na.rm = TRUE); mf <- mean(xf, na.rm = TRUE)
    sr <- stats::sd(xr, na.rm = TRUE); sf <- stats::sd(xf, na.rm = TRUE)
    vr <- stats::var(xr, na.rm = TRUE); vf <- stats::var(xf, na.rm = TRUE)
    mnr <- suppressWarnings(min(xr, na.rm = TRUE)); mxr <- suppressWarnings(max(xr, na.rm = TRUE))
    mnf <- suppressWarnings(min(xf, na.rm = TRUE)); mxf <- suppressWarnings(max(xf, na.rm = TRUE))
    mod_v <- NA_real_
    if (!is.null(pe_df) && all(c("op", "lhs", "rhs", "est") %in% names(pe_df))) {
      hit <- pe_df[pe_df$op == "~~" & pe_df$lhs == v & pe_df$rhs == v, , drop = FALSE]
      if (nrow(hit) > 0L) mod_v <- as.numeric(hit$est[1L])
    }
    scale_ratio <- if (is.finite(sr) && sr > 0) sf / sr else NA_real_
    drift_pre <- (is.finite(mr) && is.finite(mf) && abs(mf - mr) > 1e-4) ||
                 (is.finite(scale_ratio) && abs(scale_ratio - 1) > 1e-3)
    drift_mod <- is.finite(mod_v) && is.finite(vr) && vr > 0 && abs(mod_v - vr) > max(0.05, 0.25 * vr)
    st <- if (drift_pre) "FAIL (pre-prep rescaling)" else if (drift_mod) "FAIL (model variance drift)" else "PASS"
    nt <- if (drift_pre) sprintf("mean_diff=%.4g, sd_ratio=%.4g", mf - mr, scale_ratio)
          else if (drift_mod) sprintf("model var=%.4f vs sample var=%.4f", mod_v, vr)
          else "Moments match raw data."
    rows[[length(rows) + 1L]] <- tibble::tibble(
      Check = "Exog_Var", Variable_Pair = paste0(v, " ~~ ", v),
      Raw_Mean = round(mr, 4), Fit_Mean = round(mf, 4),
      Raw_Min = round(mnr, 4), Raw_Max = round(mxr, 4),
      Fit_Min = round(mnf, 4), Fit_Max = round(mxf, 4),
      Raw_SD = round(sr, 4), Fit_SD = round(sf, 4),
      Raw_Cov_Var = round(vr, 4), Fit_Cov_Var = round(vf, 4),
      Model_Est = round(mod_v, 4), Status = st, Note = nt
    )
  }
  if (length(exo_vars) >= 2L) {
    for (i in seq_len(length(exo_vars) - 1L)) {
      for (j in (i + 1L):length(exo_vars)) {
        a <- exo_vars[i]; b <- exo_vars[j]
        cr <- stats::cov(as_num(df_raw_in[[a]]), as_num(df_raw_in[[b]]), use = "pairwise.complete.obs")
        cf <- stats::cov(as_num(df_fit_in[[a]]), as_num(df_fit_in[[b]]), use = "pairwise.complete.obs")
        mod_c <- NA_real_
        if (!is.null(pe_df) && all(c("op", "lhs", "rhs", "est") %in% names(pe_df))) {
          hit <- pe_df[pe_df$op == "~~" & ((pe_df$lhs == a & pe_df$rhs == b) | (pe_df$lhs == b & pe_df$rhs == a)), , drop = FALSE]
          if (nrow(hit) > 0L) mod_c <- as.numeric(hit$est[1L])
        }
        drift_pre <- is.finite(cr) && is.finite(cf) && abs(cf - cr) > max(1e-4, 1e-3 * abs(cr))
        drift_mod <- is.finite(mod_c) && is.finite(cr) && abs(mod_c - cr) > max(0.05, 0.25 * max(abs(cr), 0.1))
        st <- if (drift_pre) "FAIL (pre-prep cov drift)" else if (drift_mod) "FAIL (model cov drift)" else "PASS"
        nt <- if (drift_pre) sprintf("cov_diff=%.4g", cf - cr)
              else if (drift_mod) sprintf("model cov=%.4f vs sample cov=%.4f", mod_c, cr)
              else "Covariance matches raw data."
        rows[[length(rows) + 1L]] <- tibble::tibble(
          Check = "Exog_Cov", Variable_Pair = paste0(a, " ~~ ", b),
          Raw_Mean = NA_real_, Fit_Mean = NA_real_,
          Raw_Min = NA_real_, Raw_Max = NA_real_, Fit_Min = NA_real_, Fit_Max = NA_real_,
          Raw_SD = NA_real_, Fit_SD = NA_real_,
          Raw_Cov_Var = round(cr, 4), Fit_Cov_Var = round(cf, 4),
          Model_Est = round(mod_c, 4), Status = st, Note = nt
        )
      }
    }
  }
  dplyr::bind_rows(rows)
}

extract_aligned_residuals <- function(fit, is_mi_fit = FALSE) {
  empty_m <- matrix(numeric(), 0, 0)
  if (isTRUE(is_mi_fit)) {
    mr <- mi_residuals(fit)
    S <- unclass(mr$S); Sigma <- unclass(mr$Sigma)
    common <- intersect(rownames(S), rownames(Sigma))
    if (length(common) > 0L) {
      S <- S[common, common, drop = FALSE]
      Sigma <- Sigma[common, common, drop = FALSE]
      raw <- S - Sigma
    } else {
      raw <- unclass(mr$raw)
    }
    cor_m <- tryCatch(unclass(mr$cor), error = function(e) empty_m)
    if (length(cor_m) == 0L && nrow(S) > 0L && all(diag(S) > 0) && all(diag(Sigma) > 0)) {
      cor_m <- stats::cov2cor(S) - stats::cov2cor(Sigma)
    }
    return(list(S = S, Sigma = Sigma, raw = raw, cor = cor_m, aligned = length(common) > 0L))
  }
  S_raw <- tryCatch(unclass(lavaan::lavInspect(fit, "sampstat")$cov), error = function(e) empty_m)
  Sig_raw <- tryCatch(unclass(lavaan::lavInspect(fit, "implied")$cov), error = function(e) empty_m)
  common <- if (is.matrix(S_raw) && is.matrix(Sig_raw) && !is.null(rownames(S_raw)) && !is.null(rownames(Sig_raw))) {
    intersect(rownames(S_raw), rownames(Sig_raw))
  } else character()
  if (length(common) > 0L) {
    S_al <- S_raw[common, common, drop = FALSE]
    Sig_al <- Sig_raw[common, common, drop = FALSE]
  } else {
    S_al <- S_raw; Sig_al <- Sig_raw
  }
  Res_raw <- tryCatch(unclass(lavaan::lavResiduals(fit, type = "raw")$cov), error = function(e) empty_m)
  if (length(Res_raw) == 0L && is.matrix(S_al) && is.matrix(Sig_al) && identical(dim(S_al), dim(Sig_al))) {
    Res_raw <- S_al - Sig_al
    dimnames(Res_raw) <- dimnames(S_al)
  } else if (length(Res_raw) > 0L && length(common) > 0L && all(common %in% rownames(Res_raw))) {
    Res_raw <- Res_raw[common, common, drop = FALSE]
  }
  Res_cor <- tryCatch(unclass(lavaan::lavResiduals(fit, type = "cor")$cov), error = function(e) {
    tryCatch(unclass(lavaan::lavResiduals(fit, type = "cor.bentler")$cov), error = function(e2) empty_m)
  })
  if (length(Res_cor) == 0L && is.matrix(S_al) && is.matrix(Sig_al) && identical(dim(S_al), dim(Sig_al)) &&
      all(is.finite(diag(S_al)) & diag(S_al) > 0) && all(is.finite(diag(Sig_al)) & diag(Sig_al) > 0)) {
    Res_cor <- stats::cov2cor(S_al) - stats::cov2cor(Sig_al)
    dimnames(Res_cor) <- dimnames(S_al)
  } else if (length(Res_cor) > 0L && length(common) > 0L && all(common %in% rownames(Res_cor))) {
    Res_cor <- Res_cor[common, common, drop = FALSE]
  }
  list(S = S_al, Sigma = Sig_al, raw = Res_raw, cor = Res_cor, aligned = length(common) > 0L && identical(dim(S_al), dim(Sig_al)))
}

compute_fit_matrix_sanity <- function(fit, fm_df, pe_df, std_sol, S_obs, Sigma_hat, Res_mat, Res_cor,
                                      exo_vars = character(), df_raw_in = NULL, is_mi_fit = FALSE) {
  checks <- list()
  add_chk <- function(nm, val, thr, status, detail) {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      Check = nm, Value = as.character(val), Threshold = as.character(thr),
      Status = status, Details = detail
    )
  }
  srmr_v <- fm_df$Value[toupper(fm_df$Metric) == "SRMR"]
  srmr_v <- if (length(srmr_v) > 0L) as.numeric(srmr_v[1L]) else NA_real_
  if (!is.finite(srmr_v)) {
    add_chk("SRMR_Bounds", "NA", "|SRMR| <= 0.25", "WARN", "SRMR unavailable from fitted object.")
  } else if (abs(srmr_v) > 0.25) {
    add_chk("SRMR_Bounds", sprintf("%.4f", srmr_v), "|SRMR| <= 0.25", "FAIL",
            "Severe misfit or matrix/scaling mismatch detected (|SRMR| > 0.25).")
  } else if (abs(srmr_v) > 0.10) {
    add_chk("SRMR_Bounds", sprintf("%.4f", srmr_v), "|SRMR| <= 0.25", "WARN",
            "Elevated SRMR (> 0.10); inspect residual correlations.")
  } else {
    add_chk("SRMR_Bounds", sprintf("%.4f", srmr_v), "|SRMR| <= 0.25", "PASS", "SRMR within plausible range.")
  }
  max_rc <- NA_real_; max_rc_pair <- ""
  if (is.matrix(Res_cor) && nrow(Res_cor) >= 2L && identical(nrow(Res_cor), ncol(Res_cor))) {
    rc_off <- Res_cor; diag(rc_off) <- 0
    if (any(is.finite(rc_off))) {
      idx <- which(abs(rc_off) == max(abs(rc_off), na.rm = TRUE), arr.ind = TRUE)[1L, ]
      max_rc <- rc_off[idx[1L], idx[2L]]
      max_rc_pair <- paste(rownames(rc_off)[idx[1L]], colnames(rc_off)[idx[2L]], sep = " <-> ")
    }
  }
  if (!is.finite(max_rc)) {
    add_chk("Max_Residual_Cor", "NA", "|r_res| <= 0.50", "WARN", "Residual correlation matrix unavailable.")
  } else if (abs(max_rc) > 0.50) {
    add_chk("Max_Residual_Cor", sprintf("%.4f (%s)", max_rc, max_rc_pair), "|r_res| <= 0.50", "FAIL",
            "Large residual correlation (> 0.50); check model specification or scaling.")
  } else if (abs(max_rc) > 0.20) {
    add_chk("Max_Residual_Cor", sprintf("%.4f (%s)", max_rc, max_rc_pair), "|r_res| <= 0.50", "WARN",
            "Moderate residual correlation (> 0.20).")
  } else {
    add_chk("Max_Residual_Cor", sprintf("%.4f (%s)", max_rc, max_rc_pair), "|r_res| <= 0.50", "PASS",
            "Residual correlations well-behaved.")
  }
  max_diag_ratio <- NA_real_; worst_diag_var <- ""; worst_diag_val <- NA_real_
  if (is.matrix(Res_mat) && is.matrix(S_obs) && identical(dim(Res_mat), dim(S_obs)) && nrow(Res_mat) > 0L) {
    d_res <- diag(Res_mat); d_s <- diag(S_obs)
    ok <- is.finite(d_res) & is.finite(d_s) & abs(d_s) > 1e-8
    if (any(ok)) {
      ratios <- abs(d_res[ok]) / abs(d_s[ok])
      wi <- which.max(ratios)
      max_diag_ratio <- ratios[wi]
      worst_diag_var <- names(ratios)[wi]
      worst_diag_val <- d_res[ok][wi]
    }
  }
  if (!is.finite(max_diag_ratio)) {
    add_chk("Diagonal_Residual_Scale", "NA", "|res_ii / S_ii| <= 0.25", "WARN", "Diagonal residuals unavailable.")
  } else if (max_diag_ratio > 0.25) {
    add_chk("Diagonal_Residual_Scale", sprintf("%s: %.4f (ratio %.2f)", worst_diag_var, worst_diag_val, max_diag_ratio),
            "|res_ii / S_ii| <= 0.25", "FAIL",
            "Observed vs model-implied variance mismatch detected (possible pre-prep scaling or slot misalignment).")
  } else {
    add_chk("Diagonal_Residual_Scale", sprintf("%s: %.4f (ratio %.3f)", worst_diag_var, worst_diag_val, max_diag_ratio),
            "|res_ii / S_ii| <= 0.25", "PASS", "Diagonal residuals align with sample variances.")
  }
  aligned_ok <- is.matrix(S_obs) && is.matrix(Sigma_hat) && is.matrix(Res_mat) &&
                identical(dim(S_obs), dim(Sigma_hat)) && identical(dim(S_obs), dim(Res_mat)) &&
                identical(rownames(S_obs), rownames(Sigma_hat)) && identical(rownames(S_obs), rownames(Res_mat))
  add_chk("Matrix_Alignment", ifelse(aligned_ok, "ALIGNED", "MISMATCH"), "identical dims & names",
          ifelse(aligned_ok, "PASS", "FAIL"),
          ifelse(aligned_ok, sprintf("%dx%d matrices aligned by variable name.", nrow(S_obs), ncol(S_obs)),
                 "S, Sigma, or Res_mat row/col names or dimensions differ."))
  pe_ok <- TRUE; pe_note <- "parameterEstimates and standardizedSolution agree on sign."
  if (!is.null(pe_df) && !is.null(std_sol) && all(c("lhs", "op", "rhs", "est") %in% names(pe_df)) &&
      all(c("lhs", "op", "rhs", "est.std") %in% names(std_sol))) {
    pe_m <- merge(pe_df[, c("lhs", "op", "rhs", "est")], std_sol[, c("lhs", "op", "rhs", "est.std")],
                  by = c("lhs", "op", "rhs"), suffixes = c("_pe", "_std"))
    if (nrow(pe_m) > 0L) {
      bad_sign <- pe_m[is.finite(pe_m$est) & is.finite(pe_m$est.std) & abs(pe_m$est) > 1e-4 & abs(pe_m$est.std) > 1e-4 &
                         (sign(pe_m$est) != sign(pe_m$est.std)), , drop = FALSE]
      if (nrow(bad_sign) > 0L) {
        pe_ok <- FALSE
        pe_note <- sprintf("%d parameter(s) flip sign between unstandardized est and std.all.", nrow(bad_sign))
      }
      if ("std.all" %in% names(pe_df)) {
        pe_s <- merge(pe_df[, c("lhs", "op", "rhs", "std.all")], std_sol[, c("lhs", "op", "rhs", "est.std")],
                      by = c("lhs", "op", "rhs"))
        diffs <- abs(pe_s$std.all - pe_s$est.std)
        if (any(is.finite(diffs) & diffs > 1e-3)) {
          pe_ok <- FALSE
          pe_note <- sprintf("Max |pe$std.all - std_sol$est.std| = %.4f", max(diffs, na.rm = TRUE))
        }
      }
    }
  }
  add_chk("PE_vs_Std_Consistency", ifelse(pe_ok, "OK", "MISMATCH"), "sign match & |diff| <= 1e-3",
          ifelse(pe_ok, "PASS", "FAIL"), pe_note)
  if (!is.null(df_raw_in) && length(exo_vars) > 0L && !is.null(pe_df)) {
    ex_chk <- audit_exogenous_moments(df_raw_in, df_raw_in, exo_vars, pe_df = pe_df)
    n_bad_ex <- sum(grepl("^FAIL", ex_chk$Status), na.rm = TRUE)
    add_chk("Exogenous_Variance_Sanity", sprintf("%d flagged", n_bad_ex), "0 drift flags",
            ifelse(n_bad_ex == 0L, "PASS", "FAIL"),
            ifelse(n_bad_ex == 0L, "Model exogenous moments match raw sample.",
                   paste(ex_chk$Variable_Pair[grepl("^FAIL", ex_chk$Status)], collapse = "; ")))
  }
  dplyr::bind_rows(checks)
}

make_lgcm_trajectory_gg <- function(rf, df_raw_in) {
  if (is.null(rf) || !isTRUE(rf$is_lgcm) || is.null(df_raw_in)) {
    return(ggplot2::ggplot() + ggplot2::theme_void() +
             ggplot2::annotate("text", x = 0, y = 0, label = "Growth trajectory plot applies to LGCM models only.", color = "#64748B"))
  }
  pe <- rf$pe_df
  glv <- if (!is.null(rf$growth_lvs) && length(rf$growth_lvs) > 0L) rf$growth_lvs else growth_factors(lavaan::parTable(rf$fit))
  ld <- pe[pe$op == "=~" & pe$lhs %in% glv, , drop = FALSE]
  waves <- unique(ld$rhs)
  waves <- intersect(waves, names(df_raw_in))
  if (length(waves) < 2L) {
    return(ggplot2::ggplot() + ggplot2::theme_void() +
             ggplot2::annotate("text", x = 0, y = 0, label = "Insufficient repeated-measure waves for trajectory plot.", color = "#64748B"))
  }
  obs_mean <- vapply(waves, function(w) mean(as_num(df_raw_in[[w]]), na.rm = TRUE), numeric(1))
  obs_se   <- vapply(waves, function(w) { x <- as_num(df_raw_in[[w]]); x <- x[is.finite(x)]; if (length(x) > 1L) stats::sd(x) / sqrt(length(x)) else NA_real_ }, numeric(1))
  imp_mean <- rep(NA_real_, length(waves))
  if (!isTRUE(rf$is_mi_fit)) {
    im <- tryCatch(lavaan::lavInspect(rf$fit, "implied")$mean, error = function(e) NULL)
    if (!is.null(im) && all(waves %in% names(im))) imp_mean <- as.numeric(im[waves])
  }
  df_plt <- tibble::tibble(
    Wave = seq_along(waves), Label = waves, Observed = obs_mean,
    SE = obs_se, Lower = obs_mean - obs_se, Upper = obs_mean + obs_se, Implied = imp_mean
  )
  p <- ggplot2::ggplot(df_plt, ggplot2::aes(x = .data$Wave)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper), fill = "#CBD5E1", alpha = 0.45, na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(y = .data$Observed, color = "Observed Mean (±1 SE)"), linewidth = 1.1) +
    ggplot2::geom_point(ggplot2::aes(y = .data$Observed, color = "Observed Mean (±1 SE)"), size = 2.8)
  if (any(is.finite(df_plt$Implied))) {
    p <- p +
      ggplot2::geom_line(ggplot2::aes(y = .data$Implied, color = "Model-Implied Trajectory"), linetype = "dashed", linewidth = 1.1) +
      ggplot2::geom_point(ggplot2::aes(y = .data$Implied, color = "Model-Implied Trajectory"), shape = 17, size = 2.8)
  }
  p +
    ggplot2::scale_x_continuous(breaks = df_plt$Wave, labels = df_plt$Label) +
    ggplot2::scale_color_manual(values = c("Observed Mean (±1 SE)" = "#1E3A8A", "Model-Implied Trajectory" = "#047857")) +
    ggplot2::labs(title = "LGCM Observed vs. Model-Implied Growth Trajectory",
                  x = "Measurement Wave", y = "Mean Score", color = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "top", plot.title = ggplot2::element_text(face = "bold", color = "#0F172A"))
}

save_svg_safe <- function(gg_obj, svg_path, width = 10, height = 6.5) {
  ok <- tryCatch({
    ggplot2::ggsave(svg_path, gg_obj, width = width, height = height)
    file.exists(svg_path) && file.size(svg_path) > 0
  }, error = function(e) FALSE)
  if (!ok) {
    ok <- tryCatch({
      grDevices::svg(svg_path, width = width, height = height)
      print(gg_obj)
      grDevices::dev.off()
      file.exists(svg_path) && file.size(svg_path) > 0
    }, error = function(e) { tryCatch(grDevices::dev.off(), error = function(e2) NULL); FALSE })
  }
  ok
}

# --- 2.5 Mediation Detection & Indirect/Total Effects ---
compute_mediation_effects <- function(struct_tbl = NULL, std_sol, pe_df = NULL, vcov_mat = NULL, is_mi = FALSE, n_mc = 20000L, seed = 20261226L, max_edges = 6L, max_chains = 200L) {
  # Graph-driven from std_sol so Quick-Link Palette arrows in extra_syntax are ALWAYS included
  if (is.null(std_sol) || nrow(std_sol) == 0L) return(tibble::tibble())
  reg_df <- std_sol %>% dplyr::filter(.data$op == "~")
  if (nrow(reg_df) < 2L) return(tibble::tibble())

  edges <- reg_df %>% dplyr::select(from = .data$rhs, to = .data$lhs, est = .data$est.std, pval = .data$pvalue)
  all_nodes <- unique(c(edges$from, edges$to))

  # Cycle-safe DFS to enumerate all simple mediation chains of length 2..max_edges (1..max_edges-1 mediators)
  chains <- list()
  n_truncated_depth <- 0L
  capped_chains <- FALSE
  dfs_paths <- function(path_nodes) {
    if (length(chains) >= as.integer(max_chains)) {
      capped_chains <<- TRUE
      return(invisible(NULL))
    }
    k_edges <- length(path_nodes) - 1L
    if (k_edges >= 2L) chains[[length(chains) + 1L]] <<- path_nodes
    cur <- path_nodes[length(path_nodes)]
    nxt <- setdiff(unique(edges$to[edges$from == cur]), path_nodes)
    if (k_edges >= as.integer(max_edges)) {
      if (length(nxt) > 0L) n_truncated_depth <<- n_truncated_depth + length(nxt)
      return(invisible(NULL))
    }
    for (nn in nxt) {
      dfs_paths(c(path_nodes, nn))
      if (capped_chains) return(invisible(NULL))
    }
  }
  for (start_nd in all_nodes) {
    dfs_paths(start_nd)
    if (capped_chains) break
  }
  if (length(chains) == 0L) return(tibble::tibble())

  # Helper to look up unstandardized estimate, SE, and vcov key for edge (from -> to)
  lookup_edge_param <- function(fr, to) {
    nm_def <- paste0(to, "~", fr)
    u_est <- NA_real_; se_v <- NA_real_; v_key <- NULL
    if (!is.null(pe_df) && all(c("op", "lhs", "rhs", "est", "se") %in% names(pe_df))) {
      rr <- pe_df[pe_df$op == "~" & pe_df$rhs == fr & pe_df$lhs == to, , drop = FALSE]
      if (nrow(rr) > 0L) {
        if (is.finite(rr$est[1])) u_est <- rr$est[1]
        if (is.finite(rr$se[1])) se_v <- rr$se[1]
        if ("label" %in% names(rr) && nzchar(trimws(rr$label[1]))) {
          cand <- trimws(rr$label[1])
          if (!is.null(vcov_mat) && is.matrix(vcov_mat) && cand %in% rownames(vcov_mat)) v_key <- cand
        }
      }
    }
    if (is.null(v_key) && !is.null(vcov_mat) && is.matrix(vcov_mat) && nm_def %in% rownames(vcov_mat)) {
      v_key <- nm_def
    }
    list(u = u_est, se = se_v, key = v_key)
  }

  # --- Joint sampling distribution of ALL structural paths (keeps every covariance between paths) ---
  n_e <- nrow(edges)
  params <- lapply(seq_len(n_e), function(i) lookup_edge_param(edges$from[i], edges$to[i]))
  u_all  <- vapply(seq_len(n_e), function(i) if (is.finite(params[[i]]$u)) params[[i]]$u else edges$est[i], numeric(1))
  se_all <- vapply(params, function(p) as.numeric(p$se), numeric(1))
  keys   <- vapply(params, function(p) if (is.null(p$key)) NA_character_ else p$key, character(1))
  Sigma  <- diag(ifelse(is.finite(se_all), se_all^2, 0), nrow = n_e)
  in_v   <- which(!is.na(keys))
  has_vcov <- FALSE
  if (length(in_v) > 0L && !is.null(vcov_mat)) {
    sub_vc <- vcov_mat[keys[in_v], keys[in_v], drop = FALSE]
    if (all(is.finite(sub_vc))) { Sigma[in_v, in_v] <- 0.5 * (sub_vc + t(sub_vc)); has_vcov <- TRUE }
  }
  set.seed(as.integer(seed))
  eg <- eigen(Sigma, symmetric = TRUE)
  L  <- eg$vectors %*% diag(sqrt(pmax(eg$values, 0)), nrow = n_e)
  draws <- sweep(matrix(stats::rnorm(n_e * as.integer(n_mc)), ncol = n_e) %*% t(L), 2L, u_all, "+")

  edge_index <- function(fr, to) which(edges$from == fr & edges$to == to)[1L]
  chain_meta <- lapply(chains, function(pnodes) {
    k <- length(pnodes) - 1L
    idx <- vapply(seq_len(k), function(r) as.integer(edge_index(pnodes[r], pnodes[r + 1L])), integer(1))
    list(pnodes = pnodes, k = k, idx = idx, xy = paste0(pnodes[1L], "||", pnodes[length(pnodes)]))
  })
  # Total effects are only defined here for recursive (acyclic) models with a complete path list
  remaining <- edges
  repeat {
    keep <- remaining$from %in% remaining$to
    if (all(keep) || nrow(remaining) == 0L) break
    remaining <- remaining[keep, , drop = FALSE]
  }
  totals_valid <- nrow(remaining) == 0L && !capped_chains && n_truncated_depth == 0L

  out_list <- lapply(chain_meta, function(cm) {
    k <- cm$k; idx <- cm$idx; pnodes <- cm$pnodes
    std_vals <- edges$est[idx]
    same_xy <- Filter(function(z) z$xy == cm$xy, chain_meta)
    dir_i <- edge_index(pnodes[1L], pnodes[length(pnodes)])
    dir_eff <- if (is.na(dir_i)) 0 else edges$est[dir_i]
    tot_std <- dir_eff + sum(vapply(same_xy, function(z) prod(edges$est[z$idx]), numeric(1)))
    tot_u <- (if (is.na(dir_i)) 0 else u_all[dir_i]) + sum(vapply(same_xy, function(z) prod(u_all[z$idx]), numeric(1)))
    tot_sim <- if (is.na(dir_i)) rep(0, n_mc) else draws[, dir_i]
    for (z in same_xy) tot_sim <- tot_sim + Reduce(`*`, lapply(z$idx, function(j) draws[, j]))

    u_ind <- prod(u_all[idx])
    ci <- c(NA_real_, NA_real_); tci <- c(NA_real_, NA_real_); dci <- c(NA_real_, NA_real_)
    se_ind <- NA_real_; sob_z <- NA_real_; sob_p <- NA_real_; ci_method <- "N/A"
    if (all(is.finite(se_all[idx]))) {
      sim <- Reduce(`*`, lapply(idx, function(j) draws[, j]))
      ci <- stats::quantile(sim, c(0.025, 0.975), names = FALSE)
      se_ind <- stats::sd(sim)
      ci_method <- sprintf("Monte Carlo %d-path %s (%d)", k, if (has_vcov) "w/ vcov" else "indep.", as.integer(n_mc))
      # First-order delta method (Sobel), reported alongside for comparison
      grad <- vapply(seq_len(k), function(r) prod(u_all[idx][-r]), numeric(1))
      se_delta <- sqrt(max(0, as.numeric(t(grad) %*% Sigma[idx, idx, drop = FALSE] %*% grad)))
      if (se_delta > 0) {
        dci <- u_ind + c(-1, 1) * stats::qnorm(0.975) * se_delta
        sob_z <- u_ind / se_delta; sob_p <- 2 * stats::pnorm(-abs(sob_z))
      }
      if (totals_valid) tci <- stats::quantile(tot_sim, c(0.025, 0.975), names = FALSE)
    }
    sig_lbl <- if (all(is.finite(ci))) { if (ci[1] > 0 || ci[2] < 0) "YES (95% CI excludes 0)" else "NO (95% CI includes 0)" } else "N/A"

    tibble::tibble(
      Chain = paste(pnodes, collapse = " -> "),
      N_Mediators = k - 1L,
      Path_a_Std = round(std_vals[1L], 4),
      Path_b_Std = round(prod(std_vals[-1L]), 4),
      Indirect_Std = round(prod(std_vals), 4),
      Indirect_Unstd = round(u_ind, 4),
      SE_Indirect = round(se_ind, 4),
      CI_Lower_95 = round(ci[1], 4),
      CI_Upper_95 = round(ci[2], 4),
      CI_Method = ci_method,
      Delta_CI_Lower = round(dci[1], 4),
      Delta_CI_Upper = round(dci[2], 4),
      Sobel_z = round(sob_z, 3),
      Sobel_p = signif(sob_p, 3),
      Direct_Std = round(dir_eff, 4),
      Total_Std = if (totals_valid) round(tot_std, 4) else NA_real_,
      Total_Unstd = if (totals_valid) round(tot_u, 4) else NA_real_,
      Total_CI_Lower = round(tci[1], 4),
      Total_CI_Upper = round(tci[2], 4),
      Significant = sig_lbl
    )
  })
  res_df <- dplyr::bind_rows(out_list) %>% dplyr::arrange(.data$N_Mediators, .data$Chain)
  attr(res_df, "max_edges") <- as.integer(max_edges)
  attr(res_df, "n_truncated_depth") <- as.integer(n_truncated_depth)
  attr(res_df, "capped_chains") <- isTRUE(capped_chains)
  attr(res_df, "max_chains") <- as.integer(max_chains)
  res_df
}

compute_hypothesis_table <- function(std_sol, pe_df = NULL, med_df = NULL, alpha = 0.05) {
  rows <- list(); h_idx <- 1L
  if (!is.null(std_sol) && nrow(std_sol) > 0L) {
    reg_s <- std_sol[std_sol$op == "~", , drop = FALSE]
    for (i in seq_len(nrow(reg_s))) {
      r <- reg_s[i, ]
      u_est <- NA_real_; se_v <- NA_real_; ci_lo <- NA_real_; ci_hi <- NA_real_; p_v <- r$pvalue
      if (!is.null(pe_df) && all(c("op", "lhs", "rhs", "est", "se") %in% names(pe_df))) {
        mp <- pe_df[pe_df$op == "~" & pe_df$lhs == r$lhs & pe_df$rhs == r$rhs, , drop = FALSE]
        if (nrow(mp) > 0L) {
          u_est <- mp$est[1]; se_v <- mp$se[1]
          if ("ci.lower" %in% names(mp)) ci_lo <- mp$ci.lower[1]
          if ("ci.upper" %in% names(mp)) ci_hi <- mp$ci.upper[1]
          if ("pvalue" %in% names(mp) && is.finite(mp$pvalue[1])) p_v <- mp$pvalue[1]
        }
      }
      if (!is.finite(ci_lo) && is.finite(u_est) && is.finite(se_v)) {
        ci_lo <- u_est - 1.959964 * se_v; ci_hi <- u_est + 1.959964 * se_v
      }
      dec <- if (is.finite(p_v)) {
        if (p_v < alpha) sprintf("Significant (p < %.2f): check sign against H", alpha) else "Not Supported"
      } else "Pending"
      rows[[length(rows) + 1L]] <- tibble::tibble(
        Hypothesis = sprintf("H%d", h_idx),
        Type = "Direct",
        Path = sprintf("%s -> %s", r$rhs, r$lhs),
        Direction = if (isTRUE(r$est.std < 0)) "Negative" else "Positive",
        Beta_Std = round(r$est.std, 3),
        Unstd_Est = round(u_est, 3),
        SE = round(se_v, 3),
        p_value = signif(p_v, 3),
        p_Holm = NA_real_,
        CI_Lower_95 = round(ci_lo, 3),
        CI_Upper_95 = round(ci_hi, 3),
        Decision = dec
      )
      h_idx <- h_idx + 1L
    }
  }
  if (!is.null(med_df) && nrow(med_df) > 0L) {
    for (i in seq_len(nrow(med_df))) {
      m <- med_df[i, ]
      dec <- if (grepl("^YES", m$Significant)) "Significant (95% CI excl. 0): check sign against H" else if (grepl("^NO", m$Significant)) "Not Supported" else "Pending"
      rows[[length(rows) + 1L]] <- tibble::tibble(
        Hypothesis = sprintf("H%d", h_idx),
        Type = "Indirect (Mediation)",
        Path = m$Chain,
        Direction = if (isTRUE(m$Indirect_Std < 0)) "Negative" else "Positive",
        Beta_Std = m$Indirect_Std,
        Unstd_Est = m$Indirect_Unstd,
        SE = m$SE_Indirect,
        p_value = NA_real_,
        p_Holm = NA_real_,
        CI_Lower_95 = m$CI_Lower_95,
        CI_Upper_95 = m$CI_Upper_95,
        Decision = dec
      )
      h_idx <- h_idx + 1L
    }
  }
  if (length(rows) == 0L) return(tibble::tibble())
  out <- dplyr::bind_rows(rows)
  is_dir <- out$Type == "Direct" & is.finite(out$p_value)
  out$p_Holm[is_dir] <- signif(stats::p.adjust(out$p_value[is_dir], method = "holm"), 3)
  out
}

# --- 2.6 Block-to-lavaan Syntax Compiler ---
format_bracketed_card <- function(latent_name, indicators_vec) {
  inds <- trimws(indicators_vec); inds <- inds[nzchar(inds)]
  sprintf("%s = [%s]", trimws(latent_name), paste(inds, collapse = ", "))
}

compile_lavaan_syntax <- function(latent_tbl, struct_tbl = NULL, cov_tbl = NULL, extra_syntax = "") {
  lines <- character()
  if (!is.null(latent_tbl) && nrow(latent_tbl) > 0) {
    lines <- c(lines, "# Measurement Model (Latent =~ Indicators)")
    for (i in seq_len(nrow(latent_tbl))) {
      lv <- trimws(latent_tbl$latent[i])
      inds <- trimws(unlist(strsplit(latent_tbl$indicators[i], ","))); inds <- inds[nzchar(inds)]
      wts <- if ("weights" %in% names(latent_tbl)) split_weights(latent_tbl$weights[i]) else character(0)
      if (nzchar(lv) && length(inds) > 0) {
        rhs_terms <- if (length(wts) == length(inds)) {
          ifelse(nzchar(wts), paste0(wts, "*", inds), inds)
        } else {
          inds
        }
        lines <- c(lines, sprintf("%s =~ %s", lv, paste(rhs_terms, collapse = " + ")))
      }
    }
  }
  if (!is.null(struct_tbl) && nrow(struct_tbl) > 0) {
    lines <- c(lines, "", "# Structural Paths (Y ~ X)")
    for (i in seq_len(nrow(struct_tbl))) {
      lines <- c(lines, sprintf("%s ~ %s", trimws(struct_tbl$outcome[i]), trimws(struct_tbl$predictors[i])))
    }
  }
  if (!is.null(cov_tbl) && nrow(cov_tbl) > 0) {
    lines <- c(lines, "", "# Covariances (A ~~ B)")
    for (i in seq_len(nrow(cov_tbl))) {
      lines <- c(lines, sprintf("%s ~~ %s", trimws(cov_tbl$var_a[i]), trimws(cov_tbl$var_b[i])))
    }
  }
  ex_lines <- trimws(unlist(strsplit(ifelse(is.null(extra_syntax), "", extra_syntax), "\n")))
  ex_lines <- ex_lines[nzchar(ex_lines) & !startsWith(ex_lines, "#")]
  if (length(ex_lines) > 0) lines <- c(lines, "", "# Extra Custom Syntax", ex_lines)
  paste(lines, collapse = "\n")
}

# Auto-Read Model Specification from Excel ('Model_Syntax' + optional 'Positions' sheets)
parse_excel_model_spec <- function(file_path, file_name, avail_cols = character()) {
  ext <- tolower(tools::file_ext(file_name))
  if (!(ext %in% c("xlsx", "xls"))) return(NULL)
  sheets <- tryCatch(readxl::excel_sheets(file_path), error = function(e) character())
  if (length(sheets) == 0L) return(NULL)
  sh_low <- tolower(trimws(sheets))

  raw_lines <- character()
  matched_sheet <- NULL

  # Format 1: 'Model_Syntax' / 'SEM_Syntax' / 'Lavaan_Syntax' sheet
  syn_idx <- which(sh_low %in% c("model_syntax", "modelsyntax", "sem_syntax", "lavaan_syntax", "syntax"))
  if (length(syn_idx) > 0L) {
    matched_sheet <- sheets[syn_idx[1L]]
    syn_df <- tryCatch(as.data.frame(readxl::read_excel(file_path, sheet = matched_sheet, col_types = "text")), error = function(e) NULL)
    if (!is.null(syn_df) && nrow(syn_df) > 0L && ncol(syn_df) > 0L) {
      nm_low <- tolower(trimws(names(syn_df)))
      col_i <- which(nm_low %in% c("syntax", "lavaan", "model", "formula", "equation", "line"))
      raw_lines <- as.character(syn_df[[if (length(col_i) > 0L) col_i[1L] else 1L]])
    }
  }

  # Format 2 (AI-friendly tabular fallback): 'Model_Spec' sheet
  if (length(raw_lines) == 0L) {
    sp_idx <- which(sh_low %in% c("model_spec", "modelspec", "spec", "model_table"))
    if (length(sp_idx) > 0L) {
      matched_sheet <- sheets[sp_idx[1L]]
      sp_df <- tryCatch(as.data.frame(readxl::read_excel(file_path, sheet = matched_sheet, col_types = "text")), error = function(e) NULL)
      if (!is.null(sp_df) && nrow(sp_df) > 0L) {
        cn <- tolower(trimws(names(sp_df)))
        if (all(c("lhs", "op", "rhs") %in% cn)) {
          raw_lines <- sprintf("%s %s %s", sp_df[[which(cn == "lhs")[1L]]], sp_df[[which(cn == "op")[1L]]], sp_df[[which(cn == "rhs")[1L]]])
        } else if (any(cn %in% c("latent", "construct", "factor")) && any(cn %in% c("indicators", "items", "observed"))) {
          lc <- which(cn %in% c("latent", "construct", "factor"))[1L]
          ic <- which(cn %in% c("indicators", "items", "observed"))[1L]
          for (r in seq_len(nrow(sp_df))) {
            lv <- trimws(as.character(sp_df[[lc]][r]))
            it <- trimws(unlist(strsplit(as.character(sp_df[[ic]][r]), "[,;+]")))
            it <- it[nzchar(it)]
            if (nzchar(lv) && length(it) > 0L) raw_lines <- c(raw_lines, sprintf("%s =~ %s", lv, paste(it, collapse = " + ")))
          }
        }
      }
    }
  }

  if (is.null(matched_sheet) || length(raw_lines) == 0L) return(NULL)

  # Sanitize AI-generated syntax artifacts (code fences, smart quotes, NBSP, unicode arrows)
  raw_lines[is.na(raw_lines)] <- ""
  raw_lines <- gsub("\u00A0", " ", raw_lines)
  raw_lines <- gsub("↔|<->", " ~~ ", raw_lines)
  raw_lines <- gsub("←|<-(?![0-9.])", " ~ ", raw_lines, perl = TRUE)                  # "Y <- X" is Y ~ X
  raw_lines <- sub("^\\s*(.*?)\\s*(->|→)\\s*(.*)$", "\\3 ~ \\1", raw_lines, perl = TRUE)  # "X -> Y" is Y ~ X
  raw_lines <- gsub("[“”]", '"', raw_lines)
  raw_lines <- trimws(raw_lines)
  raw_lines <- raw_lines[nzchar(raw_lines) & !startsWith(raw_lines, "#") & !startsWith(raw_lines, "```")]
  if (length(raw_lines) == 0L) return(NULL)

  syn_str <- paste(raw_lines, collapse = "\n")
  pt <- tryCatch(lavaan::lavaanify(syn_str, auto = FALSE, model.type = "sem"), error = function(e) NULL)
  if (is.null(pt) || nrow(pt) == 0L) {
    return(list(
      found = TRUE, error = "Could not parse lavaan syntax in model sheet.",
      sheet_name = matched_sheet, raw_syntax = syn_str
    ))
  }

  # Keep only user-specified parameters (avoid auto-generated 0-fixed variances)
  pt <- pt[pt$user == 1L, , drop = FALSE]

  # Auto-align observed variable names against janitor::clean_names() columns from Data sheet
  lat_set <- unique(pt$lhs[pt$op == "=~"])
  if (length(avail_cols) > 0L) {
    for (col_nm in c("lhs", "rhs")) {
      vals <- trimws(as.character(pt[[col_nm]]))
      for (ri in seq_along(vals)) {
        v <- vals[ri]
        if (nzchar(v) && !(v %in% lat_set) && !(pt$op[ri] %in% c("~1", ":=", "==", "<", ">"))) {
          vals[ri] <- align_var_name(v, avail_cols)
        }
      }
      pt[[col_nm]] <- vals
    }
  }

  pt_mark <- tryCatch(lavaan::lavaanify(syn_str, auto = FALSE, auto.fix.first = TRUE, model.type = "sem"), error = function(e) NULL)
  modifier_of <- function(d) ifelse(d$free == 0L & !is.na(d$ustart), as.character(d$ustart),
                                    ifelse(is.na(d$label), "", d$label))

  # Block A: Latent loadings (=~) preserving fixed weights (e.g., 1*gpa1, 0*gpa1)
  lb_rows <- list()
  lat_pt <- pt[pt$op == "=~", , drop = FALSE]
  lat_names <- unique(lat_pt$lhs)
  for (lv in lat_names) {
    sub <- lat_pt[lat_pt$lhs == lv, , drop = FALSE]
    inds <- trimws(sub$rhs)
    wts <- modifier_of(sub)
    if (!is.null(pt_mark)) {
      first <- which(pt_mark$op == "=~" & pt_mark$lhs == lv)[1L]
      if (!nzchar(wts[1L]) && !is.na(first) && pt_mark$free[first] > 0L) wts[1L] <- "NA"
    }
    has_wt <- any(nzchar(wts))
    lb_rows[[length(lb_rows) + 1L]] <- tibble::tibble(
      latent = lv,
      indicators = paste(inds, collapse = ", "),
      weights = if (has_wt) paste(wts, collapse = ", ") else ""
    )
  }
  latent_tbl <- if (length(lb_rows) > 0L) dplyr::bind_rows(lb_rows) else
    tibble::tibble(latent = character(), indicators = character(), weights = character())

  # Block B: Structural regressions (~) grouped by outcome
  sb_rows <- list()
  extra_lines <- character()
  reg_pt <- pt[pt$op == "~", , drop = FALSE]
  for (out_v in unique(reg_pt$lhs)) {
    sub <- reg_pt[reg_pt$lhs == out_v, , drop = FALSE]
    mods <- modifier_of(sub)
    if (any(nzchar(mods))) {
      rhs_t <- ifelse(nzchar(mods), paste0(mods, "*", sub$rhs), sub$rhs)
      extra_lines <- c(extra_lines, sprintf("%s ~ %s", out_v, paste(rhs_t, collapse = " + ")))
    } else {
      sb_rows[[length(sb_rows) + 1L]] <- tibble::tibble(
        predictors = paste(unique(trimws(sub$rhs)), collapse = " + "),
        outcome = out_v
      )
    }
  }
  struct_tbl <- if (length(sb_rows) > 0L) dplyr::bind_rows(sb_rows) else
    tibble::tibble(predictors = character(), outcome = character())

  # Block C: Covariances (~~) — put self-variances & fixed values in extra_syntax
  cb_rows <- list()
  cov_pt <- pt[pt$op == "~~", , drop = FALSE]
  for (k in seq_len(nrow(cov_pt))) {
    va <- trimws(cov_pt$lhs[k]); vb <- trimws(cov_pt$rhs[k])
    mod_k <- modifier_of(cov_pt[k, , drop = FALSE])
    if (nzchar(mod_k)) {
      extra_lines <- c(extra_lines, sprintf("%s ~~ %s*%s", va, mod_k, vb))
    } else if (identical(va, vb)) {
      extra_lines <- c(extra_lines, sprintf("%s ~~ %s", va, vb))
    } else {
      cb_rows[[length(cb_rows) + 1L]] <- tibble::tibble(var_a = va, var_b = vb)
    }
  }
  cov_tbl <- if (length(cb_rows) > 0L) dplyr::bind_rows(cb_rows) else
    tibble::tibble(var_a = character(), var_b = character())

  # Optional extra operators (intercepts ~1, defined :=, constraints ==)
  other_pt <- pt[!(pt$op %in% c("=~", "~", "~~")), , drop = FALSE]
  if (nrow(other_pt) > 0L) {
    for (k in seq_len(nrow(other_pt))) {
      op_k <- other_pt$op[k]
      if (op_k == "~1") {
        mod_k <- modifier_of(other_pt[k, , drop = FALSE])
        extra_lines <- c(extra_lines, sprintf("%s ~ %s1", other_pt$lhs[k], if (nzchar(mod_k)) paste0(mod_k, "*") else ""))
      } else if (op_k %in% c(":=", "==", "<", ">")) {
        extra_lines <- c(extra_lines, sprintf("%s %s %s", other_pt$lhs[k], op_k, other_pt$rhs[k]))
      }
    }
  }

  # Optional 'Positions' sheet (node/id, x, y) for instant exact diagram layout
  pos_list <- list()
  pos_idx <- which(tolower(trimws(sheets)) %in% c("positions", "node_positions", "layout"))
  if (length(pos_idx) > 0L) {
    pos_df <- tryCatch(as.data.frame(readxl::read_excel(file_path, sheet = sheets[pos_idx[1L]])),
                       error = function(e) NULL)
    if (!is.null(pos_df) && nrow(pos_df) > 0L) {
      pnl <- tolower(trimws(names(pos_df)))
      nc <- which(pnl %in% c("node", "id", "name", "variable"))
      xc <- which(pnl == "x"); yc <- which(pnl == "y")
      if (length(nc) > 0L && length(xc) > 0L && length(yc) > 0L) {
        for (r in seq_len(nrow(pos_df))) {
          nd <- trimws(as.character(pos_df[[nc[1L]]][r]))
          xv <- suppressWarnings(as.numeric(pos_df[[xc[1L]]][r]))
          yv <- suppressWarnings(as.numeric(pos_df[[yc[1L]]][r]))
          if (nzchar(nd) && is.finite(xv) && is.finite(yv)) pos_list[[nd]] <- c(xv, yv)
        }
      }
    }
  }

  # Check for any referenced observed variables missing from Sheet 1
  obs_refs <- unique(c(
    trimws(lat_pt$rhs),
    setdiff(unique(c(reg_pt$lhs, reg_pt$rhs, cov_pt$lhs, cov_pt$rhs)), lat_names)
  ))
  obs_refs <- obs_refs[nzchar(obs_refs)]
  missing_vars <- if (length(avail_cols) > 0L) setdiff(obs_refs, avail_cols) else character()

  # Optional 'Settings' sheet (key, value) for 1-click AI auto-configuration
  settings_list <- list()
  set_idx <- which(sh_low %in% c("settings", "config", "options"))
  if (length(set_idx) > 0L) {
    set_df <- tryCatch(as.data.frame(readxl::read_excel(file_path, sheet = sheets[set_idx[1L]], col_types = "text")), error = function(e) NULL)
    if (!is.null(set_df) && nrow(set_df) > 0L && ncol(set_df) >= 2L) {
      snl <- tolower(trimws(names(set_df)))
      kc <- which(snl %in% c("setting", "key", "parameter", "name"))
      vc <- which(snl %in% c("value", "val"))
      kcol <- if (length(kc) > 0L) kc[1L] else 1L
      vcol <- if (length(vc) > 0L) vc[1L] else 2L
      for (r in seq_len(nrow(set_df))) {
        kk <- tolower(trimws(as.character(set_df[[kcol]][r])))
        vv <- trimws(as.character(set_df[[vcol]][r]))
        if (nzchar(kk) && !is.na(vv) && nzchar(vv)) settings_list[[kk]] <- vv
      }
    }
  }

  list(
    found = TRUE, error = NULL, sheet_name = matched_sheet,
    latent_tbl = latent_tbl, struct_tbl = struct_tbl, cov_tbl = cov_tbl,
    extra_syntax = paste(unique(extra_lines), collapse = "\n"),
    positions = pos_list, settings = settings_list, missing_vars = missing_vars
  )
}

extract_selected_indicators <- function(latent_tbl) {
  if (is.null(latent_tbl) || nrow(latent_tbl) == 0) return(character())
  raw <- unlist(strsplit(paste(latent_tbl$indicators, collapse = ","), ","))
  unique(trimws(raw[nzchar(trimws(raw))]))
}

extract_all_model_obs_vars <- function(syntax_str, latent_tbl = NULL, available_cols = NULL) {
  inds <- extract_selected_indicators(latent_tbl)
  syn_obs <- character()
  if (!is.null(syntax_str) && nzchar(trimws(syntax_str))) {
    pt <- tryCatch(lavaan::lavaanify(syntax_str, auto = FALSE, model.type = "sem"), error = function(e) NULL)
    if (!is.null(pt) && nrow(pt) > 0L) {
      lat_v <- unique(pt$lhs[pt$op == "=~"])
      ind_v <- unique(pt$rhs[pt$op == "=~"])
      reg_v <- unique(c(pt$lhs[pt$op == "~"], pt$rhs[pt$op == "~"]))
      cov_v <- unique(c(pt$lhs[pt$op == "~~"], pt$rhs[pt$op == "~~"]))
      syn_obs <- unique(c(ind_v, setdiff(c(reg_v, cov_v), lat_v)))
    }
  }
  out <- unique(c(inds, syn_obs))
  # first-order factors that load on a higher-order factor are latent, not data columns
  if (exists("lat_v", inherits = FALSE)) out <- setdiff(out, lat_v)
  if (!is.null(available_cols)) out <- intersect(out, available_cols)
  out
}

parse_preview_table <- function(latent_tbl, struct_tbl, cov_tbl, extra_syntax = "") {
  syn <- compile_lavaan_syntax(latent_tbl, struct_tbl, cov_tbl, extra_syntax)
  if (!nzchar(trimws(syn))) return(NULL)
  pt <- tryCatch(lavaan::lavaanify(syn, auto = FALSE, model.type = "sem"), error = function(e) NULL)
  if (is.null(pt) || nrow(pt) == 0) return(NULL)
  lat_vars <- unique(pt$lhs[pt$op == "=~"])
  obs_vars <- setdiff(unique(c(pt$rhs[pt$op == "=~"], pt$lhs[pt$op == "~"], pt$rhs[pt$op == "~"])), lat_vars)
  endo_lat <- unique(pt$lhs[pt$op == "~" & pt$lhs %in% lat_vars])
  exo_lat  <- setdiff(lat_vars, endo_lat)
  endo_obs <- unique(c(pt$rhs[pt$op == "=~" & pt$rhs %in% obs_vars], pt$lhs[pt$op == "~" & pt$lhs %in% obs_vars]))
  exo_obs  <- setdiff(obs_vars, endo_obs)
  list(par_table = pt, lat_vars = lat_vars, obs_vars = obs_vars, exo_lat = exo_lat, endo_lat = endo_lat, exo_obs = exo_obs, endo_obs = endo_obs)
}

resolve_missing_for_lavaan <- function(estimator, missing_opt, has_missing = FALSE, x_missing = FALSE) {
  if (missing_opt == "mice_hitl") return("listwise")
  if (estimator %in% c("WLSMV", "DWLS", "ULS", "MLM") && missing_opt == "fiml") {
    if (isTRUE(has_missing)) {
      stop(sprintf("%s does not support FIML with missing data. Run MICE Imputation (Tab 1) or explicitly select 'listwise' (never dropped silently).", estimator))
    }
    return("listwise")
  }
  # Plain FIML with fixed.x silently deletes rows that miss an observed predictor; fiml.x keeps them
  if (missing_opt == "fiml" && isTRUE(x_missing)) return("fiml.x")
  missing_opt
}

# Latent growth model = an intercept factor (all loadings fixed to one value) plus a slope factor on
# the same indicators (fixed time scores, or a 0 anchor for latent-basis models). "All loadings fixed"
# alone is not enough: tau-equivalent CFAs and single-indicator factors must still use sem().
growth_factors <- function(pt) {
  L <- pt[pt$op == "=~", , drop = FALSE]
  if (nrow(L) == 0L) return(character())
  sp <- split(L, L$lhs)
  fixed <- function(d) d$free == 0L & !is.na(d$ustart)
  ints <- names(sp)[vapply(sp, function(d) all(fixed(d)) && length(unique(d$ustart)) == 1L && d$ustart[1L] != 0, logical(1))]
  same_ind <- function(a, b) a != b && setequal(sp[[a]]$rhs, sp[[b]]$rhs)
  slopes <- names(sp)[vapply(names(sp), function(f) {
    d <- sp[[f]]
    any(vapply(ints, same_ind, logical(1), b = f)) &&
      (any(fixed(d) & d$ustart %in% 0) || (all(fixed(d)) && length(unique(d$ustart)) > 1L))
  }, logical(1))]
  matched <- ints[vapply(ints, function(i) any(vapply(slopes, same_ind, logical(1), b = i)), logical(1))]
  # intercept-only growth: the user gave the factor its own mean (e.g. "i ~ 1")
  alone <- ints[ints %in% pt$lhs[pt$op == "~1" & pt$user == 1L] & vapply(ints, function(i) nrow(sp[[i]]) >= 3L, logical(1))]
  unique(c(matched, slopes, alone))
}

# growth() fixes EVERY observed intercept at zero. That is right only for the repeated measures:
# outcomes and indicators of other factors need their own intercepts, or estimates and SEs are biased.
trim_edges <- function(ed, nd, tw, th, ratio) {
  if (!nrow(ed) || !nrow(nd)) return(ed)
  u <- min(9.9 / (diff(range(nd$x)) + 3.2), 5.9 / ((diff(range(nd$y)) + 1.8) * ratio))
  rx <- 0.48 / u; ry <- rx / ratio
  cut_at <- function(x, y, dx, dy) {
    i <- which(abs(nd$x - x) < 1e-8 & abs(nd$y - y) < 1e-8)[1L]
    if (is.na(i)) return(0)
    1.04 * if (nd$cls[i] == "latent") 1 / sqrt((dx / rx)^2 + (dy / ry)^2) else min(tw / 2 / abs(dx), th / 2 / abs(dy))
  }
  for (k in seq_len(nrow(ed))) {
    dx <- ed$x2[k] - ed$x1[k]; dy <- ed$y2[k] - ed$y1[k]
    if (dx == 0 && dy == 0) next
    a <- cut_at(ed$x1[k], ed$y1[k], dx, dy); b <- cut_at(ed$x2[k], ed$y2[k], dx, dy)
    if (a + b >= 1) next
    ed$x1[k] <- ed$x1[k] + a * dx; ed$y1[k] <- ed$y1[k] + a * dy
    ed$x2[k] <- ed$x2[k] - b * dx; ed$y2[k] <- ed$y2[k] - b * dy
  }
  ed
}

prepare_growth_syntax <- function(syntax) {
  pt <- lavaan::lavaanify(syntax, auto = TRUE, model.type = "sem")
  gf <- growth_factors(pt)
  if (length(gf) == 0L) return(syntax)
  L <- pt[pt$op == "=~", , drop = FALSE]
  lats <- unique(L$lhs)
  waves <- unique(L$rhs[L$lhs %in% gf])
  has_mean <- pt$lhs[pt$op == "~1" & pt$user == 1L]
  other_lat <- setdiff(lats, gf)
  # predictors lavaan treats as random (e.g. named in a covariance) need free means, or growth() fixes them at 0
  x_random <- setdiff(pt$rhs[pt$op == "~"], lavaan::lavNames(lavaan::lavaanify(syntax, auto = TRUE, fixed.x = TRUE), "ov.x"))
  free_obs <- setdiff(unique(c(pt$lhs[pt$op == "~"], L$rhs[L$lhs %in% other_lat], x_random)), c(lats, waves, has_mean))
  zero_lat <- setdiff(other_lat, c(has_mean, waves))
  add <- c(if (length(free_obs) > 0L) paste0(free_obs, " ~ 1"), if (length(zero_lat) > 0L) paste0(zero_lat, " ~ 0*1"))
  paste(c(syntax, add), collapse = "\n")
}

# Local identification: the Jacobian of the model-implied moments must have full column rank.
# df >= 0 (the t-rule) is necessary but NOT sufficient.
check_local_identification <- function(fit_skel, sem_args, expected_free = NA_integer_, engine = lavaan::sem) {
  tryCatch({
    pt <- lavaan::parTable(fit_skel)
    if (any(pt$op %in% c("<", ">"))) return(NULL)
    K <- NULL
    if (isTRUE(fit_skel@Model@eq.constraints)) K <- fit_skel@Model@eq.constraints.K else if (any(pt$op == "==")) return(NULL)
    free_rows <- which(pt$free > 0L & pt$op %in% c("=~", "~", "~~"))
    n_free_expected <- if (!is.na(expected_free) && expected_free > 0L) as.integer(expected_free) else length(unique(pt$free[pt$free > 0L]))
    best <- 0L; npar <- NA_integer_
    for (sd_i in c(11L, 29L)) {   # two random interior points guard against unlucky values
      set.seed(sd_i)
      p2 <- pt
      for (i in free_rows) {
        p2$ustart[i] <- if (p2$op[i] == "=~") stats::runif(1, 0.5, 0.9) else if (p2$op[i] == "~") stats::runif(1, 0.1, 0.4) else
          if (p2$lhs[i] == p2$rhs[i]) stats::runif(1, 0.8, 1.6) else stats::runif(1, 0.05, 0.25)
      }
      p2$start <- NULL; p2$est <- NULL; p2$se <- NULL
      sem_args$model <- p2
      skel_tmp <- tryCatch(suppressWarnings(do.call(engine, sem_args)), error = function(e) NULL)
      if (is.null(skel_tmp)) next
      D <- tryCatch(unclass(lavaan::lavInspect(skel_tmp, "delta")), error = function(e) NULL)
      if (is.null(D) || !is.matrix(D) || ncol(D) == 0L) next
      if (!is.null(K) && ncol(D) == nrow(K)) D <- D %*% K
      npar <- ncol(D)
      # Keep only active moment rows with non-zero sensitivity
      row_nz <- rowSums(abs(D)) > 0
      if (any(row_nz)) D <- D[row_nz, , drop = FALSE]
      unit <- function(M) { n <- sqrt(rowSums(M^2)); n[n == 0] <- 1; M / n }
      D <- t(unit(t(unit(D))))
      sv <- svd(D, nu = 0, nv = 0)$d
      best <- max(best, sum(sv > max(sv) * 1e-7))
    }
    if (is.na(npar) || npar == 0L) return(NULL)
    list(rank = best, npar = npar, full = best >= npar)
  }, error = function(e) NULL)
}

compute_identification_info <- function(syntax, df_proc, estimator = "MLR", missing_opt = "fiml", ordinal_vars = character()) {
  if (!nzchar(trimws(syntax))) stop("Compiled lavaan syntax is empty.")
  pt_raw <- lavaan::lavaanify(syntax, auto = TRUE, model.type = "sem")
  reg_vars <- unique(c(pt_raw$lhs[pt_raw$op == "~"], pt_raw$rhs[pt_raw$op == "~"]))
  lat_vars <- unique(pt_raw$lhs[pt_raw$op == "=~"])
  obs_vars <- setdiff(unique(pt_raw$rhs[pt_raw$op == "=~"]), lat_vars)
  obs_all <- unique(c(obs_vars, setdiff(reg_vars, lat_vars)))
  missing_cols <- setdiff(obs_all, names(df_proc))
  if (length(missing_cols) > 0) stop(sprintf("Variables not in dataset: %s", paste(missing_cols, collapse = ", ")))

  has_na <- any(is.na(df_proc[, obs_all, drop = FALSE]))
  ov_x_raw <- lavaan::lavNames(pt_raw, "ov.x")
  x_na <- length(ov_x_raw) > 0L && any(is.na(df_proc[, ov_x_raw, drop = FALSE]))
  miss_use <- if (estimator %in% c("WLSMV", "DWLS", "ULS", "MLM") && missing_opt == "fiml") "listwise" else resolve_missing_for_lavaan(estimator, missing_opt, has_missing = has_na, x_missing = x_na)
  ord_use <- intersect(ordinal_vars, obs_all)
  check_ordinal_estimator(estimator, ord_use)
  data_skel <- if (length(ord_use) > 0L) coerce_ordinal_cols(df_proc, ord_use) else df_proc

  is_gm <- length(growth_factors(pt_raw)) > 0L
  engine <- if (is_gm) lavaan::growth else lavaan::sem
  sem_args <- list(model = if (is_gm) prepare_growth_syntax(syntax) else syntax, data = data_skel, estimator = estimator, missing = miss_use, do.fit = FALSE)
  if (length(ord_use) > 0L) sem_args$ordered <- ord_use
  fit_skel <- do.call(engine, sem_args)

  pt <- lavaan::parTable(fit_skel)
  ov_all <- lavaan::lavNames(fit_skel, type = "ov")
  ov_x   <- lavaan::lavNames(fit_skel, type = "ov.x")
  ov_nox <- lavaan::lavNames(fit_skel, type = "ov.nox")
  s <- length(ov_all)
  n_x <- length(ov_x)
  fixed_x_active <- isTRUE(lavaan::lavInspect(fit_skel, "options")$fixed.x) && n_x > 0L

  pt_free <- pt %>% dplyr::filter(
    .data$free > 0L,
    .data$op != "~*~",
    if (length(ord_use) == 0L && !is_gm) .data$op != "~1" else TRUE,
    if (fixed_x_active) !(.data$op == "~~" & .data$lhs %in% ov_x & .data$rhs %in% ov_x) else TRUE
  )
  free_t <- length(unique(pt_free$free))
  # Equality constraints remove free parameters
  if (isTRUE(fit_skel@Model@eq.constraints)) free_t <- free_t - (nrow(fit_skel@Model@eq.constraints.K) - ncol(fit_skel@Model@eq.constraints.K))
  # lavaan's own df (correct for thresholds, mixed ordinal/continuous, fixed.x and constraints)
  implied_df <- model_df(fit_skel)
  knowns <- implied_df + free_t
  rank_chk <- check_local_identification(fit_skel, sem_args, expected_free = free_t, engine = engine)
  if (is_gm && isTRUE(rank_chk$full) && is.null(rank_chk$note)) rank_chk$note <- "lgcm_fixed_loadings"
  n_used <- if (identical(miss_use, "listwise")) sum(stats::complete.cases(as.data.frame(data_skel)[, obs_all, drop = FALSE])) else nrow(data_skel)

  endo_lat <- unique(pt$lhs[pt$op == "~" & pt$lhs %in% lat_vars])
  exo_lat  <- setdiff(lat_vars, endo_lat)
  endo_obs <- unique(c(pt$rhs[pt$op == "=~" & pt$rhs %in% obs_vars], pt$lhs[pt$op == "~" & pt$lhs %in% obs_vars]))
  exo_obs  <- setdiff(obs_all, endo_obs)
  rank_ok <- is.null(rank_chk) || isTRUE(rank_chk$full)
  status <- dplyr::case_when(
    !rank_ok         ~ sprintf("UNDER-IDENTIFIED (BLOCKED: rank %d < %d parameters; check factor scaling and loops)", rank_chk$rank, rank_chk$npar),
    implied_df > 0L  ~ sprintf("OVER-IDENTIFIED (Testable, df = %d)", implied_df),
    implied_df == 0L ~ "JUST-IDENTIFIED (Saturated, df = 0)",
    TRUE             ~ sprintf("UNDER-IDENTIFIED (BLOCKED, df = %d)", implied_df)
  )
  list(s = s, n_ov_x = n_x, fixed_x = fixed_x_active, knowns = as.integer(round(knowns)),
       t_free = free_t, df = implied_df, status = status,
       rank_check = if (is.null(rank_chk)) "not available" else if (!is.null(rank_chk$note) && identical(rank_chk$note, "lgcm_fixed_loadings")) "passed (fixed-loading LGCM)" else if (!is.null(rank_chk$note) && identical(rank_chk$note, "mismatch_deferred")) "deferred to lavaan fit" else if (rank_ok) "passed" else "FAILED",
       n_used = n_used, n_per_param = if (free_t > 0L) n_used / free_t else NA_real_,
       power_close_fit = rmsea_close_fit_power(n_used, implied_df),
       is_identified = implied_df >= 0L && rank_ok, obs_vars = ov_all,
       lat_vars = lat_vars, exo_lat = exo_lat, endo_lat = endo_lat, exo_obs = exo_obs, endo_obs = endo_obs,
       ordinal_used = ord_use, par_table = pt, fit_skel = fit_skel)
}

# --- 2.7 Crisp HTML Legend Bar & SEM Glossary ---
sem_legend_strip_ui <- function() {
  shiny::tags$div(
    class = "sem-legend-bar",
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-oval leg-exo"), "Latent Exogenous (X)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-oval leg-endo"), "Latent Endogenous (Y/M)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-rect"), "Observed"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-circle"), "Error (e) / Disturb. (d)"),
    shiny::tags$span(class = "sem-leg-sep", "|"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-line leg-load"), "Loading (=~)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-line leg-pos"), "Positive (~)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-line leg-neg"), "Negative (~)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-line leg-cov"), "Covariance (~~)"),
    shiny::tags$span(class = "sem-leg-item", shiny::tags$span(class = "leg-line leg-err"), "Error Arrow")
  )
}

sem_glossary_df <- function() {
  tibble::tibble(
    Term = c(
      "Latent Variable (Oval)",
      "Observed / Manifest (Rectangle)",
      "Exogenous Variable",
      "Endogenous Variable",
      "Error (e) vs. Disturbance (d)",
      "Factor Loading (=~)",
      "Structural Path (~)",
      "Covariance (~~)",
      "Direct / Indirect / Total Effect",
      "S vs. Sigma_hat (Residual)",
      "Identification (df)",
      "Heywood Case",
      "CR / AVE / HTMT"
    ),
    Plain_English_Meaning = c(
      "Hidden concept you cannot measure directly with one column (e.g., Stress, Visual ability). Drawn as an oval.",
      "Actual measured column in your spreadsheet (e.g., item1, x1). Drawn as a rectangle.",
      "A STARTING variable with NO structural arrows pointing into it (pure predictor). Can be either Latent OR Observed!",
      "An OUTCOME or MEDIATOR with at least one arrow pointing into it. Gets an R² and an error/disturbance circle. Can be Latent OR Observed!",
      "Unexplained variance left over. 'e' attaches to an observed rectangle; 'd' attaches to an endogenous latent oval.",
      "Arrow from a Latent oval to its Observed rectangles showing how well each item measures the construct.",
      "One-way arrow (X -> Y) representing a regression/causal effect.",
      "Curved dashed double-headed arrow (A <-> B) meaning two variables move together without claiming which causes which.",
      "Direct = X -> Y. Indirect (mediation) = X -> M -> Y (a * b). Total = Direct + Indirect.",
      "S = real covariance in your data. Sigma_hat = covariance your model predicts. Residual = (S - Sigma_hat); closer to 0 is better.",
      "df = sample moments - free parameters. df >= 0 is necessary but not sufficient; Gate C also runs a local rank check.",
      "Impossible result: negative variance or standardized loading > 1.05. Usually signals bad structure or small sample.",
      "CR >= 0.70 (reliability), AVE >= 0.50 (convergent validity), HTMT < 0.85/0.90 (discriminant validity)."
    )
  )
}

# --- 2.8 Clean Fixed-Coordinate SEM Path Diagram + Click-a-Node Event ---
make_static_path_diagram_gg <- function(par_tbl, lat_vars, obs_vars, exo_lat, endo_lat,
                                        r2_vec = NULL, show_numbers = TRUE, mode = "postfit", title = "SEM Path Diagram") {
  par_tbl <- plain_df(par_tbl)
  if (is.null(par_tbl) || nrow(par_tbl) == 0L || (length(lat_vars) == 0L && length(obs_vars) == 0L)) {
    return(ggplot2::ggplot() + ggplot2::theme_void() +
             ggplot2::annotate("text", x = 0, y = 0, label = "No model paths to draw yet.", size = 5, color = "#64748B"))
  }
  all_lvs <- unique(as.character(lat_vars))
  all_obs <- unique(as.character(obs_vars))
  ind_rows <- par_tbl[par_tbl$op == "=~", , drop = FALSE]
  endo_lvs <- unique(intersect(as.character(endo_lat), all_lvs))
  exo_lvs  <- unique(setdiff(all_lvs, endo_lvs))

  # Detect LGCM / shared-indicator structure for clean left-to-right flow
  ind_sets <- if (nrow(ind_rows) > 0L && length(all_lvs) >= 2L) split(as.character(ind_rows$rhs), as.character(ind_rows$lhs)) else list()
  is_shared_lgcm <- length(ind_sets) >= 2L && length(Reduce(intersect, ind_sets)) >= 2L

  nodes <- list()
  place <- function(id, cls, role, x, y) {
    id_c <- as.character(id)
    lbl <- if (nzchar(id_c)) id_c else "?"
    if (mode == "postfit" && !is.null(r2_vec) && id_c %in% names(r2_vec) && is.finite(r2_vec[[id_c]])) {
      lbl <- sprintf("%s\nR2=%.2f", id_c, r2_vec[[id_c]])
    }
    nodes[[length(nodes) + 1L]] <<- data.frame(id = id_c, label = lbl, cls = cls, role = role,
                                               x = as.numeric(x), y = as.numeric(y), stringsAsFactors = FALSE)
  }

  if (is_shared_lgcm) {
    wave_obs <- unique(as.character(ind_rows$rhs))
    wave_obs <- setdiff(wave_obs, all_lvs)
    cov_obs  <- setdiff(all_obs, wave_obs)
    ys_cov <- if (length(cov_obs) == 1L) 0 else seq(1.6, -1.6, length.out = length(cov_obs))
    for (k in seq_along(cov_obs)) place(cov_obs[k], "observed", "exo", 0.0, ys_cov[k])
    lv_ord <- c(exo_lvs, endo_lvs)
    ys_lv <- if (length(lv_ord) == 1L) 0 else seq(1.6, -1.6, length.out = length(lv_ord))
    for (k in seq_along(lv_ord)) place(lv_ord[k], "latent", if (lv_ord[k] %in% endo_lvs) "endo" else "exo", 3.3, ys_lv[k])
    ys_w <- if (length(wave_obs) == 1L) 0 else seq(2.6, -2.6, length.out = length(wave_obs))
    for (k in seq_along(wave_obs)) place(wave_obs[k], "observed", "endo", 6.8, ys_w[k])
  } else {
    lv_order <- c(exo_lvs, endo_lvs)
    n_lv <- length(lv_order)
    if (n_lv > 0L) {
      for (i in seq_along(exo_lvs)) {
        y_lv <- if (length(exo_lvs) == 1L) 0 else seq(2.2, -2.2, length.out = length(exo_lvs))[i]
        place(exo_lvs[i], "latent", "exo", 0.0, y_lv)
      }
      for (i in seq_along(endo_lvs)) {
        y_lv <- if (length(endo_lvs) == 1L) 0 else seq(2.2, -2.2, length.out = length(endo_lvs))[i]
        place(endo_lvs[i], "latent", "endo", 4.6, y_lv)
      }
    }
    placed_obs <- character()
    if (nrow(ind_rows) > 0L && n_lv > 0L) {
      nd_tmp <- dplyr::bind_rows(nodes)
      for (lv in lv_order) {
        lv_y <- nd_tmp$y[nd_tmp$id == lv][1]
        lv_x <- nd_tmp$x[nd_tmp$id == lv][1]
        my_obs <- setdiff(unique(as.character(ind_rows$rhs[ind_rows$lhs == lv])), c(placed_obs, all_lvs))
        if (length(my_obs) == 0L) next
        ox <- if (lv %in% endo_lvs) lv_x + 2.6 else lv_x - 2.6
        offs <- if (length(my_obs) == 1L) 0 else seq(0.88 * (length(my_obs) - 1) / 2, -0.88 * (length(my_obs) - 1) / 2, length.out = length(my_obs))
        for (k in seq_along(my_obs)) {
          place(my_obs[k], "observed", "endo", ox, lv_y + offs[k])
          placed_obs <- c(placed_obs, my_obs[k])
        }
      }
    }
    rem_obs <- setdiff(all_obs, placed_obs)
    if (length(rem_obs) > 0L) {
      ys <- if (length(rem_obs) == 1L) 0 else seq(2.0, -2.0, length.out = length(rem_obs))
      for (k in seq_along(rem_obs)) place(rem_obs[k], "observed", "exo", 2.3, ys[k])
    }
  }
  nd <- dplyr::bind_rows(nodes) %>% dplyr::distinct(.data$id, .keep_all = TRUE)

  sig_s <- function(p) {
    if (is.null(p) || !is.finite(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01) return("**")
    if (p < 0.05) return("*")
    ""
  }
  edge_df <- list()
  target_counts <- list()
  for (i in seq_len(nrow(par_tbl))) {
    r <- par_tbl[i, ]
    op_v <- as.character(r$op)
    if (!(op_v %in% c("=~", "~", "~~"))) next
    if (op_v == "~~" && as.character(r$lhs) == as.character(r$rhs)) next
    from_id <- as.character(if (op_v == "~") r$rhs else r$lhs)
    to_id   <- as.character(if (op_v == "~") r$lhs else r$rhs)
    if (!(from_id %in% nd$id && to_id %in% nd$id)) next
    p1 <- nd[nd$id == from_id, ][1, ]
    p2 <- nd[nd$id == to_id, ][1, ]

    is_fixed <- ("free" %in% names(r) && is.finite(r$free) && r$free == 0L) ||
                (!("se" %in% names(r) && is.finite(r$se) && r$se > 0) && op_v == "=~")
    val_est <- if ("est" %in% names(r) && is.finite(r$est)) as.numeric(r$est) else NA_real_
    val_std <- if ("std.all" %in% names(r) && is.finite(r$std.all)) as.numeric(r$std.all) else NA_real_
    val <- if (is_fixed && is.finite(val_est)) val_est else if (is.finite(val_std)) val_std else val_est
    p_v <- if ("pvalue" %in% names(r)) as.numeric(r$pvalue) else NA_real_

    lbl <- ""
    if (mode == "postfit" && isTRUE(show_numbers) && is.finite(val)) {
      lbl <- if (is_fixed) sprintf("%.2g (fix)", val) else sprintf("%.2f%s", val, sig_s(p_v))
    } else if (mode == "prefit" && isTRUE(show_numbers) && is_fixed && is.finite(val_est)) {
      lbl <- sprintf("%.2g (fix)", val_est)
    }

    tc_key <- paste(op_v, to_id, sep = "|")
    tc_n <- if (is.null(target_counts[[tc_key]])) 1L else target_counts[[tc_key]] + 1L
    target_counts[[tc_key]] <- tc_n
    t_frac <- if (op_v == "=~" && is_shared_lgcm) {
      c(0.70, 0.48, 0.32)[(match(from_id, unique(ind_rows$lhs)) - 1L) %% 3L + 1L]
    } else if (op_v == "~") {
      c(0.42, 0.58, 0.35, 0.65)[((tc_n - 1L) %% 4L) + 1L]
    } else {
      0.50
    }
    mx <- p1$x + t_frac * (p2$x - p1$x)
    my <- p1$y + t_frac * (p2$y - p1$y)
    if (op_v == "~~") {
      dx <- p2$x - p1$x; dy <- p2$y - p1$y; len <- sqrt(dx^2 + dy^2)
      if (len > 1e-6) { mx <- mx - 0.35 * (dy / len); my <- my + 0.35 * (dx / len) }
    }

    col_e <- if (op_v == "=~") "#1E293B" else if (op_v == "~~") "#4F46E5" else if (is.finite(val) && val < 0) "#DC2626" else "#047857"
    lty_e <- if (op_v == "~~") "dashed" else "solid"
    edge_df[[length(edge_df) + 1L]] <- data.frame(
      x1 = p1$x, y1 = p1$y, x2 = p2$x, y2 = p2$y,
      mx = mx, my = my, op = op_v, lbl = lbl, col = col_e, lty = lty_e, stringsAsFactors = FALSE
    )
  }
  ed <- if (length(edge_df) > 0L) dplyr::bind_rows(edge_df) else data.frame()
  ed <- trim_edges(ed, nd, 1.45, 0.58, 0.78)

  p <- ggplot2::ggplot() +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
                   plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 13, color = "#0F172A", margin = ggplot2::margin(b = 10))) +
    ggplot2::labs(title = title)

  if (nrow(ed) > 0L) {
    ed_str <- ed[ed$op %in% c("=~", "~"), , drop = FALSE]
    ed_cov <- ed[ed$op == "~~", , drop = FALSE]
    if (nrow(ed_str) > 0L) {
      p <- p + ggplot2::geom_segment(
        data = ed_str,
        ggplot2::aes(x = .data$x1, y = .data$y1, xend = .data$x2, yend = .data$y2, color = .data$col),
        arrow = grid::arrow(length = grid::unit(0.18, "cm"), type = "closed", ends = "last"),
        linewidth = 0.85, alpha = 0.88
      )
    }
    if (nrow(ed_cov) > 0L) {
      p <- p + ggplot2::geom_curve(
        data = ed_cov,
        ggplot2::aes(x = .data$x1, y = .data$y1, xend = .data$x2, yend = .data$y2),
        curvature = 0.30, linetype = "dashed", color = "#4F46E5", linewidth = 0.78,
        arrow = grid::arrow(length = grid::unit(0.15, "cm"), ends = "both", type = "closed")
      )
    }
    ed_lbl <- ed[nzchar(ed$lbl), , drop = FALSE]
    if (nrow(ed_lbl) > 0L) {
      p <- p + ggplot2::geom_label(
        data = ed_lbl, ggplot2::aes(x = .data$mx, y = .data$my, label = .data$lbl, color = .data$col),
        size = 2.55, fill = "#FFFFFF", label.size = 0.18, label.padding = grid::unit(0.11, "lines"), fontface = "bold"
      )
    }
  }

  nd_lat <- nd[nd$cls == "latent", , drop = FALSE]
  nd_obs <- nd[nd$cls == "observed", , drop = FALSE]
  if (nrow(nd_lat) > 0L) {
    nd_lat$fill <- ifelse(nd_lat$role == "endo", "#D1FAE5", "#DBEAFE")
    nd_lat$brd  <- ifelse(nd_lat$role == "endo", "#047857", "#1D4ED8")
    p <- p + ggplot2::geom_point(data = nd_lat, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$fill, color = .data$brd),
                                 shape = 21, size = 28, stroke = 1.5) +
      ggplot2::geom_text(data = nd_lat, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
                         size = 3.0, fontface = "bold", color = "#0F172A")
  }
  if (nrow(nd_obs) > 0L) {
    p <- p + ggplot2::geom_tile(data = nd_obs, ggplot2::aes(x = .data$x, y = .data$y),
                                width = 1.45, height = 0.58, fill = "#FFFFFF", color = "#334155", linewidth = 0.95) +
      ggplot2::geom_text(data = nd_obs, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
                         size = 2.75, fontface = "bold", color = "#0F172A")
  }
  x_pad <- 1.6; y_pad <- 1.0
  p + ggplot2::scale_color_identity() + ggplot2::scale_fill_identity() +
    ggplot2::coord_fixed(ratio = 0.78, xlim = c(min(nd$x) - x_pad, max(nd$x) + x_pad), ylim = c(min(nd$y) - y_pad, max(nd$y) + y_pad))
}

build_sem_visnetwork <- function(par_tbl, lat_vars, obs_vars, exo_lat, endo_lat, exo_obs, endo_obs,
                                 r2_vec = NULL, show_numbers = TRUE, click_input_id = NULL,
                                 extra_nodes = NULL, saved_positions = NULL, drag_input_id = NULL,
                                 mode = c("builder", "prefit", "postfit"), height_px = "540px") {
  mode <- match.arg(mode)

  if (is.null(par_tbl) || nrow(par_tbl) == 0 || (length(lat_vars) == 0 && length(obs_vars) == 0)) {
    if (!is.null(extra_nodes) && nrow(extra_nodes) > 0L) {
      fn_df <- data.frame(
        id = extra_nodes$id,
        label = paste0(extra_nodes$id, ifelse(!is.na(extra_nodes$value_label) & nzchar(trimws(extra_nodes$value_label)), paste0("\nval=", extra_nodes$value_label), "")),
        shape = extra_nodes$shape,
        x = as.numeric(extra_nodes$x),
        y = as.numeric(extra_nodes$y),
        color.background = ifelse(extra_nodes$shape == "ellipse", "#EFF6FF", "#F8FAFC"),
        color.border = "#64748B",
        borderWidth = 2,
        font.size = 13,
        font.color = "#334155",
        size = 24,
        stringsAsFactors = FALSE
      )
      return(
        visNetwork::visNetwork(nodes = fn_df, edges = data.frame(from = character(), to = character()), height = height_px, width = "100%") %>%
          visNetwork::visPhysics(enabled = FALSE) %>%
          visNetwork::visInteraction(navigationButtons = TRUE, dragNodes = TRUE, dragView = TRUE, zoomView = TRUE)
      )
    }
    return(
      visNetwork::visNetwork(
        nodes = data.frame(id = "empty", label = "Add a Latent Oval & Indicators on the left\\n(or drop a Free Block to sketch)",
                           shape = "box", color.background = "#F8FAFC", color.border = "#CBD5E1",
                           font.color = "#64748B", font.size = 15, x = 0, y = 0, fixed = TRUE, stringsAsFactors = FALSE),
        edges = data.frame(from = character(), to = character()), height = height_px, width = "100%"
      ) %>% visNetwork::visPhysics(enabled = FALSE) %>% visNetwork::visInteraction(dragNodes = TRUE, zoomView = TRUE)
    )
  }

  load_rows <- par_tbl %>% dplyr::filter(.data$op == "=~")
  obs_to_lat <- list()
  for (i in seq_len(nrow(load_rows))) {
    ov <- load_rows$rhs[i]; lv <- load_rows$lhs[i]
    if (is.null(obs_to_lat[[ov]])) obs_to_lat[[ov]] <- lv
  }

  nodes_list <- list()
  add_node <- function(id, label, shape, x, y, bg, border, fcolor, fsize = 14, size = 24, bwidth = 2.2) {
    nodes_list[[length(nodes_list) + 1L]] <<- data.frame(
      id = id, label = label, shape = shape, x = x, y = y,
      color.background = bg, color.border = border,
      color.highlight.background = bg, color.highlight.border = "#0F172A",
      borderWidth = bwidth, font.color = fcolor, font.size = fsize, size = size,
      stringsAsFactors = FALSE
    )
  }

  fmt_r2_label <- function(nm) {
    if (mode == "postfit" && isTRUE(show_numbers) && !is.null(r2_vec) && nm %in% names(r2_vec) && is.finite(r2_vec[[nm]])) {
      sprintf("%s\nR² = %.2f", nm, r2_vec[[nm]])
    } else nm
  }

  err_idx <- 0L; dist_idx <- 0L; y_step_obs <- 76; block_gap <- 100

  place_latent_side <- function(lvs, side = c("left", "right"), x_lat, x_obs, x_err) {
    side <- match.arg(side); if (length(lvs) == 0) return(invisible(NULL))
    block_counts <- vapply(lvs, function(lv) sum(unlist(obs_to_lat) == lv), integer(1))
    block_heights <- pmax(1L, block_counts) * y_step_obs
    total_h <- sum(block_heights) + block_gap * (length(lvs) - 1L); cur_top <- -total_h / 2
    for (k in seq_along(lvs)) {
      lv <- lvs[k]; inds <- names(obs_to_lat)[vapply(obs_to_lat, identical, logical(1), lv)]
      bh <- block_heights[k]; y_center <- cur_top + bh / 2
      if (side == "left") {
        add_node(lv, fmt_r2_label(lv), "ellipse", x_lat, y_center, "#DBEAFE", "#1D4ED8", "#1E3A8A", 16, 30, 2.5)
      } else {
        add_node(lv, fmt_r2_label(lv), "ellipse", x_lat, y_center, "#D1FAE5", "#047857", "#064E3B", 16, 30, 2.5)
        dist_idx <<- dist_idx + 1L
        add_node(paste0("d_", lv), paste0("d", dist_idx), "circle", x_lat, y_center - 86, "#FEF3C7", "#B45309", "#78350F", 10, 12, 1.7)
      }
      if (length(inds) > 0) {
        y_start <- y_center - ((length(inds) - 1L) * y_step_obs) / 2
        for (j in seq_along(inds)) {
          ov <- inds[j]; yv <- y_start + (j - 1L) * y_step_obs
          add_node(ov, fmt_r2_label(ov), "box", x_obs, yv, "#FFFFFF", "#1E293B", "#0F172A", 13, 22, 1.9)
          err_idx <<- err_idx + 1L
          add_node(paste0("e_", ov), paste0("e", err_idx), "circle", x_err, yv, "#FEFCE8", "#A16207", "#713F12", 10, 11, 1.5)
        }
      }
      cur_top <- cur_top + bh + block_gap
    }
  }

  if (length(endo_lat) > 0) {
    place_latent_side(exo_lat,  side = "left",  x_lat = -180, x_obs = -395, x_err = -520)
    place_latent_side(endo_lat, side = "right", x_lat =  215, x_obs =  430, x_err =  555)
  } else {
    place_latent_side(exo_lat,  side = "left",  x_lat = -35,  x_obs = -255, x_err = -380)
  }

  placed_ids <- if (length(nodes_list) > 0) vapply(nodes_list, function(d) d$id, character(1)) else character()
  orphan_obs <- setdiff(obs_vars, placed_ids)
  if (length(orphan_obs) > 0) {
    for (m in seq_along(orphan_obs)) {
      ov <- orphan_obs[m]; yv <- (m - (length(orphan_obs) + 1) / 2) * y_step_obs
      add_node(ov, fmt_r2_label(ov), "box", 0, yv, "#FFFFFF", "#1E293B", "#0F172A", 13, 22, 1.9)
      if (ov %in% endo_obs) {
        err_idx <<- err_idx + 1L
        add_node(paste0("e_", ov), paste0("e", err_idx), "circle", 115, yv, "#FEFCE8", "#A16207", "#713F12", 10, 11, 1.5)
      }
    }
  }

  nodes_df <- dplyr::bind_rows(nodes_list) %>% dplyr::distinct(.data$id, .keep_all = TRUE)

  sig_stars <- function(p) {
    if (is.null(p) || is.na(p)) return("")
    if (p < 0.001) return("***"); if (p < 0.01) return("**"); if (p < 0.05) return("*"); ""
  }

  edges_list <- list()
  add_edge <- function(from, to, label = "", arrows = "to", dashes = FALSE, color = "#1E293B", width = 2.0, smooth_flag = FALSE) {
    edges_list[[length(edges_list) + 1L]] <<- data.frame(
      from = from, to = to, label = label, arrows = arrows, dashes = dashes,
      color = color, width = width, font.size = 12, font.background = "#FFFFFF", font.strokeWidth = 0,
      smooth = isTRUE(smooth_flag), stringsAsFactors = FALSE
    )
  }

  for (i in seq_len(nrow(par_tbl))) {
    row <- par_tbl[i, ]; op <- row$op; lhs <- row$lhs; rhs <- row$rhs
    if (!(op %in% c("=~", "~", "~~"))) next
    if (!(lhs %in% nodes_df$id && rhs %in% nodes_df$id)) next
    val <- NA_real_
    if (mode == "postfit") val <- if ("std.all" %in% names(row) && is.finite(row$std.all)) row$std.all else if ("est" %in% names(row) && is.finite(row$est)) row$est else NA_real_
    lbl <- ""
    if (mode == "postfit" && isTRUE(show_numbers) && is.finite(val)) {
      lbl <- sprintf("%.2f%s", val, if ("pvalue" %in% names(row)) sig_stars(row$pvalue) else "")
    } else if (mode == "prefit" && isTRUE(show_numbers) && "free" %in% names(row) && row$free == 0 && "ustart" %in% names(row) && is.finite(row$ustart)) {
      lbl <- sprintf("%.0f", row$ustart)
    }
    eff_w <- if (mode == "postfit" && is.finite(val)) max(1.2, min(6.2, 1.0 + abs(val) * 5.0)) else 2.0
    if (op == "=~") add_edge(lhs, rhs, lbl, "to", FALSE, "#1E293B", eff_w)
    else if (op == "~") add_edge(rhs, lhs, lbl, "to", FALSE, if (mode == "postfit" && is.finite(val) && val < 0) "#DC2626" else "#047857", max(2.3, eff_w + 0.5))
    else if (op == "~~" && lhs != rhs) add_edge(lhs, rhs, lbl, "to;from", TRUE, "#4F46E5", max(1.4, eff_w * 0.8), TRUE)
    else if (op == "~~" && lhs == rhs && mode == "builder") add_edge(lhs, rhs, lbl, "to;from", TRUE, "#4F46E5", 1.8, FALSE)
  }

  for (id in nodes_df$id) {
    if (startsWith(id, "e_") || startsWith(id, "d_")) {
      tg <- sub("^[ed]_", "", id)
      if (tg %in% nodes_df$id) {
        lbl <- ""
        if (mode == "postfit" && isTRUE(show_numbers)) {
          vr <- par_tbl %>% dplyr::filter(.data$op == "~~", .data$lhs == tg, .data$rhs == tg)
          if (nrow(vr) > 0) {
            val <- if ("std.all" %in% names(vr) && is.finite(vr$std.all[1])) vr$std.all[1] else vr$est[1]
            if (is.finite(val)) lbl <- sprintf("%.2f", val)
          }
        }
        add_edge(id, tg, lbl, "to", FALSE, "#A16207", 1.3)
      }
    }
  }

  edges_df <- if (length(edges_list) > 0) dplyr::bind_rows(edges_list) else data.frame(from = character(), to = character())

  # Append unconnected drag-and-play blocks so they stay visible outside the model until wired up
  if (!is.null(extra_nodes) && nrow(extra_nodes) > 0L) {
    ex_keep <- extra_nodes[!(extra_nodes$id %in% nodes_df$id), , drop = FALSE]
    if (nrow(ex_keep) > 0L) {
      for (k in seq_len(nrow(ex_keep))) {
        val_txt <- if (!is.na(ex_keep$value_label[k]) && nzchar(trimws(ex_keep$value_label[k]))) paste0("\nval=", ex_keep$value_label[k]) else ""
        ex_row <- data.frame(
          id = ex_keep$id[k],
          label = paste0(ex_keep$id[k], val_txt),
          shape = ex_keep$shape[k],
          x = as.numeric(ex_keep$x[k]),
          y = as.numeric(ex_keep$y[k]),
          color.background = if (ex_keep$shape[k] == "ellipse") "#EFF6FF" else "#F8FAFC",
          color.border = "#64748B",
          borderWidth = 2,
          shapeProperties = NA,
          font.size = 13,
          font.color = "#334155",
          size = 24,
          stringsAsFactors = FALSE
        )
        # Align columns safely with nodes_df
        for (mc in setdiff(names(nodes_df), names(ex_row))) ex_row[[mc]] <- NA
        for (mc in setdiff(names(ex_row), names(nodes_df))) nodes_df[[mc]] <- NA
        nodes_df <- dplyr::bind_rows(nodes_df, ex_row[, names(nodes_df), drop = FALSE])
      }
    }
  }

  # Preserve exact dragged node positions from Tab 2 across Tab 4, Tab 5, and exports!
  if (!is.null(saved_positions) && length(saved_positions) > 0L && nrow(nodes_df) > 0L) {
    for (idx_p in seq_len(nrow(nodes_df))) {
      nid <- nodes_df$id[idx_p]
      if (!is.null(saved_positions[[nid]])) {
        nodes_df$x[idx_p] <- as.numeric(saved_positions[[nid]][1])
        nodes_df$y[idx_p] <- as.numeric(saved_positions[[nid]][2])
      }
    }
  }

  net <- visNetwork::visNetwork(nodes = nodes_df, edges = edges_df, height = height_px, width = "100%") %>%
    visNetwork::visPhysics(enabled = FALSE) %>%
    visNetwork::visEdges(smooth = list(enabled = TRUE, type = "curvedCW", roundness = 0.22)) %>%
    visNetwork::visInteraction(navigationButtons = TRUE, zoomView = TRUE, dragNodes = TRUE, dragView = TRUE)

  ev_args <- list()
  if (!is.null(click_input_id) && nzchar(click_input_id)) {
    ev_args$selectNode <- sprintf("function(params) { Shiny.setInputValue('%s', params.nodes.length ? params.nodes[0] : null, {priority: 'event'}); }", click_input_id)
    ev_args$deselectNode <- ev_args$selectNode
  }
  if (!is.null(drag_input_id) && nzchar(drag_input_id)) {
    ev_args$dragEnd <- sprintf("function(params) { if (params.nodes && params.nodes.length > 0) { var pos = this.getPositions(params.nodes); Shiny.setInputValue('%s', pos, {priority: 'event'}); } }", drag_input_id)
  }
  if (length(ev_args) > 0L) {
    net <- do.call(visNetwork::visEvents, c(list(graph = net), ev_args))
  }
  net
}

# --- 2.9 Visual Block Strip Cards (Tagged with Exogenous / Endogenous!) ---
render_latent_card_ui <- function(lv_name, indicators_vec, is_endo = FALSE) {
  inds <- trimws(indicators_vec); inds <- inds[nzchar(inds)]
  fill_ov <- if (is_endo) "#D1FAE5" else "#DBEAFE"
  brd_ov  <- if (is_endo) "#047857" else "#1D4ED8"
  txt_ov  <- if (is_endo) "#064E3B" else "#1E3A8A"
  role_lbl <- if (is_endo) "ENDOG." else "EXOG."
  shiny::tags$div(
    class = "sem-block-strip",
    shiny::tags$span(class = "sem-ellipse-pill", style = sprintf("background:%s; border-color:%s; color:%s;", fill_ov, brd_ov, txt_ov), lv_name),
    shiny::tags$span(class = "badge", style = sprintf("background:%s; color:%s; font-size:0.65rem;", fill_ov, txt_ov), role_lbl),
    shiny::tags$span(class = "sem-arrow-sym", "→"),
    shiny::tags$div(class = "d-flex flex-wrap gap-1 align-items-center", lapply(inds, function(v) shiny::tags$span(class = "sem-rect-pill", v)))
  )
}

render_struct_card_ui <- function(predictors_str, outcome_str) {
  preds <- trimws(unlist(strsplit(predictors_str, "\\+")))
  shiny::tags$div(
    class = "sem-block-strip",
    shiny::tags$div(class = "d-flex flex-wrap gap-1 align-items-center", lapply(preds, function(p) shiny::tags$span(class = "sem-rect-pill border-primary text-primary", p))),
    shiny::tags$span(class = "sem-arrow-sym text-success", "→"),
    shiny::tags$span(class = "sem-ellipse-pill", style = "background:#D1FAE5; border-color:#047857; color:#064E3B;", outcome_str)
  )
}

render_cov_card_ui <- function(var_a, var_b) {
  shiny::tags$div(
    class = "sem-block-strip",
    shiny::tags$span(class = "sem-rect-pill", style = "border-color:#4F46E5; color:#312E81;", var_a),
    shiny::tags$span(class = "sem-arrow-sym", style = "color:#4F46E5;", "↔"),
    shiny::tags$span(class = "sem-rect-pill", style = "border-color:#4F46E5; color:#312E81;", var_b)
  )
}

# --- 2.10 Heywood, 2D ggplot2 & 3D plotly Builders ---
pick_fit <- function(all_fm, want) {
  key <- vapply(want, function(m) {
    for (k in c(paste0(m, c(".robust", ".scaled", "")), paste0(m, "_lisrel"))) if (k %in% names(all_fm) && is.finite(all_fm[[k]])) return(k)
    NA_character_
  }, character(1))
  val <- stats::setNames(vapply(key, function(k) if (is.na(k)) NA_real_ else as.numeric(all_fm[[k]]), numeric(1)), want)
  attr(val, "version") <- unname(ifelse(is.na(key), "n/a", ifelse(grepl("\\.robust$", key), "robust", ifelse(grepl("\\.scaled$", key), "scaled", "standard"))))
  val
}

check_heywood_cases <- function(fit) {
  pe <- plain_df(lavaan::parameterEstimates(fit, standardized = TRUE))
  vars_tbl <- pe %>% dplyr::filter(.data$op == "~~", .data$lhs == .data$rhs) %>%
    dplyr::mutate(Flag = dplyr::case_when(!is.finite(.data$est) ~ "NON-FINITE VARIANCE", .data$est < 0 ~ "HEYWOOD (Negative Variance)", TRUE ~ "OK"))
  load_flags <- pe %>% dplyr::filter(.data$op == "=~") %>%
    dplyr::mutate(Flag = dplyr::case_when(
      !is.finite(.data$std.all) ~ "NON-FINITE LOADING",
      abs(.data$std.all) > 1.05 ~ "HEYWOOD (|std.loading| > 1.05)",
      abs(.data$std.all) > 1.00 ~ "REVIEW (1.00 < |std.loading| <= 1.05)",
      TRUE ~ "OK"
    ))
  flagged <- dplyr::bind_rows(vars_tbl %>% dplyr::filter(.data$Flag != "OK"), load_flags %>% dplyr::filter(.data$Flag != "OK"),
                              flag_improper_solution(plain_df(lavaan::standardizedSolution(fit)), fit))
  list(has_heywood = nrow(flagged) > 0, flagged_tbl = flagged)
}

make_residual_heatmap_gg <- function(res_mat) {
  if (is.null(res_mat) || !is.matrix(res_mat) || nrow(res_mat) == 0) return(ggplot2::ggplot() + ggplot2::theme_void())
  df_long <- as.data.frame(as.table(res_mat)); names(df_long) <- c("Var1", "Var2", "Residual")
  lim <- max(0.05, max(abs(df_long$Residual), na.rm = TRUE))
  ggplot2::ggplot(df_long, ggplot2::aes(x = .data$Var1, y = .data$Var2, fill = .data$Residual)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", .data$Residual)), size = 2.8, color = "#0F172A") +
    ggplot2::scale_fill_gradient2(low = "#1D4ED8", mid = "#FFFFFF", high = "#B91C1C", midpoint = 0, limits = c(-lim, lim)) +
    ggplot2::labs(title = "Residual Covariance Heatmap (S - Sigma_hat)", x = NULL, y = NULL, fill = "S - Sigma") +
    ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

make_fit_indices_gg <- function(fit_df) {
  if (is.null(fit_df) || nrow(fit_df) == 0) return(ggplot2::ggplot() + ggplot2::theme_void())
  plot_df <- fit_df %>%
    dplyr::filter(.data$Metric %in% c("CFI", "TLI", "RMSEA", "SRMR")) %>%
    dplyr::mutate(
      Metric = factor(.data$Metric, levels = rev(c("CFI", "TLI", "RMSEA", "SRMR"))),
      Target_Good = dplyr::case_when(.data$Metric %in% c("CFI", "TLI") ~ 0.95, .data$Metric == "SRMR" ~ 0.08, TRUE ~ 0.06),
      Quality = dplyr::case_when(
        .data$Metric %in% c("CFI", "TLI") & .data$Value >= 0.95 ~ "Good",
        .data$Metric %in% c("CFI", "TLI") & .data$Value >= 0.90 ~ "Acceptable",
        .data$Metric == "RMSEA" & .data$Value <= 0.06 ~ "Good",
        .data$Metric == "RMSEA" & .data$Value <= 0.08 ~ "Acceptable",
        .data$Metric == "SRMR" & .data$Value <= 0.08 ~ "Good",
        .data$Metric == "SRMR" & .data$Value <= 0.10 ~ "Acceptable",
        TRUE ~ "Needs Review"
      )
    )
  ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$Metric, y = .data$Value, fill = .data$Quality)) +
    ggplot2::geom_col(width = 0.58) +
    ggplot2::geom_point(ggplot2::aes(y = .data$Target_Good), shape = 18, size = 3.5, color = "#0F172A") +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", .data$Value)), hjust = -0.15, size = 3.5) +
    ggplot2::coord_flip(ylim = c(0, 1.12)) +
    ggplot2::scale_fill_manual(values = c("Good" = "#047857", "Acceptable" = "#D97706", "Needs Review" = "#B91C1C")) +
    ggplot2::labs(title = "Global Fit Indices vs. Good-Fit Benchmarks", x = NULL, y = "Index Value", fill = "Status") +
    ggplot2::theme_minimal(base_size = 11)
}

make_loading_forest_gg <- function(std_load_df) {
  if (is.null(std_load_df) || nrow(std_load_df) == 0) return(ggplot2::ggplot() + ggplot2::theme_void())
  plot_df <- std_load_df %>% dplyr::mutate(Path = paste0(.data$lhs, " =~ ", .data$rhs))
  ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$est.std, y = stats::reorder(.data$Path, .data$est.std), color = .data$lhs)) +
    ggplot2::geom_vline(xintercept = c(0.4, 0.7), linetype = "dashed", color = "#94A3B8") +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = .data$ci.lower, xmax = .data$ci.upper), height = 0.25, linewidth = 0.8) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::labs(title = "Standardized Factor Loadings (95% CI)", x = "std.all", y = NULL, color = "Latent") +
    ggplot2::theme_minimal(base_size = 11)
}

make_residual_surface_3d <- function(res_mat) {
  if (is.null(res_mat) || !is.matrix(res_mat) || nrow(res_mat) < 2) return(plotly::plotly_empty() %>% plotly::layout(title = "Fit SEM first."))
  abs_mat <- abs(res_mat); vnames <- rownames(abs_mat)
  plotly::plot_ly(x = vnames, y = vnames, z = abs_mat, type = "surface", colorscale = "Viridis") %>%
    plotly::layout(title = "3D Absolute Residual Surface |S - Sigma_hat|",
                   scene = list(xaxis = list(title = "Variable"), yaxis = list(title = "Variable"), zaxis = list(title = "|S - Sigma|")))
}

make_factor_scatter_3d <- function(fit, std_load_df) {
  if (is.null(fit)) return(plotly::plotly_empty() %>% plotly::layout(title = "Fit SEM first."))
  fscores <- tryCatch(as.data.frame(lavaan::lavPredict(fit)), error = function(e) NULL)
  if (!is.null(fscores) && ncol(fscores) >= 3 && nrow(fscores) >= 3) {
    fn <- names(fscores)
    return(
      plotly::plot_ly(data = fscores,
                      x = stats::as.formula(paste0("~`", fn[1], "`")),
                      y = stats::as.formula(paste0("~`", fn[2], "`")),
                      z = stats::as.formula(paste0("~`", fn[3], "`")),
                      type = "scatter3d", mode = "markers",
                      marker = list(size = 4, opacity = 0.78, color = fscores[[fn[1]]], colorscale = "Portland")) %>%
        plotly::layout(title = sprintf("3D Factor Scores (%s, %s, %s)", fn[1], fn[2], fn[3]),
                       scene = list(xaxis = list(title = fn[1]), yaxis = list(title = fn[2]), zaxis = list(title = fn[3])))
    )
  }
  if (!is.null(std_load_df) && nrow(std_load_df) > 0) {
    df_p <- std_load_df %>% dplyr::mutate(Path = paste0(.data$lhs, "=~", .data$rhs), z_abs = ifelse(is.finite(.data$z), abs(.data$z), 0), r2_proxy = .data$est.std^2)
    return(
      plotly::plot_ly(data = df_p, x = ~est.std, y = ~r2_proxy, z = ~z_abs, color = ~lhs, text = ~Path,
                      type = "scatter3d", mode = "markers+text", marker = list(size = 6, opacity = 0.88)) %>%
        plotly::layout(title = "3D Loading Diagnostics (factor scores need >= 3 latents and a single-dataset fit)",
                       scene = list(xaxis = list(title = "Std. Loading"), yaxis = list(title = "Loading^2"), zaxis = list(title = "|z|")))
    )
  }
  plotly::plotly_empty()
}

# --- 2.11 Standalone Reproducible Script Generator (sem_run_locked.R) ---
esc_str <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0))
  xc <- as.character(x)
  xc[is.na(xc)] <- ""
  xc <- gsub("\\", "\\\\", xc, fixed = TRUE)
  xc <- gsub('"', '\\"', xc, fixed = TRUE)
  xc <- gsub("\r", "", xc)
  xc
}

fmt_r_char_vec <- function(x) {
  if (is.null(x) || length(x) == 0L) return("character(0)")
  paste0("c(", paste0('"', esc_str(x), '"', collapse = ", "), ")")
}

generate_locked_r_script <- function(
    data_filename, latent_tbl, compiled_syntax, nested_syntax,
    estimator, missing_opt, mice_m, mice_maxit,
    miss_thresh_pct, maha_alpha, mi_cutoff, out_dir,
    na_strings = parse_na_codes(), ordinal_vars = character(),
    ord_mice_method = "polr", allow_listwise_drop = FALSE,
    mi_history_tbl = NULL, seed = 20261226L, fit_recipe = NULL, use_mi_locked = NULL, boot_meta = NULL
) {
  bracket_lines <- if (!is.null(latent_tbl) && nrow(latent_tbl) > 0) {
    vapply(seq_len(nrow(latent_tbl)), function(i) {
      paste0("#   ", format_bracketed_card(latent_tbl$latent[i], unlist(strsplit(latent_tbl$indicators[i], ","))))
    }, character(1))
  } else "#   (none)"

  mi_log_lines <- if (!is.null(mi_history_tbl) && nrow(mi_history_tbl) > 0) {
    c("# Kept Modification Indices & Theoretical Reasons:",
      vapply(seq_len(nrow(mi_history_tbl)), function(i) {
        sprintf("#   %s | Reason: %s", mi_history_tbl$Change[i], mi_history_tbl$Theoretical_Reason[i])
      }, character(1)))
  } else "# Kept Modification Indices: (none)"

  syn_lines <- unlist(strsplit(if (is.null(compiled_syntax)) "" else as.character(compiled_syntax), "\n"))
  if (length(syn_lines) == 0L) syn_lines <- ""
  nest_lines <- unlist(strsplit(if (is.null(nested_syntax)) "" else as.character(nested_syntax), "\n"))
  if (length(nest_lines) == 0L) nest_lines <- ""

  # One source of truth: the locked script runs the app's own statistical functions
  helper_names <- c("compute_cronbach_alpha", "compute_fornell_larcker_matrix", "generate_apa_report", "pick_fit", "trim_edges", "compute_mardia_guarded", "compute_mahalanobis_audit", "plain_df", "as_num", "restore_numeric_cols", "find_id_like_cols", "get_vcov_plain", "min_cor_eig",
                    "flag_improper_solution", "check_ordinal_estimator", "resolve_missing_for_lavaan",
                    "calc_mode", "calc_skew", "recommend_imputation_algorithm", "build_imputation_plan",
                    "generate_imputation_profile", "coerce_ordinal_cols", "run_hitl_mice_engine", "run_littles_mcar_fast",
                    "compute_cr_ave", "compute_htmt_matrix", "compute_mediation_effects", "compute_hypothesis_table", "mi_fit_measures", "model_df", "check_local_identification", "growth_factors", "prepare_growth_syntax", "mi_residuals", "audit_exogenous_moments", "compute_fit_matrix_sanity")
  helper_code <- unlist(lapply(helper_names, function(nm) {
    c(paste0(nm, " <- ", paste(deparse(get(nm), width.cutoff = 100L), collapse = "\n")), "")
  }))

  paste(
    c(
      "# ==============================================================================",
      "#  sem_run_locked.R  —  HARD-LOCKED REPRODUCIBLE SEM EXECUTION SCRIPT",
      sprintf("#  Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      "# ==============================================================================",
      "",
      "CONFIG <- list(",
      sprintf('  data_path           = "%s", # Falls back to file.choose() interactively if missing', esc_str(data_filename)[1]),
      sprintf('  out_dir             = "%s",', esc_str(out_dir)[1]),
      sprintf("  seed                = %dL,", as.integer(seed)),
      sprintf('  estimator           = "%s",', esc_str(estimator)[1]),
      sprintf('  missing_handling    = "%s",', esc_str(missing_opt)[1]),
      sprintf("  mice_m              = %dL,", as.integer(mice_m)),
      sprintf("  mice_maxit          = %dL,", as.integer(mice_maxit)),
      sprintf("  na_strings          = %s,", fmt_r_char_vec(na_strings)),
      sprintf("  ordinal_vars        = %s,", fmt_r_char_vec(ordinal_vars)),
      sprintf('  ord_mice_method     = "%s",', esc_str(ord_mice_method)[1]),
      sprintf("  allow_listwise_drop = %s,", ifelse(isTRUE(allow_listwise_drop), "TRUE", "FALSE")),
      sprintf("  miss_thresh_pct     = %.2f,", as.numeric(miss_thresh_pct)),
      sprintf("  maha_alpha          = %.5f,", as.numeric(maha_alpha)),
      sprintf("  mi_cutoff           = %.2f,", as.numeric(mi_cutoff)),
      sprintf("  boot_r              = %s,", if (!is.null(boot_meta) && !is.null(boot_meta$R)) paste0(as.integer(boot_meta$R), "L") else "NULL"),
      sprintf("  boot_seed           = %s,", if (!is.null(boot_meta) && !is.null(boot_meta$iseed)) paste0(as.integer(boot_meta$iseed), "L") else "20261226L"),
      sprintf('  ref_lavaan_ver      = "%s",', as.character(tryCatch(utils::packageVersion("lavaan"), error = function(e) "unknown"))),
      sprintf('  ref_lavaan_mi_ver   = "%s"', as.character(tryCatch(utils::packageVersion("lavaan.mi"), error = function(e) "unknown"))),
      ")",
      "",
      "set.seed(CONFIG$seed)",
      "dir.create(CONFIG$out_dir, recursive = TRUE, showWarnings = FALSE)",
      "",
      "req_pkgs <- c('data.table', 'tidyverse', 'janitor', 'readxl', 'jsonlite', 'lavaan', 'lavaan.mi', 'mice', 'naniar', 'openxlsx', 'ggplot2')",
      "miss_pkgs <- req_pkgs[!(req_pkgs %in% rownames(installed.packages()))]",
      "if (length(miss_pkgs) > 0) install.packages(miss_pkgs, repos = 'https://cloud.r-project.org/')",
      "suppressPackageStartupMessages(lapply(req_pkgs, library, character.only = TRUE))",
      "cur_lv <- as.character(utils::packageVersion('lavaan')); cur_lmi <- as.character(utils::packageVersion('lavaan.mi'))",
      "if (!identical(cur_lv, CONFIG$ref_lavaan_ver)) warning(sprintf('Version mismatch: lavaan %s vs locked %s', cur_lv, CONFIG$ref_lavaan_ver))",
      "if (!identical(cur_lmi, CONFIG$ref_lavaan_mi_ver)) warning(sprintf('Version mismatch: lavaan.mi %s vs locked %s', cur_lmi, CONFIG$ref_lavaan_mi_ver))",
      "",
      "# --- Statistical functions copied verbatim from the app ---",
      helper_code,
      "# Bracketed Latent Definitions Locked from Visual Builder:",
      bracket_lines,
      "",
      mi_log_lines,
      "",
      "model_syntax <- paste(c(",
      paste0('  "', esc_str(syn_lines), '"', collapse = ",\n"),
      "), collapse = '\n')",
      "",
      "nested_syntax <- paste(c(",
      if (nzchar(trimws(paste(nest_lines, collapse = "")))) paste0('  "', esc_str(nest_lines), '"', collapse = ",\n") else '  ""',
      "), collapse = '\n')",
      "",
      "data_file <- CONFIG$data_path",
      "if (!file.exists(data_file)) {",
      "  cmd_a <- commandArgs(trailingOnly = FALSE); f_arg <- grep('^--file=', cmd_a, value = TRUE)",
      "  script_dir <- if (length(f_arg) > 0L) dirname(normalizePath(sub('^--file=', '', f_arg[1L]), mustWork = FALSE)) else getwd()",
      "  cand_f <- file.path(script_dir, CONFIG$data_path)",
      "  if (file.exists(cand_f)) data_file <- cand_f",
      "}",
      "if (!file.exists(data_file)) { if (interactive()) data_file <- file.choose() else stop('Data file not found: ', data_file) }",
      "ext <- tolower(tools::file_ext(data_file))",
      "df_raw <- switch(ext,",
      "  csv  = as.data.frame(data.table::fread(data_file, data.table = FALSE, na.strings = CONFIG$na_strings)),",
      "  tsv  = as.data.frame(data.table::fread(data_file, sep = '\t', data.table = FALSE, na.strings = CONFIG$na_strings)),",
      "  txt  = as.data.frame(data.table::fread(data_file, data.table = FALSE, na.strings = CONFIG$na_strings)),",
      "  xlsx = as.data.frame(readxl::read_excel(data_file, na = CONFIG$na_strings)),",
      "  xls  = as.data.frame(readxl::read_excel(data_file, na = CONFIG$na_strings)),",
      "  rds  = as.data.frame(readRDS(data_file)),",
      "  sav  = as.data.frame(haven::zap_labels(haven::read_sav(data_file))),",
      "  dta  = as.data.frame(haven::zap_labels(haven::read_dta(data_file))),",
      "  json = as.data.frame(jsonlite::fromJSON(data_file, flatten = TRUE)),",
      "  stop('Unsupported extension: ', ext)",
      ")",
      "df_proc <- janitor::clean_names(df_raw)",
      "",
      "pt_raw <- lavaan::lavaanify(model_syntax, auto = TRUE, model.type = 'sem')",
      "lat_vars <- unique(pt_raw$lhs[pt_raw$op == '=~'])",
      "obs_vars <- setdiff(unique(c(pt_raw$rhs[pt_raw$op == '=~'], pt_raw$lhs[pt_raw$op == '~'], pt_raw$rhs[pt_raw$op == '~'], pt_raw$lhs[pt_raw$op == '~~'], pt_raw$rhs[pt_raw$op == '~~'])), lat_vars)",
      "if (length(setdiff(obs_vars, names(df_proc))) > 0) stop('GATE A FAILED — Missing columns.')",
      "if (any(sapply(df_proc[, obs_vars, drop = FALSE], function(x) mean(is.na(x)) * 100) > CONFIG$miss_thresh_pct)) stop('GATE A FAILED — Threshold exceeded.')",
      "ord_use <- intersect(CONFIG$ordinal_vars, obs_vars)",
      "has_na <- any(is.na(df_proc[, obs_vars, drop = FALSE]))",
      "",
      sprintf("use_mi <- %s && identical(CONFIG$missing_handling, 'mice_hitl') && has_na", ifelse(isFALSE(use_mi_locked), "FALSE", "TRUE")),
      "check_ordinal_estimator(CONFIG$estimator, ord_use)",
      "imp_list <- NULL",
      "if (use_mi) {",
      "  mice_out <- run_hitl_mice_engine(df_proc, m = CONFIG$mice_m, maxit = CONFIG$mice_maxit, seed = CONFIG$seed, ordinal_vars = CONFIG$ordinal_vars, ord_mice_method = CONFIG$ord_mice_method)",
      "  imp_list <- lapply(mice_out$imp_list, function(d) as.data.frame(coerce_ordinal_cols(restore_numeric_cols(d, df_proc, ord_use), ord_use)))",
      "  df_check <- imp_list[[1L]]",
      "} else {",
      "  if (identical(CONFIG$missing_handling, 'listwise') && has_na) {",
      "    n_drop <- sum(!stats::complete.cases(df_proc[, obs_vars, drop = FALSE]))",
      "    if (!isTRUE(CONFIG$allow_listwise_drop)) stop(sprintf('BLOCKED: listwise deletion would drop %d rows.', n_drop))",
      "    warning(sprintf('Listwise deletion dropping %d of %d rows.', n_drop, nrow(df_proc)))",
      "  }",
      "  df_check <- as.data.frame(coerce_ordinal_cols(df_proc, ord_use))",
      "}",
      "",
      "df_num <- as.data.frame(lapply(df_check[, obs_vars, drop = FALSE], as_num))",
      "min_ev_pair <- min_cor_eig(df_num)",
      "cc_num <- df_num[stats::complete.cases(df_num), , drop = FALSE]",
      "min_ev_cc <- if (nrow(cc_num) >= ncol(df_num) + 1L) min_cor_eig(cc_num) else NA_real_",
      "if ((!is.finite(min_ev_pair) || min_ev_pair <= 1e-8) && (is.finite(min_ev_cc) && min_ev_cc > 1e-8) && any(is.na(df_num))) {",
      "  min_ev <- min_ev_cc; warning('Pairwise cov non-PD due to missingness pattern; complete-case S is PD.')",
      "} else {",
      "  min_ev <- if (any(is.na(df_num)) && is.finite(min_ev_cc)) min_ev_cc else min_ev_pair",
      "}",
      "if (!is.finite(min_ev) || min_ev <= 1e-8) stop('GATE B FAILED — Non-PD covariance matrix S.')",
      "",
      "x_vars <- lavaan::lavNames(pt_raw, 'ov.x')",
      "x_miss <- length(x_vars) > 0 && any(is.na(df_proc[, x_vars, drop = FALSE]))",
      "miss_use <- resolve_missing_for_lavaan(CONFIG$estimator, CONFIG$missing_handling, has_na, x_miss)",
      "if (!has_na) miss_use <- 'listwise'  # match the app: complete data needs no FIML",
      "is_gm <- length(growth_factors(pt_raw)) > 0",
      "model_fit <- if (is_gm) prepare_growth_syntax(model_syntax) else model_syntax",
      "engine <- if (is_gm) lavaan::growth else lavaan::sem",
      "engine_mi <- if (is_gm) lavaan.mi::growth.mi else lavaan.mi::sem.mi",
      "if (is_gm && nzchar(trimws(nested_syntax))) nested_syntax <- prepare_growth_syntax(nested_syntax)",
      "skel_args <- list(model = model_fit, data = df_check, estimator = CONFIG$estimator, missing = miss_use, do.fit = FALSE)",
      "if (length(ord_use) > 0) skel_args$ordered <- ord_use",
      "fit_skel <- do.call(engine, skel_args)",
      "df_lav <- model_df(fit_skel)",
      "if (!is.na(df_lav) && df_lav < 0) stop('GATE C FAILED — Under-identified (df < 0).')",
      "rank_chk <- check_local_identification(fit_skel, skel_args, engine = engine)",
      "if (!is.null(rank_chk) && !rank_chk$full) stop(sprintf('GATE C FAILED — Not locally identified (rank %d < %d parameters).', rank_chk$rank, rank_chk$npar))",
      "",
      "if (use_mi) {",
      "  fit_args <- list(model = model_fit, data = imp_list, estimator = CONFIG$estimator)",
      "  if (length(ord_use) > 0) fit_args$ordered <- ord_use",
      "  fit <- do.call(engine_mi, fit_args)",
      "  if (!all(vapply(fit@convergence, function(z) isTRUE(z[['converged']]), logical(1)))) stop('FIT FAILED — Not all imputations converged.')",
      "  fm <- mi_fit_measures(fit)",
      "  std_sol <- plain_df(lavaan.mi::standardizedSolution.mi(fit))",
      "  pe_df <- plain_df(lavaan.mi::parameterEstimates.mi(fit, standardized = TRUE))",
      "  mr <- mi_residuals(fit); Sigma_hat <- mr$Sigma; S_obs <- mr$S; Res_mat <- mr$raw; Res_cor <- mr$cor",
      "  if (nzchar(trimws(nested_syntax))) {",
      "    n_args <- list(model = nested_syntax, data = imp_list, estimator = CONFIG$estimator)",
      "    if (length(ord_use) > 0) n_args$ordered <- ord_use",
      "    fit_n <- do.call(engine_mi, n_args)",
      "    readr::write_csv(plain_df(lavaan.mi::lavTestLRT.mi(fit, h1 = fit_n)), file.path(CONFIG$out_dir, 'nested_model_lrt.csv'))",
      "  }",
      "} else {",
      "  fit_args <- list(model = model_fit, data = df_check, estimator = CONFIG$estimator, missing = miss_use)",
      "  if (length(ord_use) > 0) fit_args$ordered <- ord_use",
      if (!is.null(fit_recipe)) c(paste0("  fit_args <- ", paste(deparse(fit_recipe, control = "all"), collapse = "\n")),
                                  "  fit_args$data <- df_check"),
      "  fit <- do.call(engine, fit_args)",
      "  if (!lavaan::lavInspect(fit, 'converged')) stop('FIT FAILED — Did not converge.')",
      "  fm <- lavaan::fitMeasures(fit)",
      "  std_sol <- plain_df(lavaan::standardizedSolution(fit))",
      "  pe_df <- plain_df(lavaan::parameterEstimates(fit, standardized = TRUE))",
      "  S_raw <- lavaan::lavInspect(fit, 'sampstat')$cov",
      "  Sig_raw <- lavaan::lavInspect(fit, 'implied')$cov",
      "  cmn_v <- intersect(rownames(S_raw), rownames(Sig_raw))",
      "  S_obs <- if (length(cmn_v) > 0) S_raw[cmn_v, cmn_v, drop = FALSE] else S_raw",
      "  Sigma_hat <- if (length(cmn_v) > 0) Sig_raw[cmn_v, cmn_v, drop = FALSE] else Sig_raw",
      "  Res_mat <- tryCatch(unclass(lavaan::lavResiduals(fit, type = 'raw')$cov), error = function(e) S_obs - Sigma_hat)",
      "  Res_cor <- tryCatch(unclass(lavaan::lavResiduals(fit, type = 'cor')$cov), error = function(e) matrix(numeric(), 0, 0))",
      "  if (nzchar(trimws(nested_syntax))) {",
      "    n_args <- list(model = nested_syntax, data = df_check, estimator = CONFIG$estimator, missing = miss_use)",
      "    if (length(ord_use) > 0) n_args$ordered <- ord_use",
      "    fit_n <- do.call(engine, n_args)",
      "    readr::write_csv(plain_df(lavaan::lavTestLRT(fit, fit_n)), file.path(CONFIG$out_dir, 'nested_model_lrt.csv'))",
      "  }",
      "}",
      "# --- Full Standalone Audits: MCAR, Gate A, Gate B, Gate C, Heywood, CR/AVE, Hypothesis Table & Audit Log ---",
      "audit_entries <- list()",
      "add_aud <- function(st, ac, dt, src='locked_script') audit_entries[[length(audit_entries)+1L]] <<- data.frame(Timestamp=format(Sys.time(),'%Y-%m-%d %H:%M:%S'), Stage=st, Action=ac, Details=dt, Source=src, stringsAsFactors=FALSE)",
      "add_aud('DATA', 'Ingested dataset', sprintf('%s (N=%d, p=%d)', basename(data_file), nrow(df_raw), ncol(df_raw)))",
      "mc <- run_littles_mcar_fast(df_proc); readr::write_csv(mc, file.path(CONFIG$out_dir, 'mcar_test.csv')); add_aud('MCAR', 'Completed', paste(mc$Scope, '|', mc$Interpretation))",
      "ga_tbl <- data.frame(Indicator=obs_vars, N_Missing=sapply(obs_vars, function(v) sum(is.na(df_proc[[v]]))), Missing_Pct=round(sapply(obs_vars, function(v) mean(is.na(df_proc[[v]]))*100), 2), stringsAsFactors=FALSE)",
      "readr::write_csv(ga_tbl, file.path(CONFIG$out_dir, 'gate_a_schema.csv')); add_aud('GATE_A', 'PASSED', sprintf('%d indicators', length(obs_vars)))",
      "gb_univ <- data.frame(Indicator=obs_vars, Mean=round(sapply(df_num, mean, na.rm=TRUE),3), SD=round(sapply(df_num, stats::sd, na.rm=TRUE),3), stringsAsFactors=FALSE)",
      "mardia_s <- compute_mardia_guarded(df_num); maha_s <- compute_mahalanobis_audit(df_num, alpha = CONFIG$maha_alpha)",
      "m_nn_s <- any(mardia_s$Status == 'NON-NORMAL', na.rm = TRUE)",
      "gb_st_s <- if (m_nn_s && CONFIG$estimator %in% c('MLR','MLM','WLSMV','DWLS','ULS')) sprintf('WARN (non-normal, %s active)', CONFIG$estimator) else if (m_nn_s) 'WARN (non-normal, consider MLR)' else if (maha_s$n_bonf > 0 || maha_s$n_fdr > 0 || maha_s$n_p05 > 0) 'WARN (outliers flagged)' else 'PASS'",
      "readr::write_csv(gb_univ, file.path(CONFIG$out_dir, 'gate_b_univariate.csv')); add_aud('GATE_B', gb_st_s, sprintf('min_eig=%.5g | Maha(at_cutoff=%d, p<.05=%d, Bonf=%d, FDR=%d)', min_ev, maha_s$n_flagged, maha_s$n_p05, maha_s$n_bonf, maha_s$n_fdr))",
      "readr::write_csv(data.frame(df_lavaan=as.numeric(df_lav), n_obs=length(obs_vars), ordinal_n=length(ord_use)), file.path(CONFIG$out_dir, 'gate_c_identification.csv')); add_aud('GATE_C', 'PASSED', sprintf('df=%s', as.character(df_lav)))",
      "hw_var <- pe_df[pe_df$op == '~~' & pe_df$lhs == pe_df$rhs & (!is.finite(pe_df$est) | pe_df$est < 0), , drop=FALSE]",
      "hw_load <- std_sol[std_sol$op == '=~' & (!is.finite(std_sol$est.std) | abs(std_sol$est.std) > 1.05), , drop=FALSE]",
      "hw_review <- std_sol[std_sol$op == '=~' & is.finite(std_sol$est.std) & abs(std_sol$est.std) > 1.00 & abs(std_sol$est.std) <= 1.05, , drop=FALSE]",
      "hw_tbl <- dplyr::bind_rows(if (nrow(hw_var)>0) dplyr::mutate(hw_var, Flag='HEYWOOD_VAR') else NULL, if (nrow(hw_load)>0) dplyr::mutate(hw_load, Flag='HEYWOOD_LOAD') else NULL, if (nrow(hw_review)>0) dplyr::mutate(hw_review, Flag='HEYWOOD_REVIEW (1.00-1.05)') else NULL, flag_improper_solution(std_sol, if (use_mi) NULL else fit))",
      "readr::write_csv(if (nrow(hw_tbl)>0) hw_tbl else data.frame(Status='OK - Zero Heywood cases'), file.path(CONFIG$out_dir, 'heywood_check.csv'))",
      "std_load <- std_sol[std_sol$op == '=~', , drop = FALSE]",
      "cr_tbl <- if (is_gm) { glv <- growth_factors(pt_raw); ng <- std_load[!(std_load$lhs %in% glv), , drop = FALSE]; crg <- tibble::tibble(Latent_Construct = glv, N_Items = vapply(glv, function(g) sum(std_load$lhs == g), integer(1)), Reliability = 'N/A (LGCM fixed-time-weight model)', Convergent_Validity = 'N/A (LGCM fixed-time-weight model)'); if (nrow(ng) > 0L) dplyr::bind_rows(crg, compute_cr_ave(ng, std_sol = std_sol, ordinal_vars = ord_use)) else crg } else compute_cr_ave(std_load, std_sol = std_sol, ordinal_vars = ord_use, data_df = if (use_mi) imp_list[[1]] else df_check)",
      "if (nrow(cr_tbl) > 0) readr::write_csv(cr_tbl, file.path(CONFIG$out_dir, 'cr_ave_validity.csv'))",
      "htmt_tbl <- if (is_gm) tibble::tibble(Construct = 'N/A', Status = 'N/A (LGCM fixed-time-weight model)') else NULL",
      "if (!is_gm && nrow(std_load) > 0) {",
      "  sp <- split(std_load$rhs, factor(std_load$lhs, levels = unique(std_load$lhs)))",
      "  blocks <- tibble::tibble(latent = names(sp), indicators = vapply(sp, paste, character(1), collapse = ', '))",
      "  sets <- if (use_mi) imp_list else list(df_check)",
      "  hl <- Filter(Negate(is.null), lapply(sets, function(d) compute_htmt_matrix(blocks, tibble::as_tibble(d), ordinal_vars = ord_use, round_digits = NULL)))",
      "  if (length(hl) > 0) htmt_tbl <- data.frame(Construct = hl[[1]]$Construct, round(Reduce('+', lapply(hl, function(h) as.matrix(h[, -1]))) / length(hl), 3), check.names = FALSE)",
      "}",
      "if (!is.null(htmt_tbl)) readr::write_csv(htmt_tbl, file.path(CONFIG$out_dir, 'htmt_matrix.csv'))",
      "med_tbl <- compute_mediation_effects(NULL, std_sol, pe_df = pe_df, vcov_mat = get_vcov_plain(fit), is_mi = use_mi)",
      "if (!is.null(CONFIG$boot_r) && !use_mi && nrow(med_tbl) > 0L) {",
      "  boot_fun <- function(x) { pt <- lavaan::parTable(x); ss <- lavaan::standardizedSolution(x, se = FALSE); i <- pt$op == '~'; j <- ss$op == '~'; c(stats::setNames(as.numeric(pt$est[i]), paste0('u|', pt$lhs[i], '~', pt$rhs[i])), stats::setNames(as.numeric(ss$est.std[j]), paste0('s|', ss$lhs[j], '~', ss$rhs[j]))) }",
      "  point_b <- boot_fun(fit)",
      "  B <- suppressWarnings(lavaan::bootstrapLavaan(fit, R = CONFIG$boot_r, FUN = boot_fun, iseed = CONFIG$boot_seed))",
      "  B <- matrix(as.numeric(B), ncol = length(point_b), dimnames = list(NULL, names(point_b)))",
      "  B <- B[stats::complete.cases(B), , drop = FALSE]; usable_b <- nrow(B)",
      "  if (usable_b >= 0.5 * CONFIG$boot_r) {",
      "    pct_b <- function(v) stats::quantile(v, c(0.025, 0.975), names = FALSE)",
      "    chains_b <- lapply(med_tbl$Chain, function(ch) trimws(strsplit(ch, '->', fixed = TRUE)[[1]]))",
      "    cprod <- function(p, pre) apply(B[, paste0(pre, '|', p[-1L], '~', p[-length(p)]), drop = FALSE], 1L, prod)",
      "    med_tbl$Std_CI_Lower <- NA_real_; med_tbl$Std_CI_Upper <- NA_real_",
      "    for (ii in seq_along(chains_b)) {",
      "      p <- chains_b[[ii]]; sim <- cprod(p, 'u'); ci <- pct_b(sim); ci_s <- pct_b(cprod(p, 's'))",
      "      med_tbl$SE_Indirect[ii] <- round(stats::sd(sim), 4); med_tbl$CI_Lower_95[ii] <- round(ci[1], 4); med_tbl$CI_Upper_95[ii] <- round(ci[2], 4)",
      "      med_tbl$Std_CI_Lower[ii] <- round(ci_s[1], 4); med_tbl$Std_CI_Upper[ii] <- round(ci_s[2], 4)",
      "      med_tbl$CI_Method[ii] <- sprintf('Bootstrap percentile (%d/%d usable, %s, seed=%d)', usable_b, CONFIG$boot_r, CONFIG$estimator, CONFIG$boot_seed)",
      "      med_tbl$Significant[ii] <- if (ci[1] > 0 || ci[2] < 0) 'YES (95% CI excludes 0)' else 'NO (95% CI includes 0)'",
      "    }",
      "  } else warning('Bootstrap replay unstable (<50% usable); kept Monte Carlo CIs.')",
      "}",
      "if (nrow(med_tbl) > 0) readr::write_csv(med_tbl, file.path(CONFIG$out_dir, 'mediation_ci.csv'))",
      "h_tbl <- compute_hypothesis_table(std_sol, pe_df = pe_df, med_df = med_tbl)",
      "if (nrow(h_tbl) > 0) readr::write_csv(h_tbl, file.path(CONFIG$out_dir, 'hypothesis_table.csv'))",
      "if (!is_gm && nrow(cr_tbl) > 1) { fl_tbl <- compute_fornell_larcker_matrix(cr_tbl, std_sol); if (!is.null(fl_tbl)) readr::write_csv(fl_tbl, file.path(CONFIG$out_dir, 'fornell_larcker.csv')) }",
      "p_fm <- pick_fit(fm, c('chisq','df','pvalue','cfi','tli','rmsea','rmsea.ci.lower','rmsea.ci.upper','srmr'))",
      "n_used <- tryCatch(sum(lavaan::lavInspect(fit, 'nobs')), error = function(e) nrow(df_check))",
      "apa_rf <- list(fm_df = tibble::tibble(Metric = c(toupper(names(p_fm)), 'N_USED'), Value = c(as.numeric(p_fm), n_used)), estimator_used = CONFIG$estimator, missing_used = if (use_mi) 'mice' else miss_use, is_mi_fit = use_mi, any_missing = use_mi || anyNA(df_check[, intersect(c(std_sol$lhs, std_sol$rhs), names(df_check)), drop = FALSE]), cr_ave_df = if (is_gm) NULL else cr_tbl, std_sol = std_sol, med_df = med_tbl, heywood = list(has_heywood = nrow(hw_tbl) > 0))",
      "writeLines(enc2utf8(generate_apa_report(apa_rf)), file.path(CONFIG$out_dir, 'apa_report.txt'), useBytes = TRUE)",
      "fm <- pick_fit(fm, c('chisq','df','pvalue','cfi','tli','gfi','agfi','nfi','ifi','rni','rmsea','rmsea.ci.lower','rmsea.ci.upper','rmsea.pvalue','srmr','aic','bic','bic2'))",
      "add_aud('FIT', ifelse(use_mi, 'Pooled lavaan.mi', 'Single lavaan'), sprintf('est=%s | miss=%s', CONFIG$estimator, CONFIG$missing_handling))",
      "readr::write_csv(dplyr::bind_rows(audit_entries), file.path(CONFIG$out_dir, 'audit_log.csv'))",
      "readr::write_csv(tibble::tibble(Metric = names(fm), Value = as.numeric(fm)), file.path(CONFIG$out_dir, 'fit_measures.csv'))",
      "readr::write_csv(as.data.frame(std_sol), file.path(CONFIG$out_dir, 'standardized_solution.csv'))",
      "readr::write_csv(as.data.frame(pe_df), file.path(CONFIG$out_dir, 'parameter_estimates.csv'))",
      "write.csv(S_obs, file.path(CONFIG$out_dir, 'S_observed.csv'))",
      "write.csv(Sigma_hat, file.path(CONFIG$out_dir, 'Sigma_implied.csv'))",
      "write.csv(Res_mat, file.path(CONFIG$out_dir, 'Residual_S_minus_Sigma.csv'))",
      "if (exists('Res_cor') && length(Res_cor) > 0L) write.csv(unclass(Res_cor), file.path(CONFIG$out_dir, 'Residual_correlations.csv'))",
      "exo_obs_s <- lavaan::lavNames(pt_raw, 'ov.x')",
      "exog_audit_df <- tryCatch(audit_exogenous_moments(df_proc, if (use_mi) imp_list[[1L]] else df_check, exo_obs_s, pe_df = pe_df), error = function(e) NULL)",
      "if (!is.null(exog_audit_df)) readr::write_csv(exog_audit_df, file.path(CONFIG$out_dir, 'exogenous_moments_audit.csv'))",
      "fm_df_s <- tibble::tibble(Metric = toupper(names(fm)), Value = round(as.numeric(fm), 4))",
      "sanity_df <- tryCatch(compute_fit_matrix_sanity(fit, fm_df_s, pe_df, std_sol, S_obs, Sigma_hat, Res_mat, if (exists('Res_cor')) Res_cor else matrix(numeric(), 0, 0), exo_vars = exo_obs_s, df_raw_in = df_proc, is_mi_fit = use_mi), error = function(e) NULL)",
      "if (!is.null(sanity_df)) readr::write_csv(sanity_df, file.path(CONFIG$out_dir, 'fit_matrix_sanity.csv'))",
      "# Export static publication-style path diagram (PNG + SVG, no browser needed)",
      "tryCatch({",
      "  lv_all <- unique(pe_df$lhs[pe_df$op == '=~'])",
      "  ov_all <- unique(c(pe_df$rhs[pe_df$op == '=~'], setdiff(c(pe_df$lhs[pe_df$op == '~'], pe_df$rhs[pe_df$op == '~']), lv_all)))",
      "  en_lv  <- unique(pe_df$lhs[pe_df$op == '~' & pe_df$lhs %in% lv_all])",
      "  ex_lv  <- setdiff(lv_all, en_lv)",
      "  nds <- list(); pl <- function(id, cl, rl, x, y) nds[[length(nds)+1L]] <<- data.frame(id=id, cls=cl, role=rl, x=x, y=y, stringsAsFactors=FALSE)",
      "  for (i in seq_along(ex_lv)) pl(ex_lv[i], 'latent', 'exo', 0, if (length(ex_lv)==1L) 0 else seq(2.2,-2.2,length.out=length(ex_lv))[i])",
      "  for (i in seq_along(en_lv)) pl(en_lv[i], 'latent', 'endo', 4.5, if (length(en_lv)==1L) 0 else seq(2.2,-2.2,length.out=length(en_lv))[i])",
      "  nd_t <- dplyr::bind_rows(nds); p_obs <- character()",
      "  ir <- pe_df[pe_df$op == '=~', , drop = FALSE]",
      "  for (lv in c(ex_lv, en_lv)) {",
      "    ly <- nd_t$y[nd_t$id==lv][1]; lx <- nd_t$x[nd_t$id==lv][1]",
      "    mo <- setdiff(unique(ir$rhs[ir$lhs==lv]), p_obs); if (length(mo)==0L) next",
      "    ox <- if (lv %in% en_lv) lx + 2.5 else lx - 2.5",
      "    offs <- if (length(mo)==1L) 0 else seq(0.85*(length(mo)-1)/2, -0.85*(length(mo)-1)/2, length.out=length(mo))",
      "    for (k in seq_along(mo)) { pl(mo[k], 'observed', 'endo', ox, ly + offs[k]); p_obs <- c(p_obs, mo[k]) }",
      "  }",
      "  nd <- dplyr::bind_rows(nds)",
      "  es <- pe_df[pe_df$op %in% c('=~','~','~~') & !(pe_df$op=='~~' & pe_df$lhs==pe_df$rhs), , drop=FALSE]",
      "  es <- es[es$lhs %in% nd$id & es$rhs %in% nd$id, , drop=FALSE]",
      "  ed <- dplyr::bind_rows(lapply(seq_len(nrow(es)), function(i) {",
      "    r <- es[i,]; f <- if (r$op=='~') r$rhs else r$lhs; t_id <- if (r$op=='~') r$lhs else r$rhs",
      "    p1 <- nd[nd$id==f,][1,]; p2 <- nd[nd$id==t_id,][1,]",
      "    v <- if ('std.all' %in% names(r) && is.finite(r$std.all)) sprintf('%.2f', r$std.all) else ''",
      "    data.frame(x1=p1$x, y1=p1$y, x2=p2$x, y2=p2$y, mx=(p1$x+p2$x)/2, my=(p1$y+p2$y)/2, op=r$op, lbl=v, col=if(r$op=='=~') '#1E293B' else if(r$op=='~~') '#4F46E5' else '#047857', stringsAsFactors=FALSE)",
      "  }))",
      "  ed <- trim_edges(ed, nd, 1.3, 0.55, 0.75)",
      "  gg_d <- ggplot2::ggplot() + ggplot2::theme_void() + ggplot2::labs(title='SEM Post-Fit Path Diagram')",
      "  e1 <- ed[ed$op %in% c('=~','~'),]; e2 <- ed[ed$op=='~~',]",
      "  if (nrow(e1)>0) gg_d <- gg_d + ggplot2::geom_segment(data=e1, ggplot2::aes(x=x1,y=y1,xend=x2,yend=y2,color=col), arrow=grid::arrow(length=grid::unit(0.18,'cm'), type='closed'), linewidth=0.85)",
      "  if (nrow(e2)>0) gg_d <- gg_d + ggplot2::geom_curve(data=e2, ggplot2::aes(x=x1,y=y1,xend=x2,yend=y2), curvature=0.3, linetype='dashed', color='#4F46E5', linewidth=0.75)",
      "  if (nrow(ed)>0) gg_d <- gg_d + ggplot2::geom_label(data=ed[nzchar(ed$lbl),], ggplot2::aes(x=mx,y=my,label=lbl), size=2.6, fill='white') + ggplot2::scale_color_identity()",
      "  nl <- nd[nd$cls=='latent',]; no <- nd[nd$cls=='observed',]",
      "  if (nrow(nl)>0) { nl$fill <- ifelse(nl$role=='endo', '#D1FAE5', '#DBEAFE'); nl$brd <- ifelse(nl$role=='endo', '#047857', '#1D4ED8'); gg_d <- gg_d + ggplot2::geom_point(data=nl, ggplot2::aes(x=x,y=y,fill=fill,color=brd), shape=21, size=26, stroke=1.3) + ggplot2::scale_fill_identity() + ggplot2::geom_text(data=nl, ggplot2::aes(x=x,y=y,label=id), fontface='bold', size=3); if (nrow(ed)==0) gg_d <- gg_d + ggplot2::scale_color_identity() }",
      "  if (nrow(no)>0) gg_d <- gg_d + ggplot2::geom_tile(data=no, ggplot2::aes(x=x,y=y), width=1.3, height=0.55, fill='white', color='#334155', linewidth=0.9) + ggplot2::geom_text(data=no, ggplot2::aes(x=x,y=y,label=id), size=2.6)",
      "  gg_d <- gg_d + ggplot2::coord_fixed(ratio=0.75, xlim=c(min(nd$x)-1.6, max(nd$x)+1.6), ylim=c(min(nd$y)-0.9, max(nd$y)+0.9))",
      "  ggplot2::ggsave(file.path(CONFIG$out_dir, 'postfit_path_diagram.png'), gg_d, width=10, height=6.5, dpi=200)",
      "  tryCatch(ggplot2::ggsave(file.path(CONFIG$out_dir, 'postfit_path_diagram.svg'), gg_d, width=10, height=6.5), error=function(e){ grDevices::svg(file.path(CONFIG$out_dir,'postfit_path_diagram.svg'), width=10, height=6.5); print(gg_d); grDevices::dev.off() })",
      "  if (interactive()) print(gg_d) # Show publication path diagram in RStudio Plots pane",
      "}, error = function(e) warning('Static diagram export skipped: ', conditionMessage(e)))",
      "# --- Write fresh multi-sheet Excel workbook ---",
      "tryCatch({",
      "  wb <- openxlsx::createWorkbook()",
      "  hdr <- openxlsx::createStyle(fgFill = '#2C3E50', fontColour = '#FFFFFF', textDecoration = 'bold', border = 'Bottom')",
      "  add_sh <- function(nm, df_o) { if (!is.null(df_o) && nrow(df_o) > 0) { openxlsx::addWorksheet(wb, nm); openxlsx::writeData(wb, nm, df_o, headerStyle = hdr); openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(df_o)), widths = 'auto') } }",
      "  fm_tbl <- tibble::tibble(Metric = toupper(names(fm)), Value = round(as.numeric(fm), 4))",
      "  add_sh('Fit_Measures', fm_tbl)",
      "  add_sh('Standardized_Solution', as.data.frame(std_sol))",
      "  add_sh('Parameter_Estimates', as.data.frame(pe_df))",
      "  add_sh('Gate_A_Schema', ga_tbl)",
      "  add_sh('Gate_B_Univariate', gb_univ)",
      "  add_sh('Heywood_Check', if (nrow(hw_tbl) > 0) hw_tbl else data.frame(Status = 'OK - Zero Heywood cases'))",
      "  if (exists('h_tbl') && nrow(h_tbl) > 0) add_sh('Hypothesis_Table', h_tbl)",
      "  add_sh('CR_AVE_Validity', cr_tbl)",
      "  add_sh('HTMT_Matrix', htmt_tbl)",
      "  add_sh('Mediation_Effects', med_tbl)",
      "  add_sh('Residual_S_minus_Sigma', tibble::rownames_to_column(as.data.frame(round(Res_mat, 4)), 'Variable'))",
      "  if (exists('Res_cor') && length(Res_cor) > 0L) add_sh('Residual_Correlations', tibble::rownames_to_column(as.data.frame(round(unclass(Res_cor), 4)), 'Variable'))",
      "  if (exists('exog_audit_df') && !is.null(exog_audit_df)) add_sh('Exogenous_Moments', exog_audit_df)",
      "  if (exists('sanity_df') && !is.null(sanity_df)) add_sh('Fit_Matrix_Sanity', sanity_df)",
      "  add_sh('Audit_Log', dplyr::bind_rows(audit_entries))",
      "  openxlsx::saveWorkbook(wb, file.path(CONFIG$out_dir, 'sem_audit_workbook.xlsx'), overwrite = TRUE)",
      "}, error = function(e) warning('Excel export skipped: ', conditionMessage(e)))",
      "# --- Print all finished calculated tables to Console ---",
      "cat('\\n==================== MODEL FIT MEASURES ====================\\n')",
      "print(as.data.frame(tibble::tibble(Metric = toupper(names(fm)), Value = round(as.numeric(fm), 4))), row.names = FALSE)",
      "cat('\\n================ STANDARDIZED ESTIMATES ====================\\n')",
      "print(as.data.frame(dplyr::mutate(as.data.frame(std_sol), dplyr::across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)",
      "if (exists('h_tbl') && nrow(h_tbl) > 0) { cat('\\n=================== HYPOTHESIS TABLE =======================\\n'); print(h_tbl, row.names = FALSE) }",
      "srmr_s <- as.numeric(fm[tolower(names(fm)) == 'srmr'])[1L]",
      "if (is.finite(srmr_s) && abs(srmr_s) > 0.25) warning(sprintf('FIT_MATRIX_SANITY FAIL: |SRMR| = %.4f > 0.25', srmr_s))",
      "cat('\\nMax |S - Sigma| residual:', round(max(abs(Res_mat), na.rm = TRUE), 5), '\\n')",
      "cat('Heywood cases:', nrow(hw_tbl), '\\n')",
      "# --- Generate publication HTML report & open in RStudio Viewer pane ---",
      "tryCatch({",
      "  tbl_html <- function(df_h) {",
      "    if (is.null(df_h) || nrow(df_h) == 0) return('<p><em>None</em></p>')",
      "    esc_h <- function(v) { s <- as.character(v); s[is.na(s)] <- ''; s <- gsub('&', '&amp;', s, fixed = TRUE); s <- gsub('<', '&lt;', s, fixed = TRUE); gsub('>', '&gt;', s, fixed = TRUE) }",
      "    hdrs <- paste0('<th>', esc_h(names(df_h)), '</th>', collapse = '')",
      "    rows <- apply(df_h, 1, function(r) paste0('<tr>', paste0('<td>', esc_h(r), '</td>', collapse = ''), '</tr>'))",
      "    paste0('<table><thead><tr>', hdrs, '</tr></thead><tbody>', paste(rows, collapse = ''), '</tbody></table>')",
      "  }",
      "  rpt_path <- file.path(CONFIG$out_dir, 'sem_report.html')",
      "  html_out <- paste0(",
      "    '<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>SEM Report</title>',",
      "    '<style>body{font-family:system-ui,sans-serif;max-width:960px;margin:24px auto;padding:0 16px;color:#0f172a}h1,h2{color:#1e3a8a}table{border-collapse:collapse;width:100%;margin-bottom:20px;font-size:13px}th{background:#1e3a8a;color:#fff;padding:6px 8px;text-align:left}td{border-bottom:1px solid #e2e8f0;padding:5px 8px}img{max-width:100%;border:1px solid #cbd5e1;border-radius:6px}</style></head><body>',",
      "    '<h1>Hard-Locked SEM Publication Report</h1>',",
      "    '<p><strong>Estimator:</strong> ', CONFIG$estimator, ' | <strong>Missing:</strong> ', CONFIG$missing_handling, ' | <strong>Max |S - Sigma|:</strong> ', round(max(abs(Res_mat), na.rm=TRUE), 5), '</p>',",
      "    '<h2>Path Diagram</h2><img src=\"postfit_path_diagram.png\" alt=\"SEM Path Diagram\">',",
      "    '<h2>Model Fit Measures</h2>', tbl_html(as.data.frame(tibble::tibble(Metric = toupper(names(fm)), Value = round(as.numeric(fm), 4)))),",
      "    '<h2>Standardized Solution</h2>', tbl_html(as.data.frame(dplyr::mutate(as.data.frame(std_sol), dplyr::across(where(is.numeric), ~ round(.x, 4))))),",
      "    if (exists('h_tbl') && nrow(h_tbl) > 0) paste0('<h2>Hypothesis Table</h2>', tbl_html(h_tbl)) else '',",
      "    '</body></html>'",
      "  )",
      "  writeLines(html_out, rpt_path, useBytes = TRUE)",
      "  if (interactive()) {",
      "    if (requireNamespace('rstudioapi', quietly = TRUE) && rstudioapi::isAvailable()) rstudioapi::viewer(rpt_path)",
      "    else utils::browseURL(rpt_path)",
      "  }",
      "}, error = function(e) warning('HTML report viewer skipped: ', conditionMessage(e)))",
      "cat('[DONE] Hard-locked SEM run finished. Artifacts saved to:', CONFIG$out_dir, '\\n')"
    ),
    collapse = "\n"
  )
}

# ==============================================================================
# 3. UNIFIED USER INTERFACE (SEM Visual Studio)
# ==============================================================================
ui <- bslib::page_navbar(
  title = shiny::tags$span(
    shiny::tags$strong("SEM Version 2.0"),
    shiny::tags$span("Visual Studio", class = "badge bg-light text-primary ms-2 fw-semibold", style = "font-size:0.68rem;")
  ),
  window_title = "SEM Version 2.0 — Visual Studio",
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#1D4ED8", secondary = "#334155", bg = "#F8FAFC", fg = "#0F172A"),
  header = shiny::tags$head(
    shinyjs::useShinyjs(),
    shiny::tags$style(shiny::HTML("
      .sem-canvas-wrap {
        background-color: #FFFFFF;
        background-image: radial-gradient(#CBD5E1 1px, transparent 1px);
        background-size: 20px 20px;
        border: 1.5px solid #CBD5E1;
        border-radius: 10px;
        padding: 6px;
      }
      .sem-legend-bar {
        display: flex; flex-wrap: wrap; align-items: center; gap: 10px 15px;
        background: #FFFFFF; border: 1px solid #CBD5E1; border-radius: 8px;
        padding: 8px 14px; margin-bottom: 10px; font-size: 0.79rem; color: #1E293B; font-weight: 600;
      }
      .sem-leg-item { display: inline-flex; align-items: center; gap: 6px; white-space: nowrap; }
      .sem-leg-sep  { color: #CBD5E1; }
      .leg-oval     { display: inline-block; width: 22px; height: 13px; border-radius: 999px; border: 2px solid; }
      .leg-exo      { background: #DBEAFE; border-color: #1D4ED8; }
      .leg-endo     { background: #D1FAE5; border-color: #047857; }
      .leg-rect     { display: inline-block; width: 18px; height: 12px; border-radius: 2px; border: 2px solid #1E293B; background: #FFFFFF; }
      .leg-circle   { display: inline-block; width: 12px; height: 12px; border-radius: 50%; border: 2px solid #A16207; background: #FEFCE8; }
      .leg-line     { display: inline-block; width: 22px; height: 0; border-top-width: 2.5px; }
      .leg-load     { border-top-style: solid; border-top-color: #1E293B; }
      .leg-pos      { border-top-style: solid; border-top-color: #047857; }
      .leg-neg      { border-top-style: solid; border-top-color: #DC2626; }
      .leg-cov      { border-top-style: dashed; border-top-color: #4F46E5; }
      .leg-err      { border-top-style: solid; border-top-color: #A16207; }

      .step-guide { background: #EFF6FF; border-left: 4px solid #1D4ED8; color: #1E3A8A; padding: 9px 14px; border-radius: 6px; font-size: 0.90rem; margin-bottom: 14px; }
      .gate-badge { display: inline-block; padding: 2px 9px; border-radius: 999px; font-size: 0.72rem; font-weight: 700; }
      .gate-locked { background: #E2E8F0; color: #64748B; }
      .gate-ready  { background: #FEF3C7; color: #92400E; }
      .gate-pass   { background: #D1FAE5; color: #065F46; }
      .gate-fail   { background: #FEE2E2; color: #991B1B; }
      .gate-row { display: flex; justify-content: space-between; align-items: center; padding: 6px 2px; border-bottom: 1px solid #E2E8F0; font-size: 0.84rem; }

      .sem-block-strip { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; background: #FFFFFF; border: 1px solid #E2E8F0; border-radius: 10px; padding: 7px 12px; margin-bottom: 7px; }
      .sem-ellipse-pill { display: inline-flex; align-items: center; padding: 4px 14px; border-radius: 999px; border: 2px solid #1D4ED8; font-weight: 700; font-size: 0.83rem; }
      .sem-rect-pill { display: inline-flex; align-items: center; padding: 2px 9px; border-radius: 4px; border: 1.5px solid #334155; background: #FFFFFF; color: #0F172A; font-size: 0.78rem; font-weight: 600; }
      .sem-arrow-sym { font-size: 1.08rem; color: #64748B; font-weight: 700; }
      .builder-subbox { background: #F8FAFC; border: 1px solid #CBD5E1; border-radius: 8px; padding: 10px 12px; margin-bottom: 12px; }
      .node-inspector-card { background: #F8FAFC; border: 1.5px solid #1D4ED8; border-radius: 10px; padding: 12px 16px; margin-top: 12px; }
      .syntax-box { background: #0F172A; color: #E2E8F0; font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: 0.80rem; padding: 12px; border-radius: 8px; white-space: pre-wrap; max-height: 260px; overflow-y: auto; }
      .shiny-input-radiogroup.shiny-input-container-inline label.radio-inline { background: #F1F5F9; border: 1px solid #CBD5E1; border-radius: 6px; padding: 4px 9px; margin: 2px 4px 2px 0; font-size: 0.80rem; font-weight: 600; cursor: pointer; }
      .btn-align-row .shiny-input-container { margin-bottom: 0 !important; }
      .card-no-scroll, .card-no-scroll > .card-body { overflow: visible !important; height: auto !important; flex: 0 0 auto !important; max-height: none !important; }
      .vis-network, .vis-network:focus, .sem-canvas-wrap canvas, .sem-canvas-wrap canvas:focus { outline: none !important; box-shadow: none !important; }
      .shape-palette-bar { display: flex; flex-wrap: wrap; gap: 6px; align-items: center; background: #F1F5F9; border: 1px solid #CBD5E1; border-radius: 8px; padding: 7px 10px; margin-bottom: 8px; }
    "))
  ),

  sidebar = bslib::sidebar(
    width = 285,
    shiny::tags$h6("1. DATA SOURCE", class = "fw-bold text-uppercase text-muted mb-1"),
    shiny::fileInput("data_file", NULL, buttonLabel = "Upload", placeholder = "CSV / XLSX / SAV / DTA / RDS...",
                     accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".rds", ".json", ".sav", ".dta")),
    shiny::div(
      class = "d-grid gap-1 mb-2",
      shiny::selectInput("in_excel_sheet", "Excel Sheet (auto-detected)", choices = NULL),
      shiny::downloadButton("btn_download_ai_template", "Download AI Excel Template", class = "btn-outline-primary btn-sm"),
      shiny::actionButton("btn_show_ai_prompt", "AI Excel Prompt Spec", class = "btn-outline-secondary btn-sm"),
      shiny::tags$small("Opt-in smoke-test presets (logged as source='demo'):", class = "text-muted mt-1"),
      shiny::div(
        class = "d-flex gap-1",
        shiny::actionButton("btn_demo_hs39", "Demo: CFA", class = "btn-outline-dark btn-sm flex-fill"),
        shiny::actionButton("btn_demo_med", "Demo: Med", class = "btn-outline-dark btn-sm flex-fill"),
        shiny::actionButton("btn_demo_lgcm", "Demo: LGCM+NA", class = "btn-outline-dark btn-sm flex-fill")
      )
    ),
    shiny::tags$hr(class = "my-2"),
    shiny::tags$h6("2. PIPELINE GATES", class = "fw-bold text-uppercase text-muted mb-1"),
    shiny::uiOutput("sidebar_gate_badges"),
    shiny::tags$hr(class = "my-2"),
    shiny::actionButton("btn_reset_pipeline", "Reset Everything", class = "btn-outline-danger btn-sm w-100")
  ),

  # --- TAB 1: Data & HITL Imputation ---
  bslib::nav_panel(
    "1. Data & Impute",
    shiny::div(class = "step-guide", shiny::strong("Step 1: "), "Upload your dataset, check missing values, and optionally run your HITL MICE imputation engine before drawing your model."),
    shiny::div(
      class = "row g-3 mb-3",
      shiny::div(class = "col-md-3", bslib::value_box("Rows (N)", shiny::textOutput("vb_n_rows"), theme = "primary")),
      shiny::div(class = "col-md-3", bslib::value_box("Variables (p)", shiny::textOutput("vb_n_cols"), theme = "secondary")),
      shiny::div(class = "col-md-3", bslib::value_box("Missing %", shiny::textOutput("vb_miss_pct"), theme = "warning")),
      shiny::div(class = "col-md-3", bslib::value_box("Data State", shiny::textOutput("vb_data_state"), theme = "success"))
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("Variable Summary", shiny::div(class = "p-2", DT::DTOutput("dt_schema"))),
      bslib::nav_panel(
        "HITL Imputation Engine (MICE)",
        shiny::div(
          class = "p-2",
          shiny::div(
            class = "row g-3 align-items-end mb-2 btn-align-row",
            shiny::div(class = "col-md-6", shiny::selectizeInput("in_ordinal_vars", "Ordinal / Likert Items (uses ordered= in lavaan, polr/pmm in MICE)", choices = NULL, multiple = TRUE, options = list(placeholder = "Select ordinal items if any..."))),
            shiny::div(class = "col-md-6", shiny::radioButtons("in_ord_mice_method", "Ordinal MICE Method (never norm)", choices = c("polr (ordered factor)" = "polr", "pmm (numeric Likert)" = "pmm"), selected = "polr", inline = TRUE))
          ),
          shiny::div(
            class = "row g-3 align-items-end mb-3 btn-align-row",
            shiny::div(class = "col-md-3", shiny::numericInput("in_mice_m", "Imputations (m)", value = 20, min = 2, max = 100, step = 1)),
            shiny::div(class = "col-md-3", shiny::numericInput("in_mice_maxit", "Iterations (maxit)", value = 10, min = 1, max = 50, step = 1)),
            shiny::div(class = "col-md-3", shiny::actionButton("btn_run_mcar", "Run Little's MCAR", class = "btn-outline-primary w-100")),
            shiny::div(class = "col-md-3", shiny::actionButton("btn_run_mice", "Run MICE Imputation", class = "btn-success w-100"))
          ),
          shiny::uiOutput("ui_mice_status"),
          shiny::tags$h6("Little's MCAR Test", class = "fw-bold mt-2"),
          DT::DTOutput("dt_mcar"),
          shiny::tags$h6("Auto-Recommended Method per Variable", class = "fw-bold mt-3"),
          DT::DTOutput("dt_imp_plan"),
          shiny::tags$h6("Observed vs. Imputed Profile", class = "fw-bold mt-3"),
          DT::DTOutput("dt_imp_profile")
        )
      ),
      bslib::nav_panel("Data Preview", shiny::div(class = "p-2", DT::DTOutput("dt_data_preview")))
    )
  ),

  # --- TAB 2: Diagram-First Visual Block Builder ---
  bslib::nav_panel(
    "2. Draw Model",
    shiny::div(class = "step-guide", shiny::strong("Step 2: "), "Build with blocks on the left — Latent Ovals, X → Y Regression Arrows, and A ↔ B Covariances. Every latent card auto-tags itself EXOG. (no arrow in) or ENDOG. (arrow points in)."),
    shiny::div(
      class = "row g-3",
      shiny::div(
        class = "col-lg-4",
        bslib::card(
          bslib::card_header("Model Block Builder"),
          shiny::div(
            class = "builder-subbox",
            shiny::tags$div(class = "fw-bold small text-primary mb-2", "A. Measurement Block  (Oval → Rectangles)"),
            shiny::selectizeInput("in_latent_name", "Latent Variable (pick or type)", choices = NULL, options = list(create = TRUE, placeholder = "e.g., Visual")),
            shiny::selectizeInput("in_latent_items", "Observed Indicators", choices = NULL, multiple = TRUE, options = list(placeholder = "Pick columns from data...")),
            shiny::textInput("in_latent_weights", "Fixed Weights (opt., comma-sep)", value = "", placeholder = "e.g., 1,1,1,1,1,1 or 0,1,2,3,4,5"),
            shiny::div(
              class = "d-flex gap-2 mb-2",
              shiny::actionButton("btn_add_latent", "Add / Update Oval", class = "btn-primary btn-sm flex-fill"),
              shiny::actionButton("btn_remove_latent", "Remove Last", class = "btn-outline-danger btn-sm")
            ),
            shiny::actionButton("btn_auto_group", "Auto-Group by Prefix from Data", class = "btn-outline-secondary btn-sm w-100")
          ),
          shiny::div(
            class = "builder-subbox",
            shiny::tags$div(class = "fw-bold small text-success mb-2", "B. Structural Arrow Block  (X → Y)"),
            shiny::selectizeInput("in_struct_x", "Exogenous / Predictor Block (X)", choices = NULL, multiple = TRUE, options = list(placeholder = "Pick predictor(s)...")),
            shiny::selectizeInput("in_struct_y", "Endogenous / Outcome Block (Y)", choices = NULL, options = list(placeholder = "Pick outcome / mediator...")),
            shiny::div(
              class = "d-flex gap-2",
              shiny::actionButton("btn_add_struct", "Add X → Y Arrow", class = "btn-success btn-sm flex-fill"),
              shiny::actionButton("btn_clear_struct", "Clear", class = "btn-outline-danger btn-sm")
            )
          ),
          shiny::div(
            class = "builder-subbox",
            shiny::tags$div(class = "fw-bold small mb-2", style = "color:#4F46E5;", "C. Covariance Block  (A ↔ B)"),
            shiny::div(
              class = "row g-2 mb-2",
              shiny::div(class = "col-6", shiny::selectizeInput("in_cov_a", "Variable A", choices = NULL, options = list(placeholder = "Pick A..."))),
              shiny::div(class = "col-6", shiny::selectizeInput("in_cov_b", "Variable B", choices = NULL, options = list(placeholder = "Pick B...")))
            ),
            shiny::div(
              class = "d-flex gap-2",
              shiny::actionButton("btn_add_cov", "Add A ↔ B Link", class = "btn-sm flex-fill", style = "background:#4F46E5; color:#FFFFFF; border:none;"),
              shiny::actionButton("btn_clear_cov", "Clear", class = "btn-outline-danger btn-sm")
            )
          ),
          shiny::div(
            class = "builder-subbox",
            shiny::tags$div(class = "fw-bold small mb-2", style = "color:#0F172A;", "D. Free Block  (Drag & Play — Stays Outside Until Connected)"),
            shiny::textInput("in_free_node_name", "Block Name", value = "", placeholder = "e.g., Factor_X or item1"),
            shiny::div(
              class = "row g-2 mb-2",
              shiny::div(class = "col-7", shiny::radioButtons("in_free_node_shape", "Shape", choices = c("Oval" = "ellipse", "Rect" = "box"), selected = "ellipse", inline = TRUE)),
              shiny::div(class = "col-5", shiny::textInput("in_free_node_val", "Value (opt.)", value = "", placeholder = "e.g., 1"))
            ),
            shiny::div(
              class = "d-flex gap-2",
              shiny::actionButton("btn_add_free_node", "Add to Canvas", class = "btn-dark btn-sm flex-fill"),
              shiny::actionButton("btn_remove_free_node", "Remove Last", class = "btn-outline-danger btn-sm")
            )
          ),
          shiny::div(
            class = "builder-subbox mb-2",
            shiny::tags$label("Estimator", class = "form-label fw-bold small mb-1"),
            shiny::radioButtons("in_estimator", NULL, choices = c("ML", "MLR", "MLM", "WLSMV", "DWLS", "ULS"), selected = "MLR", inline = TRUE),
            shiny::tags$label("Missing Data Strategy", class = "form-label fw-bold small mb-1 mt-2"),
            shiny::radioButtons("in_missing", NULL, choices = c("fiml" = "fiml", "listwise" = "listwise", "mice_hitl (My Engine)" = "mice_hitl"), selected = "fiml", inline = TRUE),
            shiny::checkboxInput("chk_allow_listwise_drop", "Confirm listwise row deletion (if missing values exist)", value = FALSE),
            shiny::uiOutput("estimator_warning_ui")
          ),
          bslib::accordion(
            open = FALSE,
            bslib::accordion_panel("Optional Nested Model (LRT)", shiny::textAreaInput("in_nested_syntax", NULL, rows = 3, placeholder = "Optional lavaan syntax for lavTestLRT()...")),
            bslib::accordion_panel("Extra Custom Syntax", shiny::textAreaInput("in_extra_syntax", NULL, rows = 2, placeholder = "Optional extra lavaan lines...")),
            bslib::accordion_panel("Live Compiled Syntax", shiny::uiOutput("ui_compiled_syntax"))
          )
        )
      ),
      shiny::div(
        class = "col-lg-8",
        bslib::card(
          fill = FALSE,
          class = "card-no-scroll",
          bslib::card_header("Live SEM Path Canvas (Drag & Drop Palette)"),
          shiny::div(
            class = "shape-palette-bar d-block",
            shiny::div(
              class = "row g-2 align-items-center mb-2 btn-align-row",
              shiny::div(class = "col-md-5", shiny::selectizeInput("in_drop_name", NULL, choices = NULL, options = list(placeholder = "Pick variable or type name (e.g., I, L, gp1)...", create = TRUE))),
              shiny::div(class = "col-md-7 d-flex gap-2",
                shiny::actionButton("btn_quick_oval", "◯ Oval (Latent)", class = "btn-outline-primary btn-sm flex-fill"),
                shiny::actionButton("btn_quick_rect", "▭ Box (Observed)", class = "btn-outline-dark btn-sm flex-fill"),
                shiny::actionButton("btn_quick_err",  "○ Error (e)", class = "btn-outline-warning btn-sm flex-fill")
              )
            ),
            shiny::div(
              class = "row g-2 align-items-center btn-align-row",
              shiny::div(class = "col-md-3", shiny::selectizeInput("in_ql_from", NULL, choices = NULL, options = list(placeholder = "From...", create = TRUE))),
              shiny::div(class = "col-md-2", shiny::selectInput("in_ql_op", NULL, choices = c("=~" = "=~", "~" = "~", "~~" = "~~"), selected = "~")),
              shiny::div(class = "col-md-3", shiny::selectizeInput("in_ql_to", NULL, choices = NULL, options = list(placeholder = "To...", create = TRUE))),
              shiny::div(class = "col-md-2", shiny::textInput("in_ql_val", NULL, value = "", placeholder = "Val (1,0)")),
              shiny::div(class = "col-md-2 d-flex gap-1",
                shiny::actionButton("btn_quick_link", "+ Arrow", class = "btn-success btn-sm flex-fill"),
                shiny::actionButton("btn_ql_undo", "↩", class = "btn-outline-danger btn-sm", title = "Undo last palette action")
              )
            )
          ),
          sem_legend_strip_ui(),
          shiny::div(class = "sem-canvas-wrap", visNetwork::visNetworkOutput("vis_builder_live", height = "540px")),
          shiny::uiOutput("ui_all_block_cards")
        )
      )
    )
  ),

  # --- TAB 3: Gates A & B ---
  bslib::nav_panel(
    "3. Checks (A & B)",
    shiny::div(class = "step-guide", shiny::strong("Step 3: "), "Run Gate A (schema & missingness), then Gate B (normality, Mardia, Mahalanobis outliers, covariance matrix PD check)."),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Gate A: Schema & Missing",
        shiny::div(
          class = "p-2",
          shiny::div(
            class = "row g-3 align-items-end mb-3 btn-align-row",
            shiny::div(class = "col-md-4", shiny::numericInput("in_miss_thresh", "Max Missingness (%) Allowed", value = 20, min = 0, max = 95, step = 1)),
            shiny::div(class = "col-md-3", shiny::actionButton("btn_run_gate_a", "Run Gate A", class = "btn-primary w-100")),
            shiny::div(class = "col-md-5", shiny::uiOutput("gate_a_status_banner"))
          ),
          DT::DTOutput("dt_gate_a"),
          plotly::plotlyOutput("plt_gate_a_miss", height = "290px")
        )
      ),
      bslib::nav_panel(
        "Gate B: Normality & Outliers",
        shiny::div(
          class = "p-2",
          shiny::div(
            class = "row g-3 align-items-end mb-3 btn-align-row",
            shiny::div(class = "col-md-4", shiny::numericInput("in_maha_alpha", "Outlier Cutoff (alpha)", value = 0.001, min = 0.0001, max = 0.05, step = 0.001)),
            shiny::div(class = "col-md-3", shiny::actionButton("btn_run_gate_b", "Run Gate B (Needs A)", class = "btn-primary w-100")),
            shiny::div(class = "col-md-5", shiny::uiOutput("gate_b_status_banner"))
          ),
          shiny::uiOutput("gate_b_pd_summary"),
          bslib::accordion(
            open = "Mardia Multivariate Check",
            bslib::accordion_panel("Mardia Multivariate Check", DT::DTOutput("dt_mardia")),
            bslib::accordion_panel("Univariate Skew & Kurtosis", DT::DTOutput("dt_univariate")),
            bslib::accordion_panel("Mahalanobis Outliers", DT::DTOutput("dt_mahalanobis"))
          )
        )
      )
    )
  ),

  # --- TAB 4: Gate C ---
  bslib::nav_panel(
    "4. Identify (C)",
    shiny::div(class = "step-guide", shiny::strong("Step 4: "), "Verify identification (df >= 0 AND a local rank check) and inspect your full pre-fit diagram."),
    bslib::card(
      bslib::card_header("Gate C — Model Identification Check"),
      shiny::div(
        class = "row g-3 align-items-center mb-3",
        shiny::div(class = "col-md-4", shiny::actionButton("btn_run_gate_c", "Run Gate C (Needs B)", class = "btn-primary w-100")),
        shiny::div(class = "col-md-8", shiny::uiOutput("gate_c_status_banner"))
      ),
      shiny::div(
        class = "row g-3 mb-3",
        shiny::div(class = "col-md-3", bslib::value_box("Observed (s)", shiny::textOutput("vb_id_s"), theme = "secondary")),
        shiny::div(class = "col-md-3", bslib::value_box("Knowns (sample moments)", shiny::textOutput("vb_id_knowns"), theme = "primary")),
        shiny::div(class = "col-md-3", bslib::value_box("Free Params (t)", shiny::textOutput("vb_id_t"), theme = "warning")),
        shiny::div(class = "col-md-3", bslib::value_box("Implied df", shiny::textOutput("vb_id_df"), theme = "success"))
      ),
      sem_legend_strip_ui(),
      shiny::div(class = "sem-canvas-wrap", visNetwork::visNetworkOutput("vis_prefit", height = "520px"))
    )
  ),

  # --- TAB 5: Fit Diagram (Hero + Click Inspector + Validity + Mediation + MI Trial) ---
  bslib::nav_panel(
    "5. Fit Diagram",
    shiny::div(class = "step-guide", shiny::strong("Step 5: "), "Click any oval or rectangle on the Post-Fit Diagram to inspect its Role (Exogenous/Endogenous), R², paths, and biggest residual mismatch."),
    bslib::card(
      fill = FALSE,
      class = "card-no-scroll",
      shiny::div(
        class = "row g-3 align-items-center btn-align-row",
        shiny::div(class = "col-md-3", shiny::actionButton("btn_run_fit", "Fit SEM Model", class = "btn-success w-100")),
        shiny::div(class = "col-md-3", shiny::checkboxInput("chk_show_numbers", "Show Numbers on Arrows", value = TRUE)),
        shiny::div(class = "col-md-2", shiny::numericInput("in_mi_cutoff", "MI Filter >=", value = 10, min = 3.84, step = 1)),
        shiny::div(class = "col-md-4", shiny::uiOutput("fit_status_banner"))
      )
    ),
    shiny::div(class = "mb-3"),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Post-Fit Diagram (Hero)",
        shiny::div(
          class = "p-2",
          sem_legend_strip_ui(),
          shiny::div(class = "sem-canvas-wrap", visNetwork::visNetworkOutput("vis_postfit", height = "560px")),
          shiny::uiOutput("ui_node_inspector")
        )
      ),
      bslib::nav_panel("Fit Indices", shiny::div(class = "p-2", DT::DTOutput("dt_fit_measures"), plotly::plotlyOutput("plt_fit_indices", height = "320px"))),
      bslib::nav_panel(
        "α / ω / CR / AVE / Discriminant",
        shiny::div(
          class = "p-2",
          shiny::tags$h6("Reliability (α, ω, CR) & Convergent Validity (AVE). ω and CR are the same quantity here: report one.", class = "fw-bold"),
          DT::DTOutput("dt_cr_ave"),
          shiny::tags$h6("Discriminant Validity — HTMT Matrix (< 0.85 strict / < 0.90 liberal)", class = "fw-bold mt-3"),
          DT::DTOutput("dt_htmt"),
          shiny::tags$h6("Discriminant Validity — Fornell-Larcker Criterion (√AVE on diagonal)", class = "fw-bold mt-3"),
          DT::DTOutput("dt_fornell_larcker")
        )
      ),
      bslib::nav_panel(
        "APA 7th Report",
        shiny::div(
          class = "p-2",
          shiny::tags$h6("Publication-Ready APA 7th Edition Results Narrative", class = "fw-bold"),
          shiny::div(class = "small text-muted mb-2", "Auto-generated directly from the active fitted model estimates, fit indices, reliability/validity metrics, and indirect-effect CIs."),
          shiny::uiOutput("ui_apa_report")
        )
      ),
      bslib::nav_panel(
        "Hypotheses & Mediation (95% CI)",
        shiny::div(
          class = "p-2",
          shiny::tags$h6("Hypothesis Summary Table (Direct & Indirect Paths, alpha = 0.05)", class = "fw-bold"),
          DT::DTOutput("dt_hypothesis"),
          shiny::tags$h6("Mediation Effects — Direct, Indirect (a × b) & Total with 95% CI", class = "fw-bold mt-3"),
          shiny::div(class = "small text-muted mb-2", "Primary 95% CI (unstandardized): 20,000-draw Monte Carlo using the full parameter covariance matrix, with first-order Delta-method CI and Sobel test alongside. Single datasets can switch to a percentile Bootstrap below (same model and estimator). Total effects include the direct path. Chains up to 6 edges are enumerated; truncation is warned if hit."),
          shiny::div(
            class = "row g-2 align-items-end mb-2 btn-align-row",
            shiny::div(class = "col-md-3", shiny::numericInput("in_boot_r", "Bootstrap Draws (single data)", value = 2000, min = 200, max = 10000, step = 100)),
            shiny::div(class = "col-md-4", shiny::actionButton("btn_run_boot_med", "Run Bootstrap Mediation CI", class = "btn-outline-primary w-100"))
          ),
          DT::DTOutput("dt_mediation")
        )
      ),
      bslib::nav_panel("Loadings & R²", shiny::div(class = "p-2", plotly::plotlyOutput("plt_loading_forest", height = "340px"), DT::DTOutput("dt_std_loadings"), DT::DTOutput("dt_r2"))),
      bslib::nav_panel("Residuals (S - Sigma)", shiny::div(class = "p-2", plotly::plotlyOutput("plt_res_heatmap", height = "420px"), shiny::tags$h6("Raw covariance residuals", class = "fw-bold mt-2"), DT::DTOutput("dt_res_matrix"), shiny::tags$h6("Correlation residuals (|r| > 0.10 worth review)", class = "fw-bold mt-3"), DT::DTOutput("dt_res_cor"))),
      bslib::nav_panel(
        "Heywood & MI Sandbox",
        shiny::div(
          class = "p-2",
          shiny::div(
            class = "row g-3 align-items-end mb-2 btn-align-row",
            shiny::div(class = "col-md-4", shiny::actionButton("btn_test_top_mi", "Test Top MI Suggestion", class = "btn-outline-primary w-100")),
            shiny::div(class = "col-md-4", shiny::actionButton("btn_keep_top_mi", "Keep Tested Change", class = "btn-success w-100")),
            shiny::div(class = "col-md-4", shiny::actionButton("btn_undo_top_mi", "Undo Trial", class = "btn-outline-danger w-100"))
          ),
          shiny::textInput("in_mi_reason", "Theoretical Reason (REQUIRED to keep any modification index)", value = "", placeholder = "e.g., Shared wording method effect between x7 and x8..."),
          shiny::uiOutput("ui_mi_trial_status"),
          DT::DTOutput("dt_mi_trial_compare"),
          shiny::tags$h6("Kept MI Change Log", class = "fw-bold mt-3"),
          DT::DTOutput("dt_mi_history"),
          shiny::tags$h6("Heywood Check", class = "fw-bold mt-3"),
          DT::DTOutput("dt_heywood"),
          shiny::tags$h6("Filtered Modification Indices", class = "fw-bold mt-3"),
          DT::DTOutput("dt_modindices")
        )
      ),
      bslib::nav_panel("Nested LRT", shiny::div(class = "p-2", DT::DTOutput("dt_nested_lrt"))),
      bslib::nav_panel("Multigroup Invariance", shiny::div(class = "p-2",
        shiny::selectInput("in_group_var", "Grouping variable (2 to 10 groups)", choices = NULL),
        shiny::actionButton("btn_run_invariance", "Test invariance", class = "btn-primary mb-2"),
        shiny::div(class = "small text-muted", "Uses observed data (FIML or listwise). Holds = CFI drop <= .010 and RMSEA rise <= .015 (Chen, 2007)."),
        DT::DTOutput("dt_invariance"), shiny::h6("Group estimates (configural, standardized)"), DT::DTOutput("dt_group_est")))
    )
  ),

  # --- TAB 6: 3D Diagnostics ---
  bslib::nav_panel(
    "6. 3D Diagnostics",
    shiny::div(class = "step-guide", shiny::strong("Step 6: "), "Inspect 3D residual surfaces and factor loading/score diagnostics."),
    shiny::div(
      class = "row g-3 mb-3",
      shiny::div(class = "col-lg-6", bslib::card(bslib::card_header("3D Residual Surface |S - Sigma_hat|"), plotly::plotlyOutput("plt_3d_res_surface", height = "420px"))),
      shiny::div(class = "col-lg-6", bslib::card(bslib::card_header("3D Factor Scores / Loadings"), plotly::plotlyOutput("plt_3d_factor_scatter", height = "420px")))
    )
  ),

  # --- TAB 7: Dedicated Hard-Lock Export ---
  bslib::nav_panel(
    "7. Export",
    shiny::div(class = "step-guide", shiny::strong("Step 7: "), "Export your reproducible sem_run_locked.R script, static PNG/SVG path diagrams, interactive HTML path diagrams, Excel audit workbook, and CSVs."),
    bslib::card(
      fill = FALSE,
      class = "card-no-scroll mb-3",
      bslib::card_header("Hard-Lock Export Bundle"),
      shiny::div(
        class = "row g-2 align-items-end mb-2 btn-align-row",
        shiny::div(class = "col-md-3", shiny::textInput("export_out_dir", "Output Folder Name", value = "sem_hardlock_output")),
        shiny::div(class = "col-md-3", shiny::downloadButton("btn_hardlock_zip", "Download Hard-Lock ZIP", class = "btn-success w-100")),
        shiny::div(class = "col-md-2", shiny::downloadButton("btn_export_xlsx", "Excel (.xlsx)", class = "btn-outline-primary w-100")),
        shiny::div(class = "col-md-2", shiny::downloadButton("btn_export_svg", "SVG Diagram", class = "btn-outline-secondary w-100")),
        shiny::div(class = "col-md-2", shiny::actionButton("btn_write_disk", "Write to Dir", class = "btn-warning w-100"))
      ),
      shiny::div(class = "small text-muted", "ZIP & Write to Dir include static PNG/SVG path diagrams, interactive HTML path diagrams, Excel audit workbook, CSVs (incl. matrix sanity & exogenous moments audits), and standalone sem_run_locked.R.")
    ),
    bslib::card(
      fill = FALSE,
      class = "card-no-scroll",
      bslib::accordion(
        open = FALSE,
        bslib::accordion_panel("Preview Standalone Script (sem_run_locked.R)", shiny::uiOutput("ui_locked_script_preview")),
        bslib::accordion_panel("Pipeline Audit Log", DT::DTOutput("dt_audit_log"))
      )
    )
  ),
  bslib::nav_spacer(),
  bslib::nav_item(bslib::input_dark_mode(id = "dark_mode", mode = "light"))
)

# ==============================================================================
# 4. SERVER LOGIC & REACTIVE STATE ARCHITECTURE
# ==============================================================================
server <- function(input, output, session) {

  df_raw  <- shiny::reactiveVal(NULL)
  df_proc <- shiny::reactiveVal(NULL)
  data_source_name <- shiny::reactiveVal("data.csv")
  is_imputed <- shiny::reactiveVal(FALSE)

  latent_blocks <- shiny::reactiveVal(tibble::tibble(latent = character(), indicators = character(), weights = character()))
  struct_blocks <- shiny::reactiveVal(tibble::tibble(predictors = character(), outcome = character()))
  cov_blocks    <- shiny::reactiveVal(tibble::tibble(var_a = character(), var_b = character()))
  canvas_nodes  <- shiny::reactiveVal(tibble::tibble(id = character(), shape = character(), value_label = character(), x = numeric(), y = numeric()))
  saved_positions <- shiny::reactiveVal(list())
  shiny::observeEvent(input$builder_node_dragged, {
    pos <- input$builder_node_dragged
    if (is.null(pos) || length(pos) == 0L) return()
    cur <- saved_positions()
    for (nm in names(pos)) {
      xy <- pos[[nm]]
      if (!is.null(xy) && !is.null(xy$x) && !is.null(xy$y)) {
        cur[[nm]] <- c(as.numeric(xy$x), as.numeric(xy$y))
      }
    }
    saved_positions(cur)
  })
  palette_history <- shiny::reactiveVal(list())
  push_palette_snapshot <- function() {
    hist <- palette_history()
    snap <- list(
      lb = latent_blocks(),
      sb = struct_blocks(),
      cb = cov_blocks(),
      cn = canvas_nodes(),
      ex = if (is.null(input$in_extra_syntax)) "" else input$in_extra_syntax
    )
    hist[[length(hist) + 1L]] <- snap
    if (length(hist) > 30L) hist <- hist[-1L]
    palette_history(hist)
  }

  gates <- shiny::reactiveValues(data = FALSE, A = FALSE, B = FALSE, C = FALSE, fit = FALSE)
  res_mcar   <- shiny::reactiveVal(NULL)
  res_mice   <- shiny::reactiveVal(NULL)
  res_gate_a <- shiny::reactiveVal(NULL)
  res_gate_b <- shiny::reactiveVal(NULL)
  res_gate_c <- shiny::reactiveVal(NULL)
  res_fit    <- shiny::reactiveVal(NULL)
  mi_trial   <- shiny::reactiveVal(NULL)
  suppress_next_invalidation <- shiny::reactiveVal(FALSE)
  extra_syntax_rv <- shiny::reactiveVal("")
  mi_history <- shiny::reactiveVal(tibble::tibble(Timestamp = character(), Change = character(), Theoretical_Reason = character()))

  audit_log <- shiny::reactiveVal(
    tibble::tibble(Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Stage = "INIT", Action = "App initialized", Details = "Hard-lock gatekeeper active.", Source = "session")
  )

  log_audit <- function(stage, action, details = "", source = "session") {
    audit_log(dplyr::bind_rows(
      tibble::tibble(Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Stage = stage, Action = action, Details = details, Source = source),
      audit_log()
    ))
  }

  invalidate_from <- function(stage) {
    if (stage == "data") {
      gates$data <- FALSE; gates$A <- FALSE; gates$B <- FALSE; gates$C <- FALSE; gates$fit <- FALSE
      res_mcar(NULL); res_mice(NULL); res_gate_a(NULL); res_gate_b(NULL); res_gate_c(NULL); res_fit(NULL); mi_trial(NULL); is_imputed(FALSE)
    } else if (stage == "A") {
      gates$A <- FALSE; gates$B <- FALSE; gates$C <- FALSE; gates$fit <- FALSE
      res_gate_a(NULL); res_gate_b(NULL); res_gate_c(NULL); res_fit(NULL); mi_trial(NULL)
    } else if (stage == "B") {
      gates$B <- FALSE; gates$C <- FALSE; gates$fit <- FALSE
      res_gate_b(NULL); res_gate_c(NULL); res_fit(NULL); mi_trial(NULL)
    } else if (stage == "C") {
      gates$C <- FALSE; gates$fit <- FALSE
      res_gate_c(NULL); res_fit(NULL); mi_trial(NULL)
    } else if (stage == "fit") {
      gates$fit <- FALSE; res_fit(NULL); mi_trial(NULL)
    }
  }



  # Imputed data are used ONLY under the mice_hitl strategy. FIML / listwise always see the raw file.
  model_data <- function() {
    if (identical(input$in_missing, "mice_hitl") && !is.null(res_mice())) {
      restore_numeric_cols(df_proc(), df_raw(), input$in_ordinal_vars)
    } else df_raw()
  }

  update_builder_choices_from_data <- function(df) {
    if (is.null(df)) return(invisible(NULL))
    cols <- names(df); grps <- detect_column_groups(cols)
    lat_choices <- unique(c(names(grps), cols))
    lbls <- vapply(cols, function(cn) {
      nm_na <- sum(is.na(df[[cn]]))
      sprintf("%s (%s%s)", cn, if (is.numeric(df[[cn]])) "num" else class(df[[cn]])[1], if (nm_na > 0) sprintf(", %d NA", nm_na) else "")
    }, character(1))
    shiny::updateSelectizeInput(session, "in_latent_name", choices = lat_choices, selected = character(), server = FALSE)
    shiny::updateSelectizeInput(session, "in_latent_items", choices = stats::setNames(cols, lbls), selected = character(), server = FALSE)
    cur_ord <- intersect(shiny::isolate(input$in_ordinal_vars), cols)
    shiny::updateSelectizeInput(session, "in_ordinal_vars", choices = stats::setNames(cols, lbls), selected = cur_ord, server = FALSE)
  }

  shiny::observe({
    d <- df_proc(); lb <- latent_blocks(); cn <- canvas_nodes()
    all_nodes <- unique(c(if (nrow(lb) > 0) lb$latent else character(), if (nrow(cn) > 0) cn$id else character(), if (!is.null(d)) names(d) else character()))
    cur_sx <- shiny::isolate(input$in_struct_x); cur_sx <- intersect(cur_sx, all_nodes)
    cur_sy <- shiny::isolate(input$in_struct_y); cur_sy <- if (!is.null(cur_sy) && cur_sy %in% all_nodes) cur_sy else character(0)
    cur_ca <- shiny::isolate(input$in_cov_a);    cur_ca <- if (!is.null(cur_ca) && cur_ca %in% all_nodes) cur_ca else character(0)
    cur_cb <- shiny::isolate(input$in_cov_b);    cur_cb <- if (!is.null(cur_cb) && cur_cb %in% all_nodes) cur_cb else character(0)
    cur_qf <- shiny::isolate(input$in_ql_from);  cur_qf <- if (!is.null(cur_qf) && nzchar(cur_qf)) cur_qf else character(0)
    cur_qt <- shiny::isolate(input$in_ql_to);    cur_qt <- if (!is.null(cur_qt) && nzchar(cur_qt)) cur_qt else character(0)
    cur_dn <- shiny::isolate(input$in_drop_name); cur_dn <- if (!is.null(cur_dn) && nzchar(cur_dn)) cur_dn else character(0)
    all_dn <- unique(c(if (!is.null(d)) names(d) else character(), all_nodes))
    shiny::updateSelectizeInput(session, "in_drop_name", choices = all_dn, selected = cur_dn, server = FALSE)
    shiny::updateSelectizeInput(session, "in_struct_x",  choices = all_nodes, selected = cur_sx, server = FALSE)
    shiny::updateSelectizeInput(session, "in_struct_y",  choices = all_nodes, selected = cur_sy, server = FALSE)
    shiny::updateSelectizeInput(session, "in_cov_a",     choices = all_nodes, selected = cur_ca, server = FALSE)
    shiny::updateSelectizeInput(session, "in_cov_b",     choices = all_nodes, selected = cur_cb, server = FALSE)
    shiny::updateSelectizeInput(session, "in_ql_from",   choices = unique(c(all_nodes, cur_qf)), selected = cur_qf, server = FALSE)
    shiny::updateSelectizeInput(session, "in_ql_to",     choices = unique(c(all_nodes, cur_qt)), selected = cur_qt, server = FALSE)
  })

  shiny::observe({
    shinyjs::toggleState("btn_run_gate_a",   condition = isTRUE(gates$data) && nrow(latent_blocks()) > 0)
    shinyjs::toggleState("btn_run_gate_b",   condition = isTRUE(gates$A))
    shinyjs::toggleState("btn_run_gate_c",   condition = isTRUE(gates$B))
    shinyjs::toggleState("btn_run_fit",      condition = isTRUE(gates$C))
    shinyjs::toggleState("btn_run_mcar",     condition = isTRUE(gates$data))
    shinyjs::toggleState("btn_run_mice",     condition = isTRUE(gates$data))
    shinyjs::toggleState("btn_test_top_mi",  condition = isTRUE(gates$fit))
    shinyjs::toggleState("btn_keep_top_mi",  condition = !is.null(mi_trial()))
    shinyjs::toggleState("btn_undo_top_mi",  condition = !is.null(mi_trial()))
    shinyjs::toggleState("btn_hardlock_zip", condition = isTRUE(gates$data))
    shinyjs::toggleState("btn_write_disk",   condition = isTRUE(gates$data))
  })

  badge_html <- function(label, state) {
    cls <- switch(state, "PASS" = "gate-badge gate-pass", "READY" = "gate-badge gate-ready", "FAIL" = "gate-badge gate-fail", "WARN" = "gate-badge gate-ready", "gate-badge gate-locked")
    shiny::div(class = "gate-row", shiny::span(label), shiny::span(state, class = cls))
  }

  inv_res <- shiny::reactiveVal(NULL)
  shiny::observeEvent(df_raw(), {
    d <- df_raw(); k <- vapply(d, function(x) length(unique(stats::na.omit(x))), integer(1))
    shiny::updateSelectInput(session, "in_group_var", choices = names(d)[k >= 2L & k <= 10L])
  })
  shiny::observeEvent(input$btn_run_invariance, {
    tryCatch({
      rf <- res_fit(); if (is.null(rf)) stop("Fit the model first.")
      if (isTRUE(rf$is_lgcm) || length(rf$ordinal_used)) stop("Invariance testing here covers continuous, non-growth models only.")
      shiny::withProgress(message = "Testing invariance...", value = 0.4, {
        ir <- run_invariance(rf$syntax_used, as.data.frame(df_raw()), input$in_group_var, rf$estimator_used, allow_listwise = isTRUE(input$chk_allow_listwise_drop))
        inv_res(c(ir, run_id = rf$run_id))
        n_inv <- if (!is.null(ir$table) && "N_Used" %in% names(ir$table)) ir$table$N_Used[1L] else NA_integer_
        miss_inv <- if (!is.null(ir$table) && "Missing" %in% names(ir$table)) as.character(ir$table$Missing[1L]) else "unknown"
        log_audit("INVARIANCE", "Completed", sprintf("group=%s | est=%s | miss=%s | N_used=%s", input$in_group_var, rf$estimator_used, miss_inv, as.character(n_inv)))
      })
    }, error = function(e) shiny::showNotification(paste("Invariance error:", conditionMessage(e)), type = "error", duration = 8))
  })
  inv_current <- function() { r <- inv_res(); rf <- res_fit(); if (!is.null(r) && !is.null(rf) && identical(r$run_id, rf$run_id)) r }
  output$dt_invariance <- DT::renderDT({ r <- inv_current(); shiny::req(r); DT::datatable(r$table, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) })
  output$dt_group_est <- DT::renderDT({ r <- inv_current(); shiny::req(r); DT::datatable(r$estimates, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE)) })

  output$sidebar_gate_badges <- shiny::renderUI({
    st_data <- if (isTRUE(gates$data)) "PASS" else "READY"
    st_a    <- if (isTRUE(gates$A)) "PASS" else if (isTRUE(gates$data) && nrow(latent_blocks()) > 0) "READY" else "LOCKED"
    st_b    <- if (isTRUE(gates$B)) (if (isTRUE(startsWith(res_gate_b()$gb_status, "WARN"))) "WARN" else "PASS") else if (isTRUE(gates$A)) "READY" else "LOCKED"
    st_c    <- if (isTRUE(gates$C)) "PASS" else if (isTRUE(gates$B)) "READY" else "LOCKED"
    st_fit  <- if (isTRUE(gates$fit)) (if (length(weak_fit(res_fit())) || isTRUE(res_fit()$heywood$has_heywood)) "WARN" else "PASS") else if (isTRUE(gates$C)) "READY" else "LOCKED"
    shiny::tagList(badge_html("0. Data", st_data), badge_html("A. Schema & NA", st_a), badge_html("B. Normality", st_b), badge_html("C. Identify", st_c), badge_html("D. SEM Fit", st_fit))
  })

  # Upload / Demo / Reset
  shiny::observeEvent(input$data_file, {
    shiny::req(input$data_file)
    tryCatch({
      ext_up <- tolower(tools::file_ext(input$data_file$name))
      if (ext_up %in% c("xlsx", "xls")) {
        sh_all <- tryCatch(readxl::excel_sheets(input$data_file$datapath), error = function(e) character())
        sel_sh <- tryCatch(detect_excel_data_sheet(input$data_file$datapath), error = function(e) if (length(sh_all) > 0L) sh_all[1L] else NULL)
        shiny::updateSelectInput(session, "in_excel_sheet", choices = sh_all, selected = sel_sh)
      } else {
        shiny::updateSelectInput(session, "in_excel_sheet", choices = character(0))
      }
      parsed <- parse_sem_upload(input$data_file$datapath, input$data_file$name, na_strings = parse_na_codes())
      df_raw(parsed); df_proc(parsed); is_imputed(FALSE); res_mcar(NULL); res_mice(NULL)
      # Clear stale model state from any previous dataset before auto-loading
      latent_blocks(tibble::tibble(latent = character(), indicators = character(), weights = character()))
      struct_blocks(tibble::tibble(predictors = character(), outcome = character()))
      cov_blocks(tibble::tibble(var_a = character(), var_b = character()))
      canvas_nodes(tibble::tibble(id = character(), shape = character(), value_label = character(), x = numeric(), y = numeric()))
      saved_positions(list()); palette_history(list())
      mi_history(tibble::tibble(Timestamp = character(), Change = character(), Theoretical_Reason = character()))
      extra_syntax_rv("")
      shiny::updateTextAreaInput(session, "in_extra_syntax", value = "")
      data_source_name(input$data_file$name); invalidate_from("A"); gates$data <- TRUE
      update_builder_choices_from_data(parsed)
      log_audit("DATA", "Uploaded dataset", sprintf("%s (N=%d, p=%d)", input$data_file$name, nrow(parsed), ncol(parsed)), source = "upload")

      # Auto-read embedded 'Model_Syntax' (+ optional 'Positions') sheet from Excel workbooks
      spec <- parse_excel_model_spec(input$data_file$datapath, input$data_file$name, avail_cols = names(parsed))
      if (!is.null(spec) && isTRUE(spec$found)) {
        if (!is.null(spec$error)) {
          log_audit("AUTO-MODEL", "Syntax sheet parse error", spec$error)
          shiny::showNotification(sprintf("Loaded %s (%d rows, %d cols), but skipped '%s': %s",
            input$data_file$name, nrow(parsed), ncol(parsed), spec$sheet_name, spec$error), type = "warning", duration = 9)
        } else {
          latent_blocks(spec$latent_tbl)
          struct_blocks(spec$struct_tbl)
          cov_blocks(spec$cov_tbl)
          if (length(spec$positions) > 0L) saved_positions(spec$positions)
          if (length(spec$settings) > 0L) {
            st <- spec$settings
            if (!is.null(st$estimator) && toupper(st$estimator) %in% c("ML", "MLR", "MLM", "WLSMV", "DWLS", "ULS")) {
              shiny::updateRadioButtons(session, "in_estimator", selected = toupper(st$estimator))
            }
            if (!is.null(st$missing) && tolower(st$missing) %in% c("fiml", "listwise", "mice_hitl")) {
              shiny::updateRadioButtons(session, "in_missing", selected = tolower(st$missing))
            }
            if (!is.null(st$ordinal_vars)) {
              ov <- trimws(unlist(strsplit(st$ordinal_vars, "[,;]")))
              ov <- unique(vapply(ov[nzchar(ov)], align_var_name, character(1), avail_cols = names(parsed)))
              ov <- intersect(ov, names(parsed))
              if (length(ov) > 0L) shiny::updateSelectizeInput(session, "in_ordinal_vars", selected = ov)
            }
            if (!is.null(st$mi_cutoff) && is.finite(suppressWarnings(as.numeric(st$mi_cutoff)))) {
              shiny::updateNumericInput(session, "in_mi_cutoff", value = as.numeric(st$mi_cutoff))
            }
            if (!is.null(st$boot_r) && is.finite(suppressWarnings(as.numeric(st$boot_r)))) {
              shiny::updateNumericInput(session, "in_boot_r", value = as.integer(st$boot_r))
            }
          }
          if (nzchar(trimws(spec$extra_syntax))) {
            extra_syntax_rv(spec$extra_syntax)
            shiny::updateTextAreaInput(session, "in_extra_syntax", value = spec$extra_syntax)
          }
          msg <- sprintf("Loaded %s (%d rows, %d cols) + auto-built model from '%s' (%d latent, %d regression, %d covariance%s)!",
                         input$data_file$name, nrow(parsed), ncol(parsed), spec$sheet_name,
                         nrow(spec$latent_tbl), nrow(spec$struct_tbl), nrow(spec$cov_tbl),
                         if (length(spec$positions) > 0L) sprintf(", %d node positions", length(spec$positions)) else "")
          log_audit("AUTO-MODEL", "Auto-loaded Excel model", msg)
          shiny::showNotification(msg, type = "message", duration = 8)
          if (length(spec$missing_vars) > 0L) {
            shiny::showNotification(sprintf("Model references column(s) missing from Sheet 1: %s",
              paste(spec$missing_vars, collapse = ", ")), type = "warning", duration = 10)
          }
        }
      } else {
        shiny::showNotification(sprintf("Loaded %s (%d rows, %d cols).", input$data_file$name, nrow(parsed), ncol(parsed)), type = "message")
      }
    }, error = function(e) {
      log_audit("DATA_ERROR", "Upload failed (no fallback)", conditionMessage(e), source = "upload")
      shiny::showNotification(paste("Upload error (no demo fallback applied):", conditionMessage(e)), type = "error", duration = 8)
    })
  })

  # Free Drag-and-Play Block observers (stay outside model syntax until connected)
  shiny::observeEvent(input$btn_add_free_node, {
    nm <- trimws(input$in_free_node_name)
    if (!nzchar(nm)) { shiny::showNotification("Enter a block name.", type = "warning"); return() }
    nm_clean <- make.names(nm)
    cur <- canvas_nodes()
    idx <- nrow(cur)
    new_row <- tibble::tibble(
      id = nm_clean,
      shape = input$in_free_node_shape,
      value_label = trimws(input$in_free_node_val),
      x = 180 + (idx %% 3L) * 140,
      y = -180 + floor(idx / 3L) * 100
    )
    canvas_nodes(dplyr::bind_rows(cur %>% dplyr::filter(.data$id != nm_clean), new_row))
    shiny::updateTextInput(session, "in_free_node_name", value = "")
    shiny::updateTextInput(session, "in_free_node_val", value = "")
    log_audit("BUILDER", "Added free canvas block", sprintf("%s (%s%s)", nm_clean, new_row$shape, if (nzchar(new_row$value_label)) paste0(", val=", new_row$value_label) else ""))
    shiny::showNotification(sprintf("Added '%s' to canvas — drag it anywhere or wire it up in A/B/C.", nm_clean), type = "message")
  })
  shiny::observeEvent(input$btn_remove_free_node, {
    cur <- canvas_nodes(); if (nrow(cur) == 0L) return()
    canvas_nodes(cur[-nrow(cur), , drop = FALSE])
  })

  # Instant 1-Click Shape-Drop Palette (Oval, Box, Error)
  drop_quick_shape <- function(prefix, shape_type) {
    push_palette_snapshot()
    cur <- canvas_nodes()
    typed_nm <- trimws(if (is.null(input$in_drop_name)) "" else input$in_drop_name)
    if (nzchar(typed_nm)) {
      nm <- make.names(typed_nm)
    } else {
      n <- 1L
      repeat {
        nm <- paste0(prefix, n)
        if (!(nm %in% cur$id)) break
        n <- n + 1L
      }
    }
    idx <- nrow(cur)
    new_row <- tibble::tibble(
      id = nm, shape = shape_type, value_label = "",
      x = -220 + (idx %% 4L) * 155,
      y = -160 + floor(idx / 4L) * 110
    )
    canvas_nodes(dplyr::bind_rows(cur %>% dplyr::filter(.data$id != nm), new_row))
    shiny::updateSelectizeInput(session, "in_drop_name", selected = character(0))
    log_audit("PALETTE", "Dropped shape", sprintf("%s (%s)", nm, shape_type))
  }
  shiny::observeEvent(input$btn_quick_oval, { drop_quick_shape("F", "ellipse") })
  shiny::observeEvent(input$btn_quick_rect, { drop_quick_shape("X", "box") })
  shiny::observeEvent(input$btn_quick_err,  { drop_quick_shape("e", "circle") })

  # Instant 1-Click Undo for top Shape-Drop Palette & Quick Link
  shiny::observeEvent(input$btn_ql_undo, {
    hist <- palette_history()
    if (length(hist) == 0L) {
      shiny::showNotification("Nothing to undo yet.", type = "warning"); return()
    }
    snap <- hist[[length(hist)]]
    palette_history(hist[-length(hist)])
    latent_blocks(snap$lb)
    struct_blocks(snap$sb)
    cov_blocks(snap$cb)
    canvas_nodes(snap$cn)
    # Only arm the flag if the text really changes; otherwise it would swallow the NEXT real change
    if (!identical(if (is.null(input$in_extra_syntax)) "" else input$in_extra_syntax, snap$ex)) suppress_next_invalidation(TRUE)
    shiny::updateTextAreaInput(session, "in_extra_syntax", value = snap$ex)
    invalidate_from("A")
    log_audit("PALETTE", "Undo", "Reverted last shape/arrow action.")
    shiny::showNotification("Undid last palette action.", type = "message", duration = 3)
  })

  # Instant 1-Click Arrow / Fixed-Value Connector straight into compiled lavaan syntax
  shiny::observeEvent(input$btn_quick_link, {
    f_nd <- trimws(input$in_ql_from); t_nd <- trimws(input$in_ql_to)
    op_v <- input$in_ql_op; wt_v <- trimws(input$in_ql_val)
    if (!nzchar(f_nd) || !nzchar(t_nd)) {
      shiny::showNotification("Pick both From and To nodes for the arrow.", type = "warning"); return()
    }
    # Block accidental self-loadings (A =~ A) and self-regressions (A ~ A); allow self-covariance/variance (A ~~ A)!
    if (f_nd == t_nd && op_v != "~~") {
      shiny::showNotification(sprintf("Cannot point '%s %s %s' to itself. Pick '~~' for a self-covariance / variance.", f_nd, op_v, t_nd), type = "error", duration = 6)
      return()
    }
    push_palette_snapshot()
    rhs_expr <- if (nzchar(wt_v)) sprintf("%s*%s", wt_v, t_nd) else t_nd
    new_line <- sprintf("%s %s %s", f_nd, op_v, rhs_expr)
    if (op_v == "=~") {
      cur_lb <- latent_blocks()
      if (f_nd %in% cur_lb$latent) {
        idx <- which(cur_lb$latent == f_nd)[1]
        old_inds <- trimws(unlist(strsplit(cur_lb$indicators[idx], ",")))
        old_wts <- split_weights(cur_lb$weights[idx])
        if (length(old_wts) != length(old_inds)) old_wts <- rep("", length(old_inds))
        if (!(t_nd %in% old_inds)) {
          cur_lb$indicators[idx] <- paste(c(old_inds, t_nd), collapse = ", ")
          if (any(nzchar(c(old_wts, wt_v)))) {
            # Blank stays blank (no modifier). "NA*" would free the marker loading and unidentify the factor.
            cur_lb$weights[idx] <- paste(c(old_wts, wt_v), collapse = ", ")
          }
          latent_blocks(cur_lb)
        }
      } else {
        latent_blocks(dplyr::bind_rows(cur_lb, tibble::tibble(latent = f_nd, indicators = t_nd, weights = wt_v)))
      }
    } else if (op_v == "~") {
      cur_ex <- trimws(input$in_extra_syntax)
      # Note lavaan syntax is outcome ~ predictor, so From -> To becomes To ~ From
      reg_rhs <- if (nzchar(wt_v)) sprintf("%s*%s", wt_v, f_nd) else f_nd
      reg_line <- sprintf("%s ~ %s", t_nd, reg_rhs)
      shiny::updateTextAreaInput(session, "in_extra_syntax", value = if (nzchar(cur_ex)) paste(cur_ex, reg_line, sep = "\n") else reg_line)
      new_line <- reg_line
    } else if (op_v == "~~") {
      cur_ex <- trimws(input$in_extra_syntax)
      cov_rhs <- if (nzchar(wt_v)) sprintf("%s*%s", wt_v, t_nd) else t_nd
      cov_line <- sprintf("%s ~~ %s", f_nd, cov_rhs)
      shiny::updateTextAreaInput(session, "in_extra_syntax", value = if (nzchar(cur_ex)) paste(cur_ex, cov_line, sep = "\n") else cov_line)
      new_line <- cov_line
    }
    shiny::updateTextInput(session, "in_ql_val", value = "")
    invalidate_from("A")
    log_audit("PALETTE", "Added quick arrow", new_line)
    shiny::showNotification(sprintf("Added: %s", new_line), type = "message", duration = 4)
  })

  shiny::observeEvent(input$btn_reset_pipeline, {
    invalidate_from("data"); df_raw(NULL); df_proc(NULL)
    latent_blocks(empty_latent_blocks())
    struct_blocks(tibble::tibble(predictors = character(), outcome = character()))
    cov_blocks(tibble::tibble(var_a = character(), var_b = character()))
    canvas_nodes(tibble::tibble(id = character(), shape = character(), value_label = character(), x = numeric(), y = numeric()))
    palette_history(list())
    saved_positions(list())
    shiny::updateSelectizeInput(session, "in_latent_name", choices = character(), selected = character())
    shiny::updateSelectizeInput(session, "in_latent_items", choices = character(), selected = character())
    shiny::updateTextAreaInput(session, "in_nested_syntax", value = "")
    shiny::updateTextAreaInput(session, "in_extra_syntax", value = "")
    shiny::updateSelectizeInput(session, "in_ordinal_vars", choices = character(), selected = character())
    shiny::updateCheckboxInput(session, "chk_allow_listwise_drop", value = FALSE)
    mi_history(tibble::tibble(Timestamp = character(), Change = character(), Theoretical_Reason = character()))
    log_audit("RESET", "Full pipeline reset", "Cleared.")
    shiny::showNotification("Pipeline reset.", type = "warning")
  })

  # --- TAB 1 ---
  output$vb_n_rows     <- shiny::renderText({ if (is.null(df_proc())) "—" else format(nrow(df_proc()), big.mark = ",") })
  output$vb_n_cols     <- shiny::renderText({ if (is.null(df_proc())) "—" else as.character(ncol(df_proc())) })
  output$vb_miss_pct   <- shiny::renderText({ if (is.null(df_proc())) "—" else sprintf("%.2f%%", mean(is.na(df_proc())) * 100) })
  output$vb_data_state <- shiny::renderText({ if (is.null(df_proc())) "Empty" else if (isTRUE(is_imputed())) "Imputed" else "Raw" })
  output$dt_schema     <- DT::renderDT({
    d <- df_proc(); if (is.null(d)) return(DT::datatable(data.frame(Message = "Upload a dataset or load demo.")))
    sc <- tibble::tibble(Column = names(d), Type = vapply(d, function(x) paste(class(x), collapse = "/"), character(1)),
                         N_Missing = vapply(d, function(x) sum(is.na(x)), integer(1)),
                         Missing_Pct = round(vapply(d, function(x) mean(is.na(x)) * 100, numeric(1)), 2),
                         N_Unique = vapply(d, function(x) length(unique(stats::na.omit(x))), integer(1)))
    DT::datatable(sc, options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE)
  })
  output$dt_data_preview <- DT::renderDT({ d <- df_proc(); if (is.null(d)) return(DT::datatable(data.frame(Message = "No data."))); DT::datatable(utils::head(d, 200), options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE) })
  output$dt_imp_plan     <- DT::renderDT({ d <- df_raw(); if (is.null(d)) return(DT::datatable(data.frame(Message = "Upload data."))); DT::datatable(build_imputation_plan(d, ordinal_vars = input$in_ordinal_vars), options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE) })
  shiny::observeEvent(input$btn_run_mcar, { shiny::req(df_raw()); res_mcar(run_littles_mcar_fast(df_raw())); log_audit("IMPUTE", "Little's MCAR", paste(res_mcar()$Scope, "|", res_mcar()$Interpretation)) })
  output$dt_mcar         <- DT::renderDT({ mc <- res_mcar(); if (is.null(mc)) return(DT::datatable(data.frame(Message = "Click Run Little's MCAR."), options = list(dom = "t"))); DT::datatable(mc, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })
  shiny::observeEvent(input$btn_run_mice, {
    shiny::req(df_raw())
    tryCatch({
      shiny::withProgress(message = "Running HITL MICE engine...", value = 0.3, {
        out <- run_hitl_mice_engine(df_raw(), m = input$in_mice_m, maxit = input$in_mice_maxit,
                                    ordinal_vars = input$in_ordinal_vars, ord_mice_method = input$in_ord_mice_method)
        res_mice(out); df_proc(out$completed); is_imputed(isTRUE(out$used_mice)); invalidate_from("A")
        shiny::updateRadioButtons(session, "in_missing", selected = "mice_hitl")
        update_builder_choices_from_data(out$completed)
        log_audit("IMPUTE", "MICE completed", out$note)
        shiny::showNotification(out$note, type = "message", duration = 6)
      })
    }, error = function(e) shiny::showNotification(paste("MICE error:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$ui_mice_status  <- shiny::renderUI({ rm <- res_mice(); if (is.null(rm)) return(NULL); shiny::div(class = "alert alert-success py-2 small mt-2", rm$note) })
  output$dt_imp_profile  <- DT::renderDT({ rm <- res_mice(); if (is.null(rm) || nrow(rm$profile) == 0) return(DT::datatable(data.frame(Message = "Run MICE Imputation first."), options = list(dom = "t"))); DT::datatable(rm$profile, options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE) })

  # --- TAB 2: Block Builder Events ---
  shiny::observeEvent(input$btn_auto_group, {
    d <- df_proc(); if (is.null(d)) { shiny::showNotification("Load data first.", type = "warning"); return() }
    grps <- detect_column_groups(names(d)[vapply(d, is.numeric, logical(1))])
    if (length(grps) == 0) { shiny::showNotification("No shared numeric prefixes found.", type = "warning"); return() }
    tb <- tibble::tibble(latent = make.names(paste0("F_", names(grps))), indicators = vapply(grps, function(v) paste(v, collapse = ", "), character(1)), weights = "")
    latent_blocks(tb); invalidate_from("A")
    log_audit("BUILDER", "Auto-grouped prefixes", sprintf("%d ovals created", nrow(tb)))
    shiny::showNotification(sprintf("Created %d latent ovals.", nrow(tb)), type = "message")
  })
  shiny::observeEvent(input$btn_add_latent, {
    lv <- trimws(input$in_latent_name); items <- input$in_latent_items
    if (!nzchar(lv) || is.null(items) || length(items) == 0) { shiny::showNotification("Pick a latent name and indicators.", type = "warning"); return() }
    lv_clean <- make.names(lv); cur <- latent_blocks()
    wt_txt <- trimws(input$in_latent_weights)
    if (nzchar(wt_txt) && length(split_weights(wt_txt)) != length(items)) {
      shiny::showNotification(sprintf("Give one weight per indicator (%d), or leave the box empty.", length(items)), type = "warning"); return()
    }
    latent_blocks(dplyr::bind_rows(cur %>% dplyr::filter(.data$latent != lv_clean), tibble::tibble(latent = lv_clean, indicators = paste(items, collapse = ", "), weights = wt_txt)))
    invalidate_from("A"); log_audit("BUILDER", "Added latent oval", paste0(format_bracketed_card(lv_clean, items), if (nzchar(wt_txt)) sprintf(" [weights: %s]", wt_txt) else ""))
    shiny::updateSelectizeInput(session, "in_latent_name", selected = character())
    shiny::updateSelectizeInput(session, "in_latent_items", selected = character())
    shiny::updateTextInput(session, "in_latent_weights", value = "")
  })
  shiny::observeEvent(input$btn_remove_latent, {
    cur <- latent_blocks(); if (nrow(cur) == 0) return()
    latent_blocks(cur[-nrow(cur), , drop = FALSE]); invalidate_from("A")
  })
  shiny::observeEvent(input$btn_add_struct, {
    xs <- input$in_struct_x; y <- trimws(input$in_struct_y)
    if (is.null(xs) || length(xs) == 0 || !nzchar(y)) { shiny::showNotification("Pick X and Y.", type = "warning"); return() }
    preds <- paste(setdiff(xs, y), collapse = " + "); if (!nzchar(preds)) return()
    cur <- struct_blocks()
    struct_blocks(dplyr::bind_rows(cur %>% dplyr::filter(.data$outcome != y), tibble::tibble(predictors = preds, outcome = y)))
    invalidate_from("A"); log_audit("BUILDER", "Added X -> Y", sprintf("%s -> %s", preds, y))
    shiny::updateSelectizeInput(session, "in_struct_x", selected = character())
    shiny::updateSelectizeInput(session, "in_struct_y", selected = character())
  })
  shiny::observeEvent(input$btn_clear_struct, { struct_blocks(tibble::tibble(predictors = character(), outcome = character())); invalidate_from("A") })
  shiny::observeEvent(input$btn_add_cov, {
    va <- trimws(input$in_cov_a); vb <- trimws(input$in_cov_b)
    if (!nzchar(va) || !nzchar(vb) || va == vb) { shiny::showNotification("Pick two different variables.", type = "warning"); return() }
    cur <- cov_blocks()
    if (!any((cur$var_a == va & cur$var_b == vb) | (cur$var_a == vb & cur$var_b == va))) {
      cov_blocks(dplyr::bind_rows(cur, tibble::tibble(var_a = va, var_b = vb)))
      invalidate_from("A"); log_audit("BUILDER", "Added covariance", sprintf("%s <-> %s", va, vb))
    }
    shiny::updateSelectizeInput(session, "in_cov_a", selected = character()); shiny::updateSelectizeInput(session, "in_cov_b", selected = character())
  })
  shiny::observeEvent(input$btn_clear_cov, { cov_blocks(tibble::tibble(var_a = character(), var_b = character())); invalidate_from("A") })

  shiny::observeEvent(input$in_extra_syntax, {
    extra_syntax_rv(if (is.null(input$in_extra_syntax)) "" else as.character(input$in_extra_syntax))
  }, ignoreInit = TRUE)

  shiny::observeEvent(list(input$in_nested_syntax, input$in_extra_syntax, input$in_estimator, input$in_missing, input$in_ordinal_vars), {
    if (isTRUE(suppress_next_invalidation())) {
      suppress_next_invalidation(FALSE)
      return()
    }
    if (isTRUE(gates$A) || isTRUE(gates$B) || isTRUE(gates$C) || isTRUE(gates$fit)) invalidate_from("A")
  }, ignoreInit = TRUE)

  compiled_syntax <- shiny::reactive({ compile_lavaan_syntax(latent_blocks(), struct_blocks(), cov_blocks(), extra_syntax_rv()) })
  preview_parsed  <- shiny::reactive({ parse_preview_table(latent_blocks(), struct_blocks(), cov_blocks(), extra_syntax_rv()) })
  output$estimator_warning_ui <- shiny::renderUI({
    msgs <- character()
    d <- df_proc(); inds <- extract_selected_indicators(latent_blocks())
    inds <- intersect(inds, if (!is.null(d)) names(d) else character())
    n_drop <- if (!is.null(d) && length(inds) > 0L) sum(!stats::complete.cases(d[, inds, drop = FALSE])) else 0L
    d_raw <- df_raw()
    if (!is.null(d_raw) && length(inds) > 0L) n_drop <- sum(!stats::complete.cases(d_raw[, intersect(inds, names(d_raw)), drop = FALSE]))
    if (input$in_estimator %in% c("WLSMV", "DWLS", "ULS", "MLM") && identical(input$in_missing, "fiml") && n_drop > 0L) {
      msgs <- c(msgs, sprintf("BLOCKED: %s does not support FIML with %d incomplete rows. Run MICE (Tab 1) or select listwise explicitly.", input$in_estimator, n_drop))
    }
    if (identical(input$in_missing, "listwise") && n_drop > 0L) {
      msgs <- c(msgs, sprintf("WARNING: listwise deletion will drop %d of %d rows (%.1f%%). Check the box above to confirm.", n_drop, nrow(d), 100 * n_drop / nrow(d)))
    }
    ord_use <- intersect(input$in_ordinal_vars, inds)
    if (length(ord_use) > 0L && !(input$in_estimator %in% c("WLSMV", "DWLS", "ULS"))) {
      msgs <- c(msgs, sprintf("BLOCKED: %d ordinal item(s) marked; ML/MLR/MLM cannot fit them. Select WLSMV/DWLS/ULS.", length(ord_use)))
    }
    if (length(msgs) == 0L) return(NULL)
    shiny::div(class = "alert alert-warning py-1 px-2 mt-2 small mb-0", paste(msgs, collapse = "  |  "))
  })
  output$vis_builder_live <- visNetwork::renderVisNetwork({
    pp <- preview_parsed(); cn <- canvas_nodes(); sp <- saved_positions()
    if (is.null(pp)) return(build_sem_visnetwork(NULL, character(), character(), character(), character(), character(), character(), extra_nodes = cn, saved_positions = sp, drag_input_id = "builder_node_dragged", mode = "builder", height_px = "540px"))
    build_sem_visnetwork(pp$par_table, pp$lat_vars, pp$obs_vars, pp$exo_lat, pp$endo_lat, pp$exo_obs, pp$endo_obs, extra_nodes = cn, saved_positions = sp, drag_input_id = "builder_node_dragged", mode = "builder", height_px = "540px")
  })
  output$ui_all_block_cards <- shiny::renderUI({
    lb <- latent_blocks(); sb <- struct_blocks(); cb <- cov_blocks(); pp <- preview_parsed()
    endo_set <- if (!is.null(pp)) pp$endo_lat else character()
    if (nrow(lb) == 0 && nrow(sb) == 0 && nrow(cb) == 0) return(NULL)
    shiny::div(
      class = "mt-3",
      if (nrow(lb) > 0) shiny::tagList(shiny::tags$h6("Measurement Blocks (Auto-Tagged EXOG. vs ENDOG.)", class = "fw-bold text-muted small mb-1"),
                                       lapply(seq_len(nrow(lb)), function(i) render_latent_card_ui(lb$latent[i], unlist(strsplit(lb$indicators[i], ",")), lb$latent[i] %in% endo_set))),
      if (nrow(sb) > 0) shiny::tagList(shiny::tags$h6("Structural Arrows (X → Y)", class = "fw-bold text-muted small mt-2 mb-1"),
                                       lapply(seq_len(nrow(sb)), function(i) render_struct_card_ui(sb$predictors[i], sb$outcome[i]))),
      if (nrow(cb) > 0) shiny::tagList(shiny::tags$h6("Covariances (A ↔ B)", class = "fw-bold text-muted small mt-2 mb-1"),
                                       lapply(seq_len(nrow(cb)), function(i) render_cov_card_ui(cb$var_a[i], cb$var_b[i])))
    )
  })
  output$ui_compiled_syntax <- shiny::renderUI({ syn <- compiled_syntax(); shiny::div(class = "syntax-box", if (nzchar(syn)) syn else "# Add blocks to compile syntax...") })

  # --- TAB 3: GATES A & B ---
  shiny::observeEvent(input$btn_run_gate_a, {
    tryCatch({
      if (!isTRUE(gates$data) || is.null(df_proc())) stop("Upload data first.")
      inds <- extract_all_model_obs_vars(compiled_syntax(), latent_blocks())
      if (length(inds) == 0) stop("Add at least one latent oval or observed path.")
      d <- df_raw(); missing_cols <- setdiff(inds, names(d))
      if (length(missing_cols) > 0) { invalidate_from("A"); stop(sprintf("Missing columns: %s", paste(missing_cols, collapse = ", "))) }
      audit_tbl <- tibble::tibble(
        Indicator = inds, Exists = TRUE,
        Class = vapply(inds, function(v) paste(class(d[[v]]), collapse = "/"), character(1)),
        Is_Numeric_Or_Ord = vapply(inds, function(v) is.numeric(d[[v]]) || is.integer(d[[v]]) || is.ordered(d[[v]]) || (v %in% input$in_ordinal_vars), logical(1)),
        Is_Ordinal = vapply(inds, function(v) is.ordered(d[[v]]) || (v %in% input$in_ordinal_vars), logical(1)),
        N_Missing = vapply(inds, function(v) sum(is.na(d[[v]])), integer(1)),
        Missing_Pct = round(vapply(inds, function(v) mean(is.na(d[[v]])) * 100, numeric(1)), 2),
        Status = ifelse(vapply(inds, function(v) is.numeric(d[[v]]) || is.integer(d[[v]]) || is.ordered(d[[v]]) || (v %in% input$in_ordinal_vars), logical(1)) &
                          vapply(inds, function(v) mean(is.na(d[[v]])) * 100, numeric(1)) <= input$in_miss_thresh, "PASS", "FAIL")
      )
      passed <- all(audit_tbl$Status == "PASS")
      res_gate_a(list(tbl = audit_tbl, passed = passed, inds = inds, thresh = input$in_miss_thresh))
      invalidate_from("B"); gates$A <- passed
      log_audit("GATE_A", ifelse(passed, "PASS", "FAIL"), sprintf("%d indicators checked", length(inds)))
      shiny::showNotification(ifelse(passed, "Gate A passed — Gate B unlocked.", "Gate A failed."), type = ifelse(passed, "message", "error"))
    }, error = function(e) shiny::showNotification(paste("Gate A error:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$gate_a_status_banner <- shiny::renderUI({ ga <- res_gate_a(); if (is.null(ga)) return(shiny::div(class = "alert alert-secondary py-2 mb-0 small", "Pending")); shiny::div(class = if (isTRUE(ga$passed)) "alert alert-success py-2 mb-0 small fw-bold" else "alert alert-danger py-2 mb-0 small fw-bold", if (isTRUE(ga$passed)) "PASS — Gate B unlocked" else "FAIL — Check types / missingness") })
  output$dt_gate_a <- DT::renderDT({ ga <- res_gate_a(); if (is.null(ga)) return(DT::datatable(data.frame(Message = "Run Gate A."))); DT::datatable(ga$tbl, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$plt_gate_a_miss <- plotly::renderPlotly({
    ga <- res_gate_a(); if (is.null(ga)) return(plotly::plotly_empty())
    p <- ggplot2::ggplot(ga$tbl, ggplot2::aes(x = stats::reorder(.data$Indicator, .data$Missing_Pct), y = .data$Missing_Pct, fill = .data$Status)) +
      ggplot2::geom_col() + ggplot2::geom_hline(yintercept = ga$thresh, linetype = "dashed", color = "#B91C1C") +
      ggplot2::coord_flip() + ggplot2::scale_fill_manual(values = c("PASS" = "#047857", "FAIL" = "#B91C1C")) +
      ggplot2::labs(title = "Missingness (%) vs. Threshold", x = NULL, y = "Missing %") + ggplot2::theme_minimal()
    plotly::ggplotly(p)
  })

  shiny::observeEvent(input$btn_run_gate_b, {
    tryCatch({
      if (!isTRUE(gates$A) || is.null(res_gate_a())) stop("Gate A must pass first.")
      inds <- res_gate_a()$inds
      df_num <- as.data.frame(lapply(model_data()[, inds, drop = FALSE], as_num))
      n_total_b <- nrow(df_num)
      univ_tbl <- tibble::tibble(
        Indicator = inds,
        Mean = round(vapply(inds, function(v) mean(df_num[[v]], na.rm = TRUE), numeric(1)), 3),
        SD = round(vapply(inds, function(v) stats::sd(df_num[[v]], na.rm = TRUE), numeric(1)), 3),
        Skewness = round(vapply(inds, function(v) calc_skew(df_num[[v]]), numeric(1)), 3),
        Excess_Kurtosis = round(vapply(inds, function(v) calc_excess_kurt(df_num[[v]]), numeric(1)), 3),
        Flag = ifelse(abs(vapply(inds, function(v) calc_skew(df_num[[v]]), numeric(1))) > 2 | abs(vapply(inds, function(v) calc_excess_kurt(df_num[[v]]), numeric(1))) > 7, "NON-NORMAL (Prefer MLR)", "OK")
      )
      univ_tbl$Flag[is.na(univ_tbl$Flag)] <- "CHECK (constant or too few values)"
      mardia_tbl <- compute_mardia_guarded(df_num)
      maha_res <- compute_mahalanobis_audit(df_num, alpha = input$in_maha_alpha)
      if (length(intersect(input$in_ordinal_vars, inds)) > 0L) mardia_tbl$Note <- paste(mardia_tbl$Note, "(Ordinal items included: descriptive only; WLSMV does not assume this.)")
      if (identical(input$in_missing, "mice_hitl") && isTRUE(is_imputed())) maha_res$note <- paste(maha_res$note, "| Diagnostics use imputed dataset 1.")
      min_ev_pair <- min_cor_eig(df_num)
      cc_df_b <- df_num[stats::complete.cases(df_num), , drop = FALSE]
      has_cc_pd <- nrow(cc_df_b) >= ncol(df_num) + 1L
      min_ev_cc <- if (has_cc_pd) min_cor_eig(cc_df_b) else NA_real_
      pair_pd <- is.finite(min_ev_pair) && min_ev_pair > 1e-8
      cc_pd <- is.finite(min_ev_cc) && min_ev_cc > 1e-8
      if (!pair_pd && cc_pd && any(is.na(df_num))) {
        is_pd <- TRUE
        min_ev <- min_ev_cc
        maha_res$note <- paste(maha_res$note, "| Note: Pairwise cov non-PD due to missingness pattern; complete-case S is PD (use FIML/MICE).")
      } else {
        is_pd <- if (any(is.na(df_num)) && has_cc_pd) cc_pd else pair_pd
        min_ev <- if (any(is.na(df_num)) && has_cc_pd) min_ev_cc else min_ev_pair
      }
      mardia_nonnormal <- any(mardia_tbl$Status == "NON-NORMAL", na.rm = TRUE)
      est_robust <- input$in_estimator %in% c("MLR", "MLM", "WLSMV", "DWLS", "ULS")
      any_maha_flag <- (maha_res$n_bonf > 0L || maha_res$n_fdr > 0L)
      gb_status <- if (!is_pd) {
        "FAIL"
      } else if (mardia_nonnormal && est_robust) {
        sprintf("WARN (non-normal, %s active)", input$in_estimator)
      } else if (mardia_nonnormal && !est_robust) {
        "WARN (non-normal, consider MLR)"
      } else if (any_maha_flag) {
        "WARN (outliers flagged)"
      } else {
        "PASS"
      }
      p_skew_b <- mardia_tbl$p_value[1L]; p_kurt_b <- mardia_tbl$p_value[2L]
      res_gate_b(list(univ = univ_tbl, mardia = mardia_tbl, maha = maha_res, min_ev = min_ev, is_pd = is_pd,
                      mardia_nonnormal = mardia_nonnormal, gb_status = gb_status,
                      n_total = n_total_b, n_dropped = n_total_b - maha_res$n_complete))
      invalidate_from("C"); gates$B <- is_pd
      log_audit("GATE_B", gb_status, sprintf("min_eig=%.5g | Mardia_p=(skew=%.4g, kurt=%.4g) | Maha(at_cutoff=%d, p<.05=%d, Bonf=%d, FDR=%d) | est=%s",
                                             min_ev, p_skew_b, p_kurt_b, maha_res$n_flagged, maha_res$n_p05, maha_res$n_bonf, maha_res$n_fdr, input$in_estimator))
      shiny::showNotification(sprintf("Gate B: %s — %s", gb_status, ifelse(is_pd, "Gate C unlocked.", "S not PD.")),
                              type = if (!is_pd) "error" else if (startsWith(gb_status, "WARN")) "warning" else "message")
    }, error = function(e) shiny::showNotification(paste("Gate B error:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$gate_b_status_banner <- shiny::renderUI({
    gb <- res_gate_b(); if (is.null(gb)) return(shiny::div(class = "alert alert-secondary py-2 mb-0 small", "Locked / Pending"))
    cls <- if (!isTRUE(gb$is_pd)) "alert alert-danger py-2 mb-0 small fw-bold" else if (startsWith(gb$gb_status, "WARN")) "alert alert-warning py-2 mb-0 small fw-bold" else "alert alert-success py-2 mb-0 small fw-bold"
    shiny::div(class = cls, sprintf("%s — min cor-matrix eig = %.4g | Maha p<.05: %d (Bonf: %d, FDR: %d)", gb$gb_status, gb$min_ev, gb$maha$n_p05, gb$maha$n_bonf, gb$maha$n_fdr))
  })
  output$gate_b_pd_summary    <- shiny::renderUI({ gb <- res_gate_b(); if (is.null(gb)) return(NULL); shiny::div(class = if (isTRUE(gb$n_dropped > 0L)) "alert alert-warning py-2 small mt-2" else "alert alert-info py-2 small mt-2", sprintf("Complete cases: %d / %d (dropped %d rows for Mardia/Mahalanobis) | Outliers: %d | %s", gb$maha$n_complete, gb$n_total, gb$n_dropped, gb$maha$n_flagged, gb$maha$note)) })
  output$dt_mardia      <- DT::renderDT({ gb <- res_gate_b(); if (is.null(gb)) return(DT::datatable(data.frame(Message = "Run Gate B."))); DT::datatable(gb$mardia, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })
  output$dt_univariate  <- DT::renderDT({ gb <- res_gate_b(); if (is.null(gb)) return(DT::datatable(data.frame(Message = "Run Gate B."))); DT::datatable(gb$univ, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$dt_mahalanobis <- DT::renderDT({ gb <- res_gate_b(); if (is.null(gb)) return(DT::datatable(data.frame(Message = "Run Gate B."))); DT::datatable(utils::head(gb$maha$tbl, 150), options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE) })

  # --- TAB 4: GATE C ---
  shiny::observeEvent(input$btn_run_gate_c, {
    tryCatch({
      if (!isTRUE(gates$B)) stop("Gate B must pass first.")
      id_info <- compute_identification_info(compiled_syntax(), model_data(), input$in_estimator, input$in_missing, ordinal_vars = input$in_ordinal_vars)
      res_gate_c(id_info); invalidate_from("fit"); gates$C <- isTRUE(id_info$is_identified)
      gc_st <- if (!isTRUE(id_info$is_identified)) "FAIL" else if ((is.finite(id_info$n_per_param) && id_info$n_per_param < 5) || (is.finite(id_info$power_close_fit) && id_info$power_close_fit < 0.80)) "WARN (low power or N/t)" else "PASS"
      log_audit("GATE_C", gc_st, sprintf("s=%d, knowns=%d, t=%d, df=%d, rank check %s, N=%d, N/t=%.1f, close-fit power=%.3f", id_info$s, id_info$knowns, id_info$t_free, id_info$df, id_info$rank_check, id_info$n_used, id_info$n_per_param, id_info$power_close_fit))
      shiny::showNotification(sprintf("Gate C %s (df = %d).", ifelse(id_info$is_identified, "passed", "failed"), id_info$df), type = ifelse(id_info$is_identified, "message", "error"))
    }, error = function(e) shiny::showNotification(paste("Gate C error:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$gate_c_status_banner <- shiny::renderUI({ gc <- res_gate_c(); if (is.null(gc)) return(shiny::div(class = "alert alert-secondary py-2 mb-0 small", "Locked / Pending")); shiny::div(class = if (isTRUE(gc$is_identified)) "alert alert-success py-2 mb-0 small fw-bold" else "alert alert-danger py-2 mb-0 small fw-bold", gc$status, shiny::tags$div(class = "fw-normal", sprintf("Local rank check: %s | N = %d | N per free parameter = %.1f | Power of close-fit test (RMSEA .05 vs .08) = %s", gc$rank_check, gc$n_used, gc$n_per_param, if (is.na(gc$power_close_fit)) "N/A" else sprintf("%.2f", gc$power_close_fit)))) })
  output$vb_id_s      <- shiny::renderText({ gc <- res_gate_c(); if (is.null(gc)) "—" else as.character(gc$s) })
  output$vb_id_knowns <- shiny::renderText({ gc <- res_gate_c(); if (is.null(gc)) "—" else as.character(gc$knowns) })
  output$vb_id_t      <- shiny::renderText({ gc <- res_gate_c(); if (is.null(gc)) "—" else as.character(gc$t_free) })
  output$vb_id_df     <- shiny::renderText({ gc <- res_gate_c(); if (is.null(gc)) "—" else as.character(gc$df) })
  output$vis_prefit   <- visNetwork::renderVisNetwork({
    gc <- res_gate_c()
    if (is.null(gc)) return(build_sem_visnetwork(NULL, character(), character(), character(), character(), character(), character(), mode = "prefit", height_px = "520px"))
    build_sem_visnetwork(gc$par_table, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat, gc$exo_obs, gc$endo_obs, saved_positions = saved_positions(), mode = "prefit", height_px = "520px")
  })

  # Construct definitions exactly as fitted
  fitted_blocks <- function(std_load_raw) {
    if (is.null(std_load_raw) || nrow(std_load_raw) == 0L) return(latent_blocks())
    sp <- split(std_load_raw$rhs, factor(std_load_raw$lhs, levels = unique(std_load_raw$lhs)))
    tibble::tibble(latent = names(sp), indicators = vapply(sp, paste, character(1), collapse = ", "))
  }

  # --- Helper to run SEM fit cleanly (single lavaan OR pooled lavaan.mi) ---
  run_sem_fit_core <- function(syntax_str, est_use, miss_use) {
    inds <- extract_selected_indicators(latent_blocks())
    pt_tmp <- lavaan::lavaanify(syntax_str, auto = TRUE, model.type = "sem")
    lat_tmp <- unique(pt_tmp$lhs[pt_tmp$op == "=~"])
    obs_all <- unique(c(inds, lavaan::lavNames(pt_tmp, "ov")))   # includes covariance-only variables
    obs_all <- intersect(setdiff(obs_all, lat_tmp), names(df_proc()))
    ord_use <- intersect(input$in_ordinal_vars, obs_all)
    check_ordinal_estimator(est_use, ord_use)

    growth_lvs <- growth_factors(pt_tmp)
    is_lgcm <- length(growth_lvs) > 0L || grepl("\\bgrowth\\s*\\(", syntax_str)
    model_fit <- if (is_lgcm) prepare_growth_syntax(syntax_str) else syntax_str
    fit_mi_fn <- if (is_lgcm) lavaan.mi::growth.mi else lavaan.mi::sem.mi
    exo_obs_vars <- intersect(lavaan::lavNames(pt_tmp, "ov.x"), obs_all)
    if (length(exo_obs_vars) > 0L) {
      ex_pre <- audit_exogenous_moments(df_raw(), model_data(), exo_obs_vars)
      ex_pre_bad <- any(grepl("^FAIL", ex_pre$Status), na.rm = TRUE)
      log_audit("EXO_MOMENTS_PRE", ifelse(ex_pre_bad, "FAIL", "PASS"),
                paste(sprintf("%s: mean=%.3f->%.3f sd=%.3f->%.3f", ex_pre$Variable_Pair, ex_pre$Raw_Mean, ex_pre$Fit_Mean, ex_pre$Raw_SD, ex_pre$Fit_SD), collapse = " | "))
    }

    fit_recipe <- NULL
    rm_obj <- res_mice()
    use_mi <- identical(input$in_missing, "mice_hitl") && !is.null(rm_obj) && isTRUE(rm_obj$used_mice) && length(rm_obj$imp_list) >= 2L
    want_fm <- c("chisq", "df", "pvalue", "cfi", "tli", "gfi", "agfi", "nfi", "ifi", "rni", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "rmsea.pvalue", "srmr", "aic", "bic", "bic2")

    if (use_mi) {
      imp_fit_list <- lapply(rm_obj$imp_list, function(dk) {
        dk <- restore_numeric_cols(dk, df_raw(), ord_use)
        if (length(ord_use) > 0L) as.data.frame(coerce_ordinal_cols(dk, ord_use)) else as.data.frame(dk)
      })
      if (any(is.na(imp_fit_list[[1L]][, obs_all, drop = FALSE]))) {
        stop("Some model variables are still missing after MICE (constant or collinear columns are skipped). Re-run MICE after removing them.")
      }
      fit_args <- list(model = model_fit, data = imp_fit_list, estimator = est_use)
      if (length(ord_use) > 0L) fit_args$ordered <- ord_use
      fit <- do.call(fit_mi_fn, fit_args)
      conv_vec <- tryCatch(fit@convergence, error = function(e) logical())
      conv_vec <- vapply(conv_vec, function(z) isTRUE(z[["converged"]]), logical(1)); n_conv <- sum(conv_vec)
      converged <- length(conv_vec) > 0L && n_conv == length(conv_vec)
      if (n_conv == 0L) {
        stop(sprintf("0 of %d imputed datasets converged (cannot pool with lavaan.mi). Common causes: (1) a latent variable with only 1 indicator, (2) a variable used as both an observed column and a latent oval, or (3) collinear/unidentified paths.", length(imp_fit_list)))
      }
      pool_note <- sprintf("lavaan.mi pooled (%d/%d converged)", n_conv, length(imp_fit_list))

      avail_fm <- tryCatch(
        pick_fit(mi_fit_measures(fit), want_fm),
        error = function(e) stop("No imputed datasets converged with valid standard errors (omit.imps). Check model identification: avoid 1-indicator latents or variables serving as both latent and observed.")
      )
      fm_df <- tibble::tibble(Metric = toupper(names(avail_fm)), Value = round(as.numeric(avail_fm), 4), Version = attr(avail_fm, "version"))
      n_used <- nrow(imp_fit_list[[1L]])

      pe_df <- plain_df(lavaan.mi::parameterEstimates.mi(fit, standardized = TRUE))
      std_sol_raw <- plain_df(lavaan.mi::standardizedSolution.mi(fit))
      std_load_raw <- std_sol_raw %>% dplyr::filter(.data$op == "=~")
      std_sol <- std_sol_raw %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4)))
      std_load <- std_sol %>% dplyr::filter(.data$op == "=~")

      # Complete Heywood check on FULL-PRECISION pooled estimates (no pre-rounding boundary drift)
      hw_vars_mi <- pe_df %>% dplyr::filter(.data$op == "~~", .data$lhs == .data$rhs) %>%
        dplyr::mutate(Flag = dplyr::case_when(!is.finite(.data$est) ~ "NON-FINITE VARIANCE", .data$est < 0 ~ "HEYWOOD (Negative Variance)", TRUE ~ "OK")) %>%
        dplyr::filter(.data$Flag != "OK")
      hw_load_mi <- std_load_raw %>%
        dplyr::mutate(Flag = dplyr::case_when(
          !is.finite(.data$est.std) ~ "NON-FINITE LOADING",
          abs(.data$est.std) > 1.05 ~ "HEYWOOD (|std.loading| > 1.05)",
          abs(.data$est.std) > 1.00 ~ "REVIEW (1.00 < |std.loading| <= 1.05)",
          TRUE ~ "OK"
        )) %>%
        dplyr::filter(.data$Flag != "OK")
      hw_all_mi <- dplyr::bind_rows(hw_vars_mi, hw_load_mi, flag_improper_solution(std_sol_raw))
      heywood <- list(has_heywood = nrow(hw_all_mi) > 0L, flagged_tbl = hw_all_mi)

      # Pooled R-squared from FULL-PRECISION standardized residual variances
      endo <- unique(c(pt_tmp$rhs[pt_tmp$op == "=~"], pt_tmp$lhs[pt_tmp$op == "~"]))
      rv <- std_sol_raw[std_sol_raw$op == "~~" & std_sol_raw$lhs == std_sol_raw$rhs & std_sol_raw$lhs %in% endo, ]
      r2_vec <- stats::setNames(1 - rv$est.std, rv$lhs)
      r2_df <- tibble::tibble(Variable = names(r2_vec), R_Squared = round(as.numeric(r2_vec), 4))

      mi_df <- tryCatch({
        plain_df(lavaan.mi::modindices.mi(fit, sort. = TRUE)) %>%
          dplyr::filter(.data$mi >= input$in_mi_cutoff) %>%
          dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
      }, error = function(e) tibble::tibble())

      mr <- tryCatch(extract_aligned_residuals(fit, is_mi_fit = TRUE), error = function(e) { log_audit("RESIDUALS", "Pooled residuals unavailable", conditionMessage(e)); NULL })
      empty_m <- matrix(numeric(), 0, 0)
      Sigma_hat <- if (is.null(mr)) empty_m else mr$Sigma; S_obs <- if (is.null(mr)) empty_m else mr$S
      Res_mat <- if (is.null(mr)) empty_m else mr$raw;     Res_cor <- if (is.null(mr)) empty_m else mr$cor

      # LGCM-gated HTMT across imputed datasets
      if (is_lgcm) {
        htmt_df <- status_sheet_df("N/A (LGCM fixed-time-weight model)",
                                   "HTMT discriminant validity does not apply to fixed-time-weight growth factors sharing repeated measures.")
      } else {
        htmt_list <- lapply(imp_fit_list, function(dk) compute_htmt_matrix(fitted_blocks(std_load_raw), tibble::as_tibble(dk), ordinal_vars = ord_use, round_digits = NULL))
        htmt_list <- Filter(Negate(is.null), htmt_list)
        htmt_df <- if (length(htmt_list) > 0L) {
          cnames <- htmt_list[[1L]]$Construct
          num_mats <- lapply(htmt_list, function(h) as.matrix(h[, -1, drop = FALSE]))
          avg_m <- round(Reduce("+", num_mats) / length(num_mats), 3)
          dplyr::bind_cols(tibble::tibble(Construct = cnames), as.data.frame(avg_m))
        } else NULL
      }

      lrt_df <- NULL
      if (nzchar(trimws(input$in_nested_syntax))) {
        lrt_df <- tryCatch({
          n_args <- list(model = if (is_lgcm) prepare_growth_syntax(input$in_nested_syntax) else input$in_nested_syntax, data = imp_fit_list, estimator = est_use)
          if (length(ord_use) > 0L) n_args$ordered <- ord_use
          fit_n <- do.call(fit_mi_fn, n_args)
          plain_df(lavaan.mi::lavTestLRT.mi(fit, h1 = fit_n)) %>% tibble::rownames_to_column("Model") %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4)))
        }, error = function(e) tibble::tibble(Note = paste("Pooled nested LRT failed:", conditionMessage(e))))
      }
      is_mi_fit <- TRUE
    } else {
      data_fit <- if (length(ord_use) > 0L) coerce_ordinal_cols(model_data(), ord_use) else model_data()
      has_na <- any(is.na(data_fit[, obs_all, drop = FALSE]))
      if (identical(miss_use, "listwise") && has_na) {
        n_drop <- sum(!stats::complete.cases(data_fit[, obs_all, drop = FALSE]))
        if (!isTRUE(input$chk_allow_listwise_drop)) {
          stop(sprintf("BLOCKED: listwise deletion would drop %d of %d rows. Check 'Confirm listwise row deletion' in Tab 2 or run MICE (Tab 1).", n_drop, nrow(data_fit)))
        }
        log_audit("LISTWISE_DROP", "User confirmed row drop", sprintf("Dropped %d of %d rows (%.1f%%)", n_drop, nrow(data_fit), 100 * n_drop / nrow(data_fit)))
        shiny::showNotification(sprintf("Warning: listwise deletion dropped %d of %d rows.", n_drop, nrow(data_fit)), type = "warning", duration = 7)
      }
      # Latent growth models (detected above) use lavaan::growth()
      fit_fn <- if (is_lgcm) lavaan::growth else lavaan::sem
      fit_label <- if (is_lgcm) "growth" else "sem"
      miss_fit <- if (!has_na && identical(miss_use, "fiml")) "listwise" else miss_use

      cat("\n--- SEM Fit Syntax ---\n", model_fit, "\n----------------------\n")
      run_capture <- function(args_list) {
        warns <- character()
        res <- withCallingHandlers(
          tryCatch(do.call(fit_fn, args_list), error = function(e) structure(list(err = conditionMessage(e)), class = "sem_fit_err")),
          warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }
        )
        list(fit = res, warns = unique(warns))
      }

      # For LGCM with fixed.x=FALSE, add free intercepts for observed exogenous covariates
      # so lavaan::growth() doesn't force highgpa/sex means to zero.
      syn_with_cov_int <- model_fit
      if (is_lgcm) {
        pt_fit <- lavaan::lavaanify(model_fit, auto = TRUE, model.type = "sem")
        ov_x_names <- setdiff(unique(pt_tmp$rhs[pt_tmp$op == "~"]), c(lat_tmp, pt_fit$lhs[pt_fit$op == "~1" & pt_fit$user == 1L]))
        ov_x_names <- ov_x_names[nzchar(ov_x_names)]
        if (length(ov_x_names) > 0L) {
          add_ints <- paste0(ov_x_names, " ~ 1")
          syn_with_cov_int <- paste(c(model_fit, add_ints), collapse = "\n")
        }
      }

      base_args <- list(model = model_fit, data = data_fit, estimator = est_use, missing = miss_fit)
      if (length(ord_use) > 0L) base_args$ordered <- ord_use
      if (is_lgcm) base_args$control <- list(iter.max = 20000L)

      # Build strictly positive-definite starting values for LGCM (Psi diag > 0, Theta diag > 0, covs = 0)
      make_pd_start_pt <- function(syn_use, fx_flag) {
        tryCatch({
          sk <- suppressWarnings(do.call(fit_fn, list(model = syn_use, data = data_fit, estimator = est_use,
                                                      missing = miss_fit, fixed.x = fx_flag, do.fit = FALSE)))
          p0 <- lavaan::parTable(sk)
          for (ri in seq_len(nrow(p0))) {
            if (p0$free[ri] > 0L) {
              if (p0$op[ri] == "~~" && p0$lhs[ri] == p0$rhs[ri]) {
                v_nm <- p0$lhs[ri]
                if (v_nm %in% names(data_fit) && is.numeric(data_fit[[v_nm]])) {
                  p0$ustart[ri] <- max(stats::var(data_fit[[v_nm]], na.rm = TRUE) * 0.5, 0.01)
                } else {
                  p0$ustart[ri] <- if (grepl("^L$|slope", v_nm, ignore.case = TRUE)) 0.005 else 0.05
                }
              } else if (p0$op[ri] == "~~" && p0$lhs[ri] != p0$rhs[ri]) {
                p0$ustart[ri] <- 0.0
              } else if (p0$op[ri] == "~") {
                p0$ustart[ri] <- 0.0
              } else if (p0$op[ri] == "~1") {
                v_nm <- p0$lhs[ri]
                p0$ustart[ri] <- if (v_nm %in% names(data_fit) && is.numeric(data_fit[[v_nm]])) mean(data_fit[[v_nm]], na.rm = TRUE) else 0.0
              }
            }
          }
          p0$start <- NULL; p0$est <- NULL; p0$se <- NULL
          p0
        }, error = function(e) syn_use)
      }

      pd_mod_fx_t <- if (is_lgcm) make_pd_start_pt(model_fit, TRUE) else model_fit
      pd_mod_fx_f <- if (is_lgcm) make_pd_start_pt(syn_with_cov_int, FALSE) else model_fit

      # Standard JASP-aligned default attempt FIRST, followed by PD-init/Mplus/pos.var fallbacks.
      # Sanity-gate converged candidates so local optima with |SRMR| > 0.25 don't pass silently.
      mplus_ok <- tryCatch(utils::packageVersion("lavaan") < "0.7-0", error = function(e) FALSE)
      attempts <- list(
        list(label = paste0(fit_label, ", standard"),
             args = modifyList(base_args, list(model = model_fit, fixed.x = TRUE))),
        list(label = paste0(fit_label, ", PD-init"),
             args = modifyList(base_args, list(model = pd_mod_fx_t, fixed.x = TRUE))),
        list(label = paste0(fit_label, ", PD-init+cov_int"),
             args = modifyList(base_args, list(model = pd_mod_fx_f, fixed.x = FALSE)))
      )
      if (isTRUE(mplus_ok)) {
        attempts[[length(attempts) + 1L]] <- list(
          label = paste0(fit_label, ", Mplus-init"),
          args = modifyList(base_args, list(model = syn_with_cov_int, fixed.x = FALSE, start = "Mplus"))
        )
      } else {
        log_audit("FIT_NOTE", "Skipped Mplus-init fallback", sprintf("lavaan %s rejects start='Mplus'", as.character(utils::packageVersion("lavaan"))))
      }
      attempts[[length(attempts) + 1L]] <- list(
        label = paste0(fit_label, ", pos.var"),
        args = modifyList(base_args, list(model = pd_mod_fx_f, fixed.x = FALSE, bounds = "pos.var"))
      )

      fit <- NULL; converged <- FALSE; last_warns <- character(); last_err <- ""
      fallback_fit <- NULL; fallback_label <- ""; fallback_warns <- character()
      for (at in attempts) {
        out_at <- run_capture(at$args)
        if (inherits(out_at$fit, "sem_fit_err")) {
          last_err <- out_at$fit$err
          next
        }
        if (isTRUE(lavaan::lavInspect(out_at$fit, "converged"))) {
          srmr_chk <- tryCatch(as.numeric(lavaan::fitMeasures(out_at$fit, "srmr")), error = function(e) NA_real_)
          srmr_bad <- is.finite(srmr_chk) && abs(srmr_chk) > 0.25
          if (!srmr_bad) {
            fit <- out_at$fit; converged <- TRUE; fit_label <- at$label; last_warns <- out_at$warns
            break
          } else {
            if (is.null(fallback_fit)) { fallback_fit <- out_at$fit; fallback_label <- paste0(at$label, " [SRMR>0.25]"); fallback_warns <- out_at$warns }
            log_audit("FIT_ATTEMPT_SKIP", "WARN (high SRMR)", sprintf("%s converged with SRMR=%.4f; trying next initializer.", at$label, srmr_chk))
          }
        }
        last_warns <- out_at$warns
      }
      if (!converged && !is.null(fallback_fit)) {
        fit <- fallback_fit; converged <- TRUE; fit_label <- fallback_label; last_warns <- fallback_warns
      }
      if (length(last_warns) > 0L) {
        shiny::showNotification(paste("Fit warning:", paste(last_warns, collapse = " | ")), type = "warning", duration = 8)
      }

      if (!converged) {
        detail <- if (length(last_warns) > 0L) paste(last_warns, collapse = " | ") else if (nzchar(last_err)) last_err else "Optimizer failed to reach tolerance."
        stop(sprintf("Model did not converge after %d attempts (%s). lavaan detail: %s", length(attempts),
                     paste(vapply(attempts, function(a) a$label, character(1)), collapse = "; "), detail))
      }
      fit_recipe <- Find(function(a) identical(a$label, sub(" [SRMR>0.25]", "", fit_label, fixed = TRUE)), attempts)$args
      fit_recipe$data <- NULL
      pool_note <- sprintf("Single dataset (%s / %s / %s)", fit_label, est_use, miss_fit)
      heywood <- check_heywood_cases(fit)
      avail_fm <- pick_fit(lavaan::fitMeasures(fit), want_fm)
      fm_df <- tibble::tibble(Metric = toupper(names(avail_fm)), Value = round(as.numeric(avail_fm), 4), Version = attr(avail_fm, "version"))
      n_used <- sum(lavaan::lavInspect(fit, "nobs"))
      pe_df <- plain_df(lavaan::parameterEstimates(fit, standardized = TRUE))
      std_sol_raw <- plain_df(lavaan::standardizedSolution(fit))
      std_load_raw <- std_sol_raw %>% dplyr::filter(.data$op == "=~")
      std_sol <- std_sol_raw %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4)))
      std_load <- std_sol %>% dplyr::filter(.data$op == "=~")
      r2_vec <- tryCatch(lavaan::lavInspect(fit, "rsquare"), error = function(e) numeric())
      r2_df <- tibble::tibble(Variable = names(r2_vec), R_Squared = round(as.numeric(r2_vec), 4))
      mi_df <- tryCatch(plain_df(lavaan::modindices(fit, sort. = TRUE)) %>% dplyr::filter(.data$mi >= input$in_mi_cutoff) %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3))),
                        error = function(e) tibble::tibble())
      mr_s <- extract_aligned_residuals(fit, is_mi_fit = FALSE)
      S_obs <- mr_s$S; Sigma_hat <- mr_s$Sigma; Res_mat <- mr_s$raw; Res_cor <- mr_s$cor
      htmt_df <- if (is_lgcm) {
        status_sheet_df("N/A (LGCM fixed-time-weight model)",
                        "HTMT discriminant validity does not apply to fixed-time-weight growth factors sharing repeated measures.")
      } else {
        compute_htmt_matrix(fitted_blocks(std_load_raw), data_fit, ordinal_vars = ord_use)
      }
      lrt_df <- NULL
      if (nzchar(trimws(input$in_nested_syntax))) {
        lrt_df <- tryCatch({
          n_args <- list(model = if (is_lgcm) prepare_growth_syntax(input$in_nested_syntax) else input$in_nested_syntax, data = data_fit, estimator = est_use, missing = miss_fit)
          if (length(ord_use) > 0L) n_args$ordered <- ord_use
          fit_n <- do.call(if (is_lgcm) lavaan::growth else lavaan::sem, n_args)
          plain_df(lavaan::lavTestLRT(fit, fit_n)) %>% tibble::rownames_to_column("Model") %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4)))
        }, error = function(e) tibble::tibble(Note = paste("Nested LRT failed:", conditionMessage(e))))
      }
      is_mi_fit <- FALSE
    }

    fm_df <- dplyr::bind_rows(fm_df, tibble::tibble(Metric = c("N_USED", "N_TOTAL"), Value = c(n_used, nrow(df_raw())), Version = "count"))
    fm_df <- interpret_fit_measures(fm_df)
    vcov_mat <- get_vcov_plain(fit)
    if (is_lgcm) {
      non_g_load <- std_load_raw[!(std_load_raw$lhs %in% growth_lvs), , drop = FALSE]
      cr_g <- tibble::tibble(
        Latent_Construct = growth_lvs, N_Items = vapply(growth_lvs, function(g) sum(std_load_raw$lhs == g), integer(1)),
        Correlated_Errors_N = 0L, CR = NA_real_, AVE = NA_real_, Sqrt_AVE = NA_real_,
        Reliability = "N/A (LGCM fixed-time-weight model)",
        Convergent_Validity = "N/A (LGCM fixed-time-weight model)",
        Metric_Basis = "Growth curve factor (fixed time weights)"
      )
      cr_ave_df <- if (nrow(non_g_load) > 0L) dplyr::bind_rows(cr_g, compute_cr_ave(non_g_load, std_sol = std_sol_raw, ordinal_vars = ord_use)) else cr_g
    } else {
      cr_ave_df <- compute_cr_ave(std_load_raw, std_sol = std_sol_raw, ordinal_vars = ord_use, data_df = model_data())
    }
    fornell_larcker_df <- if (is_lgcm) NULL else compute_fornell_larcker_matrix(cr_ave_df, std_sol_raw)
    med_df <- compute_mediation_effects(struct_blocks(), std_sol_raw, pe_df = pe_df, vcov_mat = vcov_mat, is_mi = is_mi_fit)
    hyp_df <- compute_hypothesis_table(std_sol_raw, pe_df = pe_df, med_df = med_df)

    exog_audit_df <- audit_exogenous_moments(df_raw(), model_data(), exo_obs_vars, pe_df = pe_df)
    if (any(grepl("^FAIL", exog_audit_df$Status), na.rm = TRUE)) {
      log_audit("EXO_MOMENTS_POST", "FAIL", paste(exog_audit_df$Variable_Pair[grepl("^FAIL", exog_audit_df$Status)], exog_audit_df$Note[grepl("^FAIL", exog_audit_df$Status)], sep = ": ", collapse = " | "))
    } else if (length(exo_obs_vars) > 0L) {
      log_audit("EXO_MOMENTS_POST", "PASS", sprintf("%d exogenous moment(s) verified against raw sample.", nrow(exog_audit_df)))
    }

    sanity_df <- compute_fit_matrix_sanity(fit, fm_df, pe_df, std_sol_raw, S_obs, Sigma_hat, Res_mat, Res_cor,
                                           exo_vars = exo_obs_vars, df_raw_in = df_raw(), is_mi_fit = is_mi_fit)
    sanity_fails <- sanity_df$Check[sanity_df$Status == "FAIL"]
    sanity_ok <- length(sanity_fails) == 0L
    log_audit("FIT_MATRIX_SANITY", ifelse(sanity_ok, ifelse(any(sanity_df$Status == "WARN"), "WARN", "PASS"), "FAIL"),
              ifelse(sanity_ok, "All matrix/fit/sign sanity checks passed (or WARN only).",
                     paste("Failed:", paste(sanity_fails, collapse = ", "))))

    list(fit = fit, is_mi_fit = is_mi_fit, is_lgcm = is_lgcm, growth_lvs = growth_lvs, exo_obs_vars = exo_obs_vars,
         pool_note = pool_note, converged = converged, heywood = heywood,
         fm_df = fm_df, pe_df = pe_df, std_sol = std_sol, std_load = std_load, std_sol_raw = std_sol_raw, std_load_raw = std_load_raw,
         r2_vec = r2_vec, r2_df = r2_df, mi_df = mi_df, S_obs = S_obs, Sigma_hat = Sigma_hat, Res_mat = Res_mat, Res_cor = Res_cor,
         cr_ave_df = cr_ave_df, htmt_df = htmt_df, fornell_larcker_df = fornell_larcker_df, any_missing = isTRUE(use_mi) || anyNA(df_raw()[, intersect(c(std_sol_raw$lhs, std_sol_raw$rhs), names(df_raw())), drop = FALSE]), med_df = med_df, hyp_df = hyp_df, lrt_df = lrt_df,
         exog_audit_df = exog_audit_df, sanity_df = sanity_df, sanity_ok = sanity_ok, fit_recipe = fit_recipe,
         run_id = sprintf("run_%s_%d", format(Sys.time(), "%Y%m%d_%H%M%S"), sample.int(99999L, 1L)),
         timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
         estimator_used = est_use, missing_used = miss_use, ordinal_used = ord_use, syntax_used = syntax_str)
  }

  # --- TAB 5: FIT DIAGRAM ---
  shiny::observeEvent(input$btn_run_fit, {
    tryCatch({
      if (!isTRUE(gates$C) || is.null(res_gate_c())) stop("Gate C must pass first.")
      res_fit(NULL); gates$fit <- FALSE; mi_trial(NULL)
      shiny::withProgress(message = "Fitting SEM...", value = 0.35, {
        est_use <- input$in_estimator
        md <- model_data()
        has_na_m <- any(is.na(md[, extract_all_model_obs_vars(compiled_syntax(), latent_blocks(), names(md)), drop = FALSE]))
        x_vars <- lavaan::lavNames(lavaan::lavaanify(compiled_syntax(), auto = TRUE, model.type = "sem"), "ov.x")
        x_na <- length(x_vars) > 0L && any(is.na(md[, intersect(x_vars, names(md)), drop = FALSE]))
        miss_use <- resolve_missing_for_lavaan(est_use, input$in_missing, has_missing = has_na_m, x_missing = x_na)
        rf <- run_sem_fit_core(compiled_syntax(), est_use, miss_use)
        res_fit(rf); mi_trial(NULL); gates$fit <- rf$converged
        trunc_depth <- attr(rf$med_df, "n_truncated_depth")
        capped_ch <- isTRUE(attr(rf$med_df, "capped_chains"))
        med_trunc_note <- ""
        if ((!is.null(trunc_depth) && trunc_depth > 0L) || capped_ch) {
          med_trunc_note <- sprintf(" | Mediation note: %s", paste(c(
            if (!is.null(trunc_depth) && trunc_depth > 0L) sprintf("%d deeper branch(es) beyond max_edges=%d", trunc_depth, attr(rf$med_df, "max_edges")) else NULL,
            if (capped_ch) sprintf("chain cap (%d) reached", attr(rf$med_df, "max_chains")) else NULL
          ), collapse = "; "))
          log_audit("MEDIATION_TRUNC", "Partial mediation graph", trimws(sub("^ \\| ", "", med_trunc_note)))
          shiny::showNotification(paste0("Mediation DFS truncated", sub(" \\| Mediation note:", ":", med_trunc_note), "."), type = "warning", duration = 9)
        }
        log_audit("FIT", ifelse(rf$converged, "CONVERGED", "NOT_CONVERGED"), sprintf("est=%s | miss=%s | Heywood=%s%s", est_use, miss_use, rf$heywood$has_heywood, med_trunc_note))
        shiny::showNotification(sprintf("Fit complete (Converged: %s | Heywood: %s).", rf$converged, rf$heywood$has_heywood), type = ifelse(rf$converged && !rf$heywood$has_heywood, "message", "warning"))
      })
    }, error = function(e) shiny::showNotification(paste("SEM Fit error:", conditionMessage(e)), type = "error", duration = 8))
  })

  weak_fit <- function(rf) {
    if (is.null(rf)) return(character())
    g <- function(m) suppressWarnings(as.numeric(rf$fm_df$Value[rf$fm_df$Metric == m][1L]))
    c(if (isTRUE(g("CFI") < 0.90)) sprintf("CFI %.3f", g("CFI")), if (isTRUE(g("RMSEA") > 0.08)) sprintf("RMSEA %.3f", g("RMSEA")),
      if (isTRUE(g("SRMR") > 0.10)) sprintf("SRMR %.3f", g("SRMR")))
  }
  output$fit_status_banner <- shiny::renderUI({
    rf <- res_fit(); if (is.null(rf)) return(shiny::div(class = "alert alert-secondary py-2 mb-0 small", "Locked / Pending"))
    if (!isTRUE(rf$converged)) return(shiny::div(class = "alert alert-danger py-2 mb-0 small fw-bold", "Did not converge"))
    if (isTRUE(rf$heywood$has_heywood)) return(shiny::div(class = "alert alert-warning py-2 mb-0 small fw-bold", "Converged — Heywood warning"))
    if (length(weak_fit(rf))) return(shiny::div(class = "alert alert-warning py-2 mb-0 small fw-bold", sprintf("Converged, weak fit: %s", paste(weak_fit(rf), collapse = ", "))))
    shiny::div(class = "alert alert-success py-2 mb-0 small fw-bold", sprintf("Converged, fit acceptable: %s", rf$pool_note))
  })

  output$vis_postfit <- visNetwork::renderVisNetwork({
    rf <- res_fit(); gc <- res_gate_c()
    if (is.null(rf) || is.null(gc)) return(build_sem_visnetwork(NULL, character(), character(), character(), character(), character(), character(), mode = "postfit", height_px = "560px"))
    build_sem_visnetwork(rf$pe_df, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat, gc$exo_obs, gc$endo_obs,
                         r2_vec = rf$r2_vec, show_numbers = isTRUE(input$chk_show_numbers),
                         click_input_id = "clicked_postfit_node", saved_positions = saved_positions(), mode = "postfit", height_px = "560px")
  })

  # --- Click-a-Node Inspector ---
  output$ui_node_inspector <- shiny::renderUI({
    nd <- input$clicked_postfit_node; rf <- res_fit(); gc <- res_gate_c()
    if (is.null(rf) || is.null(gc)) return(NULL)
    if (is.null(nd) || !nzchar(nd)) {
      return(shiny::div(class = "small text-muted mt-2", "Tip: Click any oval or rectangle above to inspect its Class (Latent/Observed), Role (Exogenous/Endogenous), R², and top paths."))
    }
    is_err <- startsWith(nd, "e_") || startsWith(nd, "d_")
    cls_lbl <- if (startsWith(nd, "e_")) "Error Term (e)" else if (startsWith(nd, "d_")) "Disturbance (d)" else if (nd %in% gc$lat_vars) "Latent (Oval)" else "Observed (Rectangle)"
    role_lbl <- if (is_err) "Unexplained Variance" else if (nd %in% c(gc$endo_lat, gc$endo_obs)) "Endogenous (arrow(s) point IN)" else "Exogenous (starting cause)"
    r2_txt <- if (nd %in% names(rf$r2_vec) && is.finite(rf$r2_vec[[nd]])) sprintf("%.3f", rf$r2_vec[[nd]]) else "N/A"
    rel_paths <- rf$std_sol %>% dplyr::filter(.data$op %in% c("=~", "~", "~~"), (.data$lhs == nd | .data$rhs == nd), .data$lhs != .data$rhs) %>%
      dplyr::arrange(dplyr::desc(abs(.data$est.std))) %>% utils::head(5)
    top_res_txt <- "N/A"
    use_cor <- !is.null(rf$Res_cor) && is.matrix(rf$Res_cor) && (nd %in% rownames(rf$Res_cor))
    if (use_cor) {
      rc <- rf$Res_cor[nd, ]; rc[nd] <- 0
      mx <- which.max(abs(rc))
      if (length(mx) == 1L && is.finite(rc[mx])) {
        raw_part <- if (nd %in% rownames(rf$Res_mat) && names(rc)[mx] %in% colnames(rf$Res_mat)) {
          sprintf(" (raw=%.3f)", rf$Res_mat[nd, names(rc)[mx]])
        } else ""
        top_res_txt <- sprintf("%s ↔ %s corr.res = %.3f%s", nd, names(rc)[mx], rc[mx], raw_part)
      }
    } else if (nd %in% rownames(rf$Res_mat)) {
      rv <- rf$Res_mat[nd, ]; rv[nd] <- 0
      mx <- which.max(abs(rv))
      if (length(mx) == 1L && is.finite(rv[mx])) top_res_txt <- sprintf("%s ↔ %s raw.res = %.3f", nd, names(rv)[mx], rv[mx])
    }
    shiny::div(
      class = "node-inspector-card",
      shiny::tags$div(class = "d-flex justify-content-between align-items-center mb-2",
                      shiny::tags$strong(sprintf("Node Inspector: %s", nd), class = "text-primary"),
                      shiny::tags$span(sprintf("%s  |  %s", cls_lbl, role_lbl), class = "badge bg-light text-dark border")),
      shiny::tags$div(class = "small mb-2", sprintf("R²: %s   |   Largest Residual (S - Sigma): %s", r2_txt, top_res_txt)),
      if (nrow(rel_paths) > 0) shiny::tags$ul(class = "small mb-0", lapply(seq_len(nrow(rel_paths)), function(i) {
        shiny::tags$li(sprintf("%s %s %s  →  std = %.3f (p = %s)", rel_paths$lhs[i], rel_paths$op[i], rel_paths$rhs[i], rel_paths$est.std[i], ifelse(is.na(rel_paths$pvalue[i]), "NA", signif(rel_paths$pvalue[i], 3))))
      }))
    )
  })

  # --- One-Click Top MI Sandbox ---
  shiny::observeEvent(input$btn_test_top_mi, {
    rf <- res_fit(); shiny::req(rf)
    if (is.null(rf$mi_df) || nrow(rf$mi_df) == 0) {
      shiny::showNotification("No modification indices above current filter.", type = "warning"); return()
    }
    top <- rf$mi_df[1, ]
    cand_line <- sprintf("%s %s %s", top$lhs, top$op, top$rhs)
    trial_syn <- paste(compiled_syntax(), cand_line, sep = "\n")
    tryCatch({
      rf_new <- run_sem_fit_core(trial_syn, rf$estimator_used, rf$missing_used)
      get_m <- function(df_fm, m_name) { v <- df_fm$Value[df_fm$Metric == m_name]; if (length(v) == 0) NA_real_ else v[1] }
      diff_p <- tryCatch({
        lrt <- if (isTRUE(rf$is_mi_fit)) plain_df(lavaan.mi::lavTestLRT.mi(rf_new$fit, h1 = rf$fit)) else plain_df(lavaan::lavTestLRT(rf_new$fit, rf$fit))
        pv <- unlist(lrt[, grep("^Pr", names(lrt)), drop = FALSE]); pv <- pv[is.finite(pv)]
        if (length(pv)) signif(unname(pv[1]), 4) else NA_real_
      }, error = function(e) NA_real_)
      cmp <- tibble::tibble(
        Metric = c("CHISQ", "DF", "CFI", "TLI", "RMSEA", "SRMR", "AIC", "BIC"),
        Before = vapply(c("CHISQ", "DF", "CFI", "TLI", "RMSEA", "SRMR", "AIC", "BIC"), function(m) get_m(rf$fm_df, m), numeric(1)),
        After  = vapply(c("CHISQ", "DF", "CFI", "TLI", "RMSEA", "SRMR", "AIC", "BIC"), function(m) get_m(rf_new$fm_df, m), numeric(1))
      ) %>% dplyr::mutate(Delta = round(.data$After - .data$Before, 4)) %>%
        dplyr::bind_rows(tibble::tibble(Metric = "DIFF_TEST_p (scaled if robust)", Before = NA_real_, After = diff_p, Delta = NA_real_))
      mi_trial(list(lhs = top$lhs, op = top$op, rhs = top$rhs, line = cand_line, cmp = cmp, rf_new = rf_new))
      shiny::showNotification(sprintf("Trial ready for: %s", cand_line), type = "message")
    }, error = function(e) shiny::showNotification(paste("MI trial failed:", conditionMessage(e)), type = "error", duration = 8))
  })

  shiny::observeEvent(input$btn_keep_top_mi, {
    tr <- mi_trial(); shiny::req(tr)
    reason <- trimws(input$in_mi_reason)
    if (nchar(reason) < 5L) {
      shiny::showNotification("Please enter a theoretical reason (at least 5 characters) before keeping a modification index.", type = "error", duration = 7)
      return()
    }
    if (tr$op == "~~") {
      cov_blocks(dplyr::bind_rows(cov_blocks(), tibble::tibble(var_a = tr$lhs, var_b = tr$rhs)))
    } else {
      suppress_next_invalidation(TRUE)
      cur_ex <- trimws(extra_syntax_rv())
      new_ex <- ifelse(nzchar(cur_ex), paste(cur_ex, tr$line, sep = "\n"), tr$line)
      extra_syntax_rv(new_ex)
      shiny::updateTextAreaInput(session, "in_extra_syntax", value = new_ex)
    }
    # Update Gate C identification metadata to reflect kept parameter while keeping the fitted model!
    gc_new <- tryCatch(compute_identification_info(tr$rf_new$syntax_used, model_data(), tr$rf_new$estimator_used, input$in_missing, ordinal_vars = input$in_ordinal_vars), error = function(e) res_gate_c())
    res_gate_c(gc_new)
    res_fit(tr$rf_new)
    gates$fit <- isTRUE(tr$rf_new$converged)
    mi_trial(NULL)
    mi_history(dplyr::bind_rows(
      tibble::tibble(Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Change = tr$line, Theoretical_Reason = reason),
      mi_history()
    ))
    shiny::updateTextInput(session, "in_mi_reason", value = "")
    log_audit("MI_APPLIED", "Kept top MI change", sprintf("%s | Reason: %s", tr$line, reason))
    shiny::showNotification(sprintf("Kept %s (reason logged) — fitted model preserved!", tr$line), type = "message", duration = 6)
  })
  output$dt_mi_history <- DT::renderDT({
    mh <- mi_history()
    if (nrow(mh) == 0L) return(DT::datatable(data.frame(Message = "No modification indices kept yet."), options = list(dom = "t"), rownames = FALSE))
    DT::datatable(mh, options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE)
  })

  shiny::observeEvent(input$btn_undo_top_mi, {
    tr <- mi_trial(); if (!is.null(tr)) log_audit("MI_UNDO", "Discarded MI trial", tr$line)
    mi_trial(NULL); shiny::showNotification("Trial discarded.", type = "warning")
  })

  output$ui_mi_trial_status  <- shiny::renderUI({ tr <- mi_trial(); if (is.null(tr)) return(NULL); shiny::div(class = "alert alert-info py-2 small", sprintf("Testing: %s  —  review deltas below, then Keep or Undo.", tr$line)) })
  output$dt_mi_trial_compare <- DT::renderDT({ tr <- mi_trial(); if (is.null(tr)) return(NULL); DT::datatable(tr$cmp, options = list(dom = "t"), rownames = FALSE) })

  output$dt_fit_measures    <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); DT::datatable(rf$fm_df, options = list(pageLength = 25, dom = "t"), rownames = FALSE) })
  output$plt_fit_indices    <- plotly::renderPlotly({ rf <- res_fit(); if (is.null(rf)) return(plotly::plotly_empty()); plotly::ggplotly(make_fit_indices_gg(rf$fm_df)) })
  output$dt_cr_ave          <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || nrow(rf$cr_ave_df) == 0) return(DT::datatable(data.frame(Message = "Fit model with latent ovals first."))); DT::datatable(rf$cr_ave_df, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })
  output$dt_htmt            <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || is.null(rf$htmt_df)) return(DT::datatable(data.frame(Message = "Need >= 2 latent constructs with >= 2 items each."))); DT::datatable(rf$htmt_df, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })
  output$dt_hypothesis      <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || is.null(rf$hyp_df) || nrow(rf$hyp_df) == 0) return(DT::datatable(data.frame(Message = "Add structural arrows (X -> Y) and fit model to generate hypotheses."))); DT::datatable(rf$hyp_df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE) })
  output$dt_mediation       <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || nrow(rf$med_df) == 0) return(DT::datatable(data.frame(Message = "No X -> M -> Y mediation chain detected in your structural arrows."))); DT::datatable(rf$med_df, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })
  shiny::observeEvent(input$btn_run_boot_med, {
    rf <- res_fit(); shiny::req(rf)
    if (isTRUE(rf$is_mi_fit)) {
      shiny::showNotification("Multiply imputed data (lavaan.mi) already uses Monte Carlo 95% CI (20,000 draws).", type = "message", duration = 6); return()
    }
    if (nrow(rf$med_df) == 0L) {
      shiny::showNotification("No X -> M -> Y mediation chain detected.", type = "warning"); return()
    }
    tryCatch({
      shiny::withProgress(message = sprintf("Running %d bootstrap draws...", input$in_boot_r), value = 0.3, {
        R <- max(200L, as.integer(input$in_boot_r))
        # Resample rows and refit the SAME fitted model (keeps constraints, fixed values, estimator and missing-data handling)
        boot_fun <- function(x) {
          pt <- lavaan::parTable(x); ss <- lavaan::standardizedSolution(x, se = FALSE)
          i <- pt$op == "~"; j <- ss$op == "~"
          c(stats::setNames(as.numeric(pt$est[i]), paste0("u|", pt$lhs[i], "~", pt$rhs[i])),
            stats::setNames(as.numeric(ss$est.std[j]), paste0("s|", ss$lhs[j], "~", ss$rhs[j])))
        }
        point <- boot_fun(rf$fit)
        B <- suppressWarnings(lavaan::bootstrapLavaan(rf$fit, R = R, FUN = boot_fun, iseed = 20261226L))
        B <- matrix(as.numeric(B), ncol = length(point), dimnames = list(NULL, names(point)))
        B <- B[stats::complete.cases(B), , drop = FALSE]
        usable <- nrow(B)
        if (usable < 0.5 * R) stop(sprintf("Only %d of %d bootstrap samples produced a solution; the model is too unstable to bootstrap.", usable, R))
        pct <- function(v) stats::quantile(v, c(0.025, 0.975), names = FALSE)
        chains <- lapply(rf$med_df$Chain, function(ch) trimws(strsplit(ch, "->", fixed = TRUE)[[1]]))
        chain_keys <- function(p, pre) paste0(pre, "|", p[-1L], "~", p[-length(p)])
        chain_prod <- function(p, pre) apply(B[, chain_keys(p, pre), drop = FALSE], 1L, prod)
        med_new <- rf$med_df
        med_new$Std_CI_Lower <- NA_real_; med_new$Std_CI_Upper <- NA_real_
        for (i in seq_along(chains)) {
          p <- chains[[i]]
          sim <- chain_prod(p, "u"); ci <- pct(sim); ci_s <- pct(chain_prod(p, "s"))
          med_new$SE_Indirect[i]  <- round(stats::sd(sim), 4)
          med_new$CI_Lower_95[i]  <- round(ci[1], 4)
          med_new$CI_Upper_95[i]  <- round(ci[2], 4)
          med_new$Std_CI_Lower[i] <- round(ci_s[1], 4)
          med_new$Std_CI_Upper[i] <- round(ci_s[2], 4)
          if (is.finite(med_new$Total_Unstd[i])) {
            same <- Filter(function(q) q[1L] == p[1L] && q[length(q)] == p[length(p)], chains)
            tot <- Reduce(`+`, lapply(same, chain_prod, pre = "u"))
            dk <- paste0("u|", p[length(p)], "~", p[1L])
            if (dk %in% colnames(B)) tot <- tot + B[, dk]
            tci <- pct(tot)
            med_new$Total_CI_Lower[i] <- round(tci[1], 4); med_new$Total_CI_Upper[i] <- round(tci[2], 4)
          }
          med_new$CI_Method[i]   <- sprintf("Bootstrap percentile (%d/%d usable, %s)", usable, R, rf$estimator_used)
          med_new$Significant[i] <- if (ci[1] > 0 || ci[2] < 0) "YES (95% CI excludes 0)" else "NO (95% CI includes 0)"
        }
        rf$med_df <- med_new
        rf$boot_meta <- list(R = R, iseed = 20261226L)
        rf$hyp_df <- compute_hypothesis_table(if (!is.null(rf$std_sol_raw)) rf$std_sol_raw else rf$std_sol, pe_df = rf$pe_df, med_df = med_new)
        res_fit(rf)
        log_audit("BOOTSTRAP", "Updated mediation 95% CI", sprintf("%d/%d usable draws | est=%s | seed=20261226", usable, R, rf$estimator_used))
        shiny::showNotification(sprintf("Bootstrap mediation 95%% CIs updated (%d/%d usable draws).", usable, R), type = if (usable < 0.9 * R) "warning" else "message", duration = 6)
      })
    }, error = function(e) shiny::showNotification(paste("Bootstrap error:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$dt_std_loadings    <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); DT::datatable(rf$std_load, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$plt_loading_forest <- plotly::renderPlotly({ rf <- res_fit(); if (is.null(rf)) return(plotly::plotly_empty()); plotly::ggplotly(make_loading_forest_gg(rf$std_load)) })
  output$dt_r2              <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); DT::datatable(rf$r2_df, options = list(pageLength = 10, dom = "tp"), rownames = FALSE) })
  output$plt_res_heatmap    <- plotly::renderPlotly({ rf <- res_fit(); if (is.null(rf)) return(plotly::plotly_empty()); plotly::ggplotly(make_residual_heatmap_gg(rf$Res_mat)) })
  output$dt_res_matrix      <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); DT::datatable(round(as.data.frame(rf$Res_mat), 4), options = list(pageLength = 12, scrollX = TRUE)) })
  output$dt_res_cor         <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || length(rf$Res_cor) == 0) return(DT::datatable(data.frame(Message = "Fit model first."))); DT::datatable(round(as.data.frame(unclass(rf$Res_cor)), 3), options = list(pageLength = 12, scrollX = TRUE)) })
  output$dt_heywood         <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); if (!isTRUE(rf$heywood$has_heywood)) return(DT::datatable(data.frame(Status = "OK — Zero Heywood cases."), options = list(dom = "t"), rownames = FALSE)); DT::datatable(rf$heywood$flagged_tbl, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$dt_modindices      <- DT::renderDT({ rf <- res_fit(); if (is.null(rf)) return(DT::datatable(data.frame(Message = "Fit model first."))); if (nrow(rf$mi_df) == 0) return(DT::datatable(data.frame(Status = "No MIs above threshold."))); DT::datatable(rf$mi_df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$dt_nested_lrt      <- DT::renderDT({ rf <- res_fit(); if (is.null(rf) || is.null(rf$lrt_df)) return(DT::datatable(data.frame(Message = "Add nested syntax in Tab 2."), options = list(dom = "t"), rownames = FALSE)); DT::datatable(rf$lrt_df, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) })

  # --- TAB 6: 3D & EXPORT ---
  output$plt_3d_res_surface    <- plotly::renderPlotly({ rf <- res_fit(); if (is.null(rf)) return(plotly::plotly_empty()); make_residual_surface_3d(rf$Res_mat) })
  output$plt_3d_factor_scatter <- plotly::renderPlotly({ rf <- res_fit(); if (is.null(rf)) return(plotly::plotly_empty()); make_factor_scatter_3d(if (isTRUE(rf$is_mi_fit)) NULL else rf$fit, rf$std_load) })
  locked_script_text <- shiny::reactive({
    generate_locked_r_script(
      data_filename = if (is.null(df_raw())) data_source_name() else "analysis_data.rds",
      latent_tbl = latent_blocks(),
      compiled_syntax = compiled_syntax(),
      nested_syntax = input$in_nested_syntax,
      estimator = input$in_estimator,
      missing_opt = input$in_missing,
      mice_m = if (isTRUE(res_mice()$used_mice)) res_mice()$m else input$in_mice_m,
      mice_maxit = if (isTRUE(res_mice()$used_mice)) res_mice()$maxit else input$in_mice_maxit,
      miss_thresh_pct = input$in_miss_thresh,
      maha_alpha = input$in_maha_alpha,
      mi_cutoff = input$in_mi_cutoff,
      out_dir = input$export_out_dir,
      na_strings = parse_na_codes(),
      ordinal_vars = input$in_ordinal_vars,
      ord_mice_method = input$in_ord_mice_method,
      allow_listwise_drop = isTRUE(input$chk_allow_listwise_drop),
      mi_history_tbl = mi_history(),
      fit_recipe = if (!is.null(res_fit())) res_fit()$fit_recipe else NULL,
      use_mi_locked = if (!is.null(res_fit())) isTRUE(res_fit()$is_mi_fit) else !is.null(res_mice()),
      boot_meta = if (!is.null(res_fit())) res_fit()$boot_meta else NULL
    )
  })
  output$ui_locked_script_preview <- shiny::renderUI({ shiny::div(class = "syntax-box", locked_script_text()) })
  output$dt_audit_log <- DT::renderDT({ DT::datatable(audit_log(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })


  # --- SEM Version 2.0: 1-Click Demo Datasets, AI Prompt Spec & Excel Template ---
  load_demo_into_app <- function(which_demo) {
    dm <- make_demo_dataset(which_demo)
    df_raw(dm$df); df_proc(dm$df); is_imputed(FALSE); res_mcar(NULL); res_mice(NULL)
    latent_blocks(empty_latent_blocks())
    struct_blocks(tibble::tibble(predictors = character(), outcome = character()))
    cov_blocks(tibble::tibble(var_a = character(), var_b = character()))
    canvas_nodes(tibble::tibble(id = character(), shape = character(), value_label = character(), x = numeric(), y = numeric()))
    saved_positions(list()); palette_history(list())
    mi_history(tibble::tibble(Timestamp = character(), Change = character(), Theoretical_Reason = character()))
    extra_syntax_rv("")
    shiny::updateTextAreaInput(session, "in_extra_syntax", value = "")
    data_source_name(dm$name); invalidate_from("A"); gates$data <- TRUE
    update_builder_choices_from_data(dm$df)
    # Parse demo lavaan syntax directly into blocks
    pt_d <- lavaan::lavaanify(dm$syntax, auto = FALSE, model.type = "sem")
    pt_d <- pt_d[pt_d$user == 1L, , drop = FALSE]
    l_rows <- lapply(unique(pt_d$lhs[pt_d$op == "=~"]), function(lv) {
      sub <- pt_d[pt_d$op == "=~" & pt_d$lhs == lv, , drop = FALSE]
      wts <- ifelse(sub$free == 0L & !is.na(sub$ustart), as.character(sub$ustart), "")
      tibble::tibble(latent = lv, indicators = paste(sub$rhs, collapse = ", "),
                     weights = if (any(nzchar(wts))) paste(wts, collapse = ", ") else "")
    })
    latent_blocks(dplyr::bind_rows(l_rows))
    reg_d <- pt_d[pt_d$op == "~", , drop = FALSE]
    if (nrow(reg_d) > 0L) {
      s_rows <- lapply(unique(reg_d$lhs), function(out_v) {
        tibble::tibble(predictors = paste(unique(reg_d$rhs[reg_d$lhs == out_v]), collapse = " + "), outcome = out_v)
      })
      struct_blocks(dplyr::bind_rows(s_rows))
    }
    log_audit("DEMO", "Loaded opt-in smoke-test preset", sprintf("%s (N=%d, p=%d)", dm$name, nrow(dm$df), ncol(dm$df)), source = "demo")
    shiny::showNotification(sprintf("Loaded %s! Click 'Run Gate A' in Tab 3 or explore Tab 2.", dm$name), type = "message", duration = 6)
  }
  # Allow live switching between Excel sheets without re-uploading
  shiny::observeEvent(input$in_excel_sheet, {
    f_info <- input$data_file
    sh <- input$in_excel_sheet
    shiny::req(f_info, sh)
    if (!(tolower(tools::file_ext(f_info$name)) %in% c("xlsx", "xls"))) return()
    cur_sh <- attr(df_raw(), "sheet_name")
    if (identical(sh, cur_sh)) return()
    tryCatch({
      parsed <- parse_sem_upload(f_info$datapath, f_info$name, na_strings = parse_na_codes(), sheet_name = sh)
      df_raw(parsed); df_proc(parsed); is_imputed(FALSE); res_mcar(NULL); res_mice(NULL)
      # Clear stale model, canvas, invariance, and MI state on sheet switch
      latent_blocks(empty_latent_blocks())
      struct_blocks(tibble::tibble(predictors = character(), outcome = character()))
      cov_blocks(tibble::tibble(var_a = character(), var_b = character()))
      canvas_nodes(tibble::tibble(id = character(), shape = character(), value_label = character(), x = numeric(), y = numeric()))
      saved_positions(list()); palette_history(list()); inv_res(NULL)
      mi_history(tibble::tibble(Timestamp = character(), Change = character(), Theoretical_Reason = character()))
      extra_syntax_rv("")
      shiny::updateTextAreaInput(session, "in_extra_syntax", value = "")
      invalidate_from("A"); gates$data <- TRUE
      update_builder_choices_from_data(parsed)
      log_audit("DATA", "Switched Excel sheet (model blocks reset)", sprintf("%s [%s] (N=%d, p=%d)", f_info$name, sh, nrow(parsed), ncol(parsed)), source = "upload")
      shiny::showNotification(sprintf("Loaded sheet '%s' (%d rows, %d cols).", sh, nrow(parsed), ncol(parsed)), type = "message", duration = 4)
    }, error = function(e) shiny::showNotification(paste("Sheet load error:", conditionMessage(e)), type = "error", duration = 6))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$btn_demo_hs39, { load_demo_into_app("hs39") })
  shiny::observeEvent(input$btn_demo_med,  { load_demo_into_app("mediation") })
  shiny::observeEvent(input$btn_demo_lgcm, { load_demo_into_app("lgcm_na") })

  shiny::observeEvent(input$btn_show_ai_prompt, {
    ai_prompt_txt <- paste(
      "Create an Excel workbook (.xlsx) compatible with SEM Version 2.0:",
      "1. Sheet 'Data': raw respondent rows, 1 header row, numeric columns for indicators (no merged cells, no total rows).",
      "2. Sheet 'Model_Syntax': 1 column named 'syntax' with one lavaan equation per row:",
      "   - Latent factors: FactorName =~ item1 + item2 + item3",
      "   - Regressions: Outcome ~ Predictor1 + Predictor2",
      "   - Covariances: VarA ~~ VarB",
      "3. (Optional) Sheet 'Settings': columns 'setting' and 'value' (e.g., estimator=MLR, missing=fiml, ordinal_vars=q1,q2, mi_cutoff=10).",
      "4. Column names in 'Data' and 'Model_Syntax' should match (SEM v2.0 also auto-normalizes spaces and capitalization).",
      "5. Do NOT put a README or summary sheet before 'Data' (SEM v2.0 auto-skips them, and 'Data' is cleanest).",
      sep = "\n"
    )
    shiny::showModal(shiny::modalDialog(
      title = "Copy-Paste Prompt for Any AI (ChatGPT / Claude / Gemini)",
      shiny::tags$p("Paste this instruction along with your survey data or model description into any AI to generate a guaranteed plug-and-play Excel file for SEM Version 2.0:"),
      shiny::tags$pre(class = "syntax-box", ai_prompt_txt),
      easyClose = TRUE, footer = shiny::modalButton("Close")
    ))
  })

  output$btn_download_ai_template <- shiny::downloadHandler(
    filename = function() "SEM_v2_AI_Template.xlsx",
    content = function(file) {
      wb <- openxlsx::createWorkbook()
      hdr <- openxlsx::createStyle(fgFill = "#1E3A8A", fontColour = "#FFFFFF", textDecoration = "bold", border = "Bottom")
      dm <- make_demo_dataset("mediation")
      openxlsx::addWorksheet(wb, "Data")
      openxlsx::writeData(wb, "Data", dm$df, headerStyle = hdr)
      openxlsx::setColWidths(wb, "Data", cols = seq_len(ncol(dm$df)), widths = "auto")
      openxlsx::addWorksheet(wb, "Model_Syntax")
      syn_tbl <- data.frame(syntax = strsplit(dm$syntax, "\n")[[1]], stringsAsFactors = FALSE)
      openxlsx::writeData(wb, "Model_Syntax", syn_tbl, headerStyle = hdr)
      openxlsx::setColWidths(wb, "Model_Syntax", cols = 1, widths = 55)
      openxlsx::addWorksheet(wb, "Settings")
      set_tbl <- data.frame(
        setting = c("estimator", "missing", "ordinal_vars", "mi_cutoff", "boot_r"),
        value = c("MLR", "fiml", "", "10", "2000"),
        stringsAsFactors = FALSE
      )
      openxlsx::writeData(wb, "Settings", set_tbl, headerStyle = hdr)
      openxlsx::setColWidths(wb, "Settings", cols = 1:2, widths = "auto")
      openxlsx::addWorksheet(wb, "AI_Instructions")
      inst_tbl <- data.frame(
        Step = 1:5,
        Rule = c(
          "Place respondent-level numeric data in Sheet 'Data' with a single clean header row and no merged cells.",
          "Place one lavaan equation per row in Sheet 'Model_Syntax' under header 'syntax' (use =~, ~, ~~).",
          "Optional: fill Sheet 'Settings' with estimator (ML/MLR/WLSMV), missing (fiml/listwise/mice_hitl), ordinal_vars.",
          "Optional: add Sheet 'Positions' (node, x, y) for custom fixed node coordinates on the path diagram.",
          "Missing values can be blank, NA, NaN, NULL, or '.' — never put text notes inside numeric columns."
        ),
        stringsAsFactors = FALSE
      )
      openxlsx::writeData(wb, "AI_Instructions", inst_tbl, headerStyle = hdr)
      openxlsx::setColWidths(wb, "AI_Instructions", cols = c(1, 2), widths = c(8, 95))
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    },
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  )

  output$dt_fornell_larcker <- DT::renderDT({
    rf <- res_fit()
    if (is.null(rf) || is.null(rf$fornell_larcker_df)) return(NULL)
    DT::datatable(rf$fornell_larcker_df, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })

  output$ui_apa_report <- shiny::renderUI({
    rf <- res_fit()
    txt <- generate_apa_report(rf)
    shiny::tags$div(
      style = "background:#FFFFFF; border:1.5px solid #CBD5E1; border-radius:8px; padding:16px 20px; line-height:1.65; font-family:Georgia, 'Times New Roman', serif; font-size:0.98rem; color:#0F172A; white-space:pre-wrap;",
      txt
    )
  })

# ==============================================================================
# 5. FAIL-SAFE EXPORT ENGINE
# ==============================================================================
  generate_master_excel <- function(file_path) {
    wb <- openxlsx::createWorkbook()
    hdr_style <- openxlsx::createStyle(fgFill = "#2C3E50", fontColour = "#FFFFFF", textDecoration = "bold", border = "Bottom")
    write_styled_sheet <- function(nm, df_obj) {
      openxlsx::addWorksheet(wb, nm)
      if (is.null(df_obj) || nrow(df_obj) == 0) openxlsx::writeData(wb, nm, data.frame(Status = "No data populated yet."))
      else { openxlsx::writeData(wb, nm, df_obj, headerStyle = hdr_style); openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(df_obj)), widths = "auto") }
    }
    if (is.null(df_proc())) {
      openxlsx::addWorksheet(wb, "Status"); openxlsx::writeData(wb, "Status", data.frame(Message = "No dataset uploaded yet."))
      openxlsx::saveWorkbook(wb, file_path, overwrite = TRUE); return(invisible(file_path))
    }
    write_styled_sheet("Audit_Log", audit_log())
    write_styled_sheet("Latent_Blocks", latent_blocks())
    write_styled_sheet("Structural_Paths", struct_blocks())
    write_styled_sheet("Covariances", cov_blocks())
    rm <- res_mice()
    write_styled_sheet("Imputation_Plan", if (!is.null(rm)) rm$plan else build_imputation_plan(df_raw()))
    imp_prof <- if (!is.null(rm) && !is.null(rm$profile) && nrow(rm$profile) > 0L) rm$profile else {
      status_sheet_df("Inactive", ifelse(identical(input$in_missing, "mice_hitl"),
                                         "MICE selected but not yet executed.",
                                         sprintf("No imputation performed under missing='%s'.", input$in_missing)))
    }
    write_styled_sheet("Imputation_Profile", imp_prof)
    ga <- res_gate_a(); write_styled_sheet("Gate_A_Schema", if (!is.null(ga)) ga$tbl else NULL)
    gb <- res_gate_b()
    write_styled_sheet("Gate_B_Mardia", if (!is.null(gb)) gb$mardia else NULL)
    write_styled_sheet("Gate_B_Univariate", if (!is.null(gb)) gb$univ else NULL)
    write_styled_sheet("Gate_B_Mahalanobis", if (!is.null(gb)) utils::head(gb$maha$tbl, 500) else NULL)
    gc <- res_gate_c()
    write_styled_sheet("Gate_C_Identification", if (!is.null(gc)) tibble::tibble(s = gc$s, knowns = gc$knowns, t_free = gc$t_free, df = gc$df, status = gc$status, rank_check = gc$rank_check, N = gc$n_used, N_per_parameter = round(gc$n_per_param, 2), power_close_fit = round(gc$power_close_fit, 3)) else NULL)
    rf <- if (isTRUE(gates$fit)) res_fit() else NULL
    write_styled_sheet("Fit_Measures", if (!is.null(rf)) rf$fm_df else NULL)
    write_styled_sheet("CR_AVE_Validity", if (!is.null(rf)) rf$cr_ave_df else NULL)
    write_styled_sheet("HTMT_Matrix", if (!is.null(rf)) rf$htmt_df else NULL)
    write_styled_sheet("Fornell_Larcker", if (!is.null(rf)) rf$fornell_larcker_df else NULL)
    write_styled_sheet("APA_Narrative", if (!is.null(rf)) tibble::tibble(APA_7th_Results = strsplit(generate_apa_report(rf), "\n\n")[[1]]) else NULL)
    if (!is.null(inv_current())) { write_styled_sheet("Invariance", inv_current()$table); write_styled_sheet("Group_Estimates", inv_current()$estimates) }
    write_styled_sheet("Hypothesis_Table", if (!is.null(rf)) rf$hyp_df else NULL)
    med_out <- if (!is.null(rf) && nrow(rf$med_df) > 0L) rf$med_df else {
      status_sheet_df("No mediation paths", ifelse(!is.null(rf) && isTRUE(rf$is_lgcm),
                                                   "No X -> M -> Y mediation chain specified in this LGCM.",
                                                   "No X -> M -> Y mediation chain detected in structural arrows."))
    }
    write_styled_sheet("Mediation_Effects", med_out)
    write_styled_sheet("Standardized_Solution", if (!is.null(rf)) rf$std_sol else NULL)
    write_styled_sheet("Parameter_Estimates", if (!is.null(rf)) rf$pe_df else NULL)
    write_styled_sheet("R_Squared", if (!is.null(rf)) rf$r2_df else NULL)
    mi_out <- if (!is.null(rf) && nrow(rf$mi_df) > 0L) rf$mi_df else {
      status_sheet_df("None above threshold", sprintf("No modification indices >= %.2f (or model just-identified).", input$in_mi_cutoff))
    }
    write_styled_sheet("Modification_Indices", mi_out)
    mi_kept_out <- if (nrow(mi_history()) > 0L) mi_history() else {
      status_sheet_df("No modification indices kept", "No MI candidates were accepted during this session.")
    }
    write_styled_sheet("MI_Kept_Log", mi_kept_out)
    write_styled_sheet("Residual_S_minus_Sigma", if (!is.null(rf) && length(rf$Res_mat) > 0L) tibble::rownames_to_column(as.data.frame(rf$Res_mat), "Variable") else NULL)
    write_styled_sheet("Residual_Correlations", if (!is.null(rf) && length(rf$Res_cor) > 0L) tibble::rownames_to_column(as.data.frame(unclass(rf$Res_cor)), "Variable") else NULL)
    write_styled_sheet("Exogenous_Moments", if (!is.null(rf) && !is.null(rf$exog_audit_df)) rf$exog_audit_df else NULL)
    write_styled_sheet("Fit_Matrix_Sanity", if (!is.null(rf) && !is.null(rf$sanity_df)) rf$sanity_df else NULL)
    openxlsx::addWorksheet(wb, "Diagnostic_Plots")
    if (!is.null(rf)) {
      openxlsx::writeData(wb, "Diagnostic_Plots", tibble::tibble(
        Run_ID = rf$run_id, Timestamp = rf$timestamp, Model_Type = ifelse(isTRUE(rf$is_lgcm), "LGCM", "SEM"),
        Estimator = rf$estimator_used, Missing = rf$missing_used,
        Sanity_Status = ifelse(isTRUE(rf$sanity_ok), "PASS/WARN", "FAIL")
      ), headerStyle = hdr_style)
      f1 <- tempfile(fileext = ".png"); f2 <- tempfile(fileext = ".png"); f3 <- tempfile(fileext = ".png")
      ggplot2::ggsave(f1, make_residual_heatmap_gg(rf$Res_mat), width = 7, height = 5, dpi = 150)
      ggplot2::ggsave(f2, make_fit_indices_gg(rf$fm_df), width = 7, height = 4, dpi = 150)
      ggplot2::ggsave(f3, make_loading_forest_gg(rf$std_load), width = 7, height = 4.5, dpi = 150)
      openxlsx::insertImage(wb, "Diagnostic_Plots", f1, startRow = 4, startCol = 1, width = 7, height = 5)
      openxlsx::insertImage(wb, "Diagnostic_Plots", f2, startRow = 31, startCol = 1, width = 7, height = 4)
      openxlsx::insertImage(wb, "Diagnostic_Plots", f3, startRow = 53, startCol = 1, width = 7, height = 4.5)
      if (isTRUE(rf$is_lgcm)) {
        f4 <- tempfile(fileext = ".png")
        ggplot2::ggsave(f4, make_lgcm_trajectory_gg(rf, df_raw()), width = 7, height = 4.2, dpi = 150)
        openxlsx::insertImage(wb, "Diagnostic_Plots", f4, startRow = 77, startCol = 1, width = 7, height = 4.2)
      }
    } else {
      openxlsx::writeData(wb, "Diagnostic_Plots", status_sheet_df("Pending fit", "Run SEM fit (Tab 5) to populate diagnostic plots."))
    }
    openxlsx::saveWorkbook(wb, file_path, overwrite = TRUE); invisible(file_path)
  }

  write_hardlock_artifacts <- function(target_dir) {
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    # Note: saves respondent-level data inside the hard-lock bundle for reproducibility; verify privacy before sharing externally.
    if (!is.null(df_raw())) saveRDS(df_raw(), file.path(target_dir, "analysis_data.rds"))
    tryCatch({
      ver_list <- list(
        exported_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
        R_version = paste(R.version$major, R.version$minor, sep = "."),
        packages = stats::setNames(lapply(c("lavaan", "lavaan.mi", "mice", "shiny", "openxlsx"), function(p) {
          as.character(tryCatch(utils::packageVersion(p), error = function(e) "not_installed"))
        }), c("lavaan", "lavaan.mi", "mice", "shiny", "openxlsx"))
      )
      jsonlite::write_json(ver_list, file.path(target_dir, "session_versions.json"), auto_unbox = TRUE, pretty = TRUE)
    }, error = function(e) NULL)
    writeLines(c(
      "SEM Hard-Lock Bundle — Privacy & Replay Notice",
      "==============================================",
      "1. PRIVACY WARNING: This bundle includes analysis_data.rds containing",
      "   respondent-level data. Review privacy/IRB rules before sharing externally.",
      "2. REPLAY: Run `Rscript sem_run_locked.R` from any directory; the script",
      "   locates analysis_data.rds next to itself automatically.",
      "3. VERSIONS: See session_versions.json for R and package versions used."
    ), con = file.path(target_dir, "README.txt"), useBytes = TRUE)
    writeLines(locked_script_text(), con = file.path(target_dir, "sem_run_locked.R"), useBytes = TRUE)
    generate_master_excel(file.path(target_dir, "sem_audit_workbook.xlsx"))
    readr::write_csv(audit_log(), file.path(target_dir, "audit_log.csv"))
    writeLines(compiled_syntax(), file.path(target_dir, "model_syntax.lav"), useBytes = TRUE)
    gc <- res_gate_c()
    if (!is.null(gc)) {
      w_pre <- build_sem_visnetwork(gc$par_table, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat, gc$exo_obs, gc$endo_obs, mode = "prefit")
      tryCatch(htmlwidgets::saveWidget(w_pre, file.path(target_dir, "prefit_path_diagram.html"), selfcontained = FALSE), error = function(e) NULL)
      tryCatch({
        gg_pre <- make_static_path_diagram_gg(gc$par_table, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat, mode = "prefit", title = "Pre-Fit SEM Path Diagram")
        ggplot2::ggsave(file.path(target_dir, "prefit_path_diagram.png"), gg_pre, width = 9, height = 6, dpi = 200)
        ggplot2::ggsave(file.path(target_dir, "prefit_path_diagram.svg"), gg_pre, width = 9, height = 6)
      }, error = function(e) NULL)
    }
    rf <- if (isTRUE(gates$fit)) res_fit() else NULL
    if (!is.null(rf)) {
      readr::write_csv(rf$fm_df, file.path(target_dir, "fit_measures.csv"))
      readr::write_csv(rf$std_sol, file.path(target_dir, "standardized_solution.csv"))
      readr::write_csv(rf$pe_df, file.path(target_dir, "parameter_estimates.csv"))
      if (nrow(mi_history()) > 0L) readr::write_csv(mi_history(), file.path(target_dir, "mi_kept_log.csv"))
      readr::write_csv(rf$r2_df, file.path(target_dir, "r_squared.csv"))
      readr::write_csv(rf$mi_df, file.path(target_dir, "modification_indices.csv"))
      if (nrow(rf$cr_ave_df) > 0) readr::write_csv(rf$cr_ave_df, file.path(target_dir, "cr_ave_validity.csv"))
      if (!is.null(rf$htmt_df)) readr::write_csv(rf$htmt_df, file.path(target_dir, "htmt_matrix.csv"))
      if (!is.null(rf$hyp_df) && nrow(rf$hyp_df) > 0) readr::write_csv(rf$hyp_df, file.path(target_dir, "hypothesis_table.csv"))
      if (nrow(rf$med_df) > 0) readr::write_csv(rf$med_df, file.path(target_dir, "mediation_ci.csv"))
      write.csv(rf$S_obs, file.path(target_dir, "S_observed.csv"))
      write.csv(rf$Sigma_hat, file.path(target_dir, "Sigma_implied.csv"))
      write.csv(rf$Res_mat, file.path(target_dir, "Residual_S_minus_Sigma.csv"))
      if (length(rf$Res_cor) > 0) write.csv(unclass(rf$Res_cor), file.path(target_dir, "Residual_correlations.csv"))
      if (!is.null(rf$lrt_df)) readr::write_csv(rf$lrt_df, file.path(target_dir, "nested_model_lrt.csv"))
      ggplot2::ggsave(file.path(target_dir, "residual_heatmap.png"), make_residual_heatmap_gg(rf$Res_mat), width = 8, height = 6, dpi = 150)
      ggplot2::ggsave(file.path(target_dir, "fit_indices.png"), make_fit_indices_gg(rf$fm_df), width = 7, height = 4.5, dpi = 150)
      ggplot2::ggsave(file.path(target_dir, "loading_forest.png"), make_loading_forest_gg(rf$std_load), width = 8, height = 5, dpi = 150)
      if (!is.null(gc)) {
        w_post <- build_sem_visnetwork(rf$pe_df, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat, gc$exo_obs, gc$endo_obs,
                                       r2_vec = rf$r2_vec, show_numbers = isTRUE(input$chk_show_numbers), mode = "postfit")
        tryCatch(htmlwidgets::saveWidget(w_post, file.path(target_dir, "postfit_path_diagram.html"), selfcontained = FALSE), error = function(e) NULL)
        tryCatch({
          gg_post <- make_static_path_diagram_gg(rf$pe_df, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat,
                                                 r2_vec = rf$r2_vec, show_numbers = isTRUE(input$chk_show_numbers),
                                                 mode = "postfit", title = sprintf("Post-Fit SEM Path Diagram (%s)", rf$pool_note))
          ggplot2::ggsave(file.path(target_dir, "postfit_path_diagram.png"), gg_post, width = 10, height = 6.5, dpi = 200)
          save_svg_safe(gg_post, file.path(target_dir, "postfit_path_diagram.svg"), width = 10, height = 6.5)
        }, error = function(e) NULL)
      }
      if (!is.null(rf$sanity_df)) readr::write_csv(rf$sanity_df, file.path(target_dir, "fit_matrix_sanity.csv"))
      if (!is.null(rf$exog_audit_df)) readr::write_csv(rf$exog_audit_df, file.path(target_dir, "exogenous_moments_audit.csv"))
      if (isTRUE(rf$is_lgcm)) {
        tryCatch(ggplot2::ggsave(file.path(target_dir, "lgcm_trajectory.png"), make_lgcm_trajectory_gg(rf, df_raw()), width = 7.5, height = 4.4, dpi = 150), error = function(e) NULL)
      }
      tryCatch(htmlwidgets::saveWidget(make_residual_surface_3d(rf$Res_mat), file.path(target_dir, "residual_surface_3d.html"), selfcontained = FALSE), error = function(e) NULL)
      tryCatch(htmlwidgets::saveWidget(make_factor_scatter_3d(if (isTRUE(rf$is_mi_fit)) NULL else rf$fit, rf$std_load), file.path(target_dir, "factor_scatter_3d.html"), selfcontained = FALSE), error = function(e) NULL)
    }
    invisible(target_dir)
  }

  shiny::observeEvent(input$btn_write_disk, {
    tryCatch({
      base_d <- trimws(input$export_out_dir); if (!nzchar(base_d)) base_d <- "sem_hardlock_output"
      stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      out_d <- file.path(base_d, paste0("sem_bundle_", stamp))
      if (dir.exists(out_d)) out_d <- paste0(out_d, "_", sprintf("%04d", sample.int(9999L, 1L)))
      write_hardlock_artifacts(out_d); log_audit("EXPORT", "Hard-Lock written to disk", out_d)
      shiny::showNotification(sprintf("Bundle written to: %s", out_d), type = "message", duration = 7)
    }, error = function(e) shiny::showNotification(paste("Export failed:", conditionMessage(e)), type = "error", duration = 8))
  })
  output$btn_hardlock_zip <- shiny::downloadHandler(
    filename = function() sprintf("sem_hardlock_bundle_%s.zip", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      tmp_dir <- tempfile(pattern = "sem_hl_")
      write_hardlock_artifacts(tmp_dir)
      files_to_zip <- list.files(tmp_dir, full.names = FALSE, recursive = TRUE)
      old_wd <- setwd(tmp_dir); on.exit(setwd(old_wd), add = TRUE)
      zip::zipr(zipfile = file, files = files_to_zip, mode = "mirror")
      log_audit("EXPORT", "Hard-Lock ZIP downloaded", basename(file))
    },
    contentType = "application/zip"
  )
  output$btn_export_xlsx <- shiny::downloadHandler(
    filename = function() sprintf("sem_audit_workbook_%s.xlsx", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) { generate_master_excel(file); log_audit("EXPORT", "Excel workbook downloaded", basename(file)) },
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  )
  output$btn_export_svg <- shiny::downloadHandler(
    filename = function() sprintf("postfit_path_diagram_%s.svg", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      rf <- if (isTRUE(gates$fit)) res_fit() else NULL; gc <- res_gate_c()
      shiny::req(rf, gc)
      gg_post <- make_static_path_diagram_gg(rf$pe_df, gc$lat_vars, gc$obs_vars, gc$exo_lat, gc$endo_lat,
                                             r2_vec = rf$r2_vec, show_numbers = isTRUE(input$chk_show_numbers),
                                             mode = "postfit", title = sprintf("Post-Fit SEM Path Diagram (%s)", rf$pool_note))
      save_svg_safe(gg_post, file, width = 10, height = 6.5)
      log_audit("EXPORT", "SVG path diagram downloaded", basename(file))
    },
    contentType = "image/svg+xml"
  )
}

# ==============================================================================
# 6. APPLICATION RUNNER
# ==============================================================================
shiny::shinyApp(ui = ui, server = server)
