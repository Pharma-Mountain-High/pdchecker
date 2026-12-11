#' Prepare Test Data for Missing Test Checks
#'
#' @description
#' Extract one or more test datasets from a list of all data, merge them with
#' the visit dataset, and create standardized column names (TBNAME, TESTCAT,
#' TESTDE, TESTDAT, TESTTIM, TESTYN, ORRES) for subsequent missing test checks.
#' Results from multiple datasets are row-bound into one data frame.
#'
#' @details
#' ## Usage Workflow
#'
#' This function is used for data preparation before \code{\link{check_missing_test}}:
#'
#' ```r
#' # Step 1: Read config file once (if using config)
#' testconfig <- read_testconfig_file("test_config.xlsx")
#'
#' # Step 2: Prepare test data (can reuse testconfig multiple times)
#' lb_prepared <- prepare_test_data(
#'   data = list(LB = lb_data, SV = sv_data),
#'   test_dataset = "LB",
#'   config = testconfig
#' )
#'
#' eg_prepared <- prepare_test_data(
#'   data = list(EG = eg_data, SV = sv_data),
#'   test_dataset = "EG",
#'   config = testconfig
#' )
#'
#' # Step 3: Check missing
#' result <- check_missing_test(
#'   data = lb_prepared,
#'   sv_data = sv_data,
#'   test_var = "LBTEST",
#'   test = "CBC"
#' )
#' ```
#'
#' ## Data Processing Logic
#'
#' 1. Extract specified test dataset(s) (e.g. "LB") from data list
#' 2. Extract visit dataset (default "SV") from data list, keeping only:
#'    SUBJID, VISIT, VISITNUM, SVDAT
#' 3. Left join test dataset to visit dataset by SUBJID, VISIT, VISITNUM
#' 4. Create standardized column names:
#'    - TBNAME: Dataset name (mapped from original column or uses test_dataset)
#'    - TESTCAT: Test category (mapped from original category column)
#'    - TESTDE: Test name (mapped from original test column), e.g., "RBC Count"
#'    - TESTDAT: Test date (mapped from original date column)
#'    - TESTTIM: Test time (mapped from original time column)
#'    - TESTYN: Test performed flag (mapped from original flag column)
#'    - ORRES: Test result (mapped from original result column)
#' 5. Return dataset with original test columns and derived columns in order:
#'    SUBJID, VISIT, VISITNUM, TBNAME, TESTCAT, TESTDE, TESTYN, TESTDAT, TESTTIM, ORRES, other original columns
#' 6. For multiple datasets, row-bind the individual results and preserve the
#'    column order of the first result, appending columns unique to later results
#'
#' ## Multiple Datasets
#'
#' For multiple datasets, `test_dataset` may be named or unnamed. Named
#' per-dataset arguments are aligned with the names of `test_dataset`,
#' regardless of their order. Unnamed arguments of length one (including
#' `NULL`) are reused across datasets; unnamed arguments with one element per
#' dataset are aligned by position. `config_cat` and `filter_cond` use lists
#' when different values are needed for each dataset. A single `config` data
#' frame is shared by all datasets.
#'
#' The seven variable-mapping arguments (`test_date_var`, `test_time_var`,
#' `test_yn_var`, `test_result_var`, `test_cat_var`, `test_de_var`, and
#' `tb_name_var`) accept `NULL`, `NA`, or `""` to indicate that a variable is
#' not specified. The corresponding derived column is set to `NA` without a
#' missing-column warning. For `tb_name_var`, `TBNAME` falls back to the value
#' of `test_dataset` instead.
#'
#' A single `test_dataset` bypasses multi-dataset alignment and retains the
#' original calling conventions. In particular, an unnamed multi-element
#' `config_cat` vector selects multiple categories for that dataset.
#'
#' ## Notes
#'
#' - If a mapped column doesn't exist (e.g., test_yn_var), the derived column will be NA
#' - Left join is based on visit dataset, so records follow visit records
#' - SV dataset only keeps SUBJID, VISIT, VISITNUM, SVDAT; other columns excluded
#' - All original columns from test dataset are preserved
#' - Derived columns are placed first for easy viewing
#'
#' @param data List containing all clinical trial datasets
#' @param test_dataset Character vector, test dataset name(s) to extract (e.g. "LB").
#'   Values must be names of elements in `data`. Use a named vector to align
#'   per-dataset arguments by name, or an unnamed vector to align by position.
#' @param test_date_var Character string or vector, original test date variable (default: "LBDAT")
#' @param test_time_var Character string or vector, original test time variable (default: NULL).
#'   If NULL, NA or empty, TESTTIM column will be NA
#' @param test_yn_var Character string or vector, original test performed variable (default: "YN")
#' @param test_result_var Character string or vector, original test result variable (default: "ORRES")
#' @param test_cat_var Character string or vector, original test category variable (default: "LBCAT").
#'   If NULL, NA or empty, TESTCAT column will be NA
#' @param test_de_var Character string or vector, original test name variable (default: NULL).
#'   If NULL, NA or empty, TESTDE column will be NA. Used for specific test names
#' @param tb_name_var Character string or vector, original dataset name variable (default: NULL).
#'   If NULL, NA or empty, TBNAME column uses test_dataset value (e.g., "LB")
#' @param sv_dataset Character string, visit dataset name (default: "SV")
#' @param sv_visit_var Character string, visit name variable in visit dataset (default: "VISIT")
#' @param sv_visitnum_var Character string, visit number variable in visit dataset (default: "VISITNUM")
#' @param sv_date_var Character string, visit date variable in visit dataset (default: "SVDAT")
#' @param config Data frame, test-visit configuration (required, default: NULL).
#'   If NULL, the function will look for a variable named \code{testconfig} in the
#'   calling environment; if not found, an error is raised.
#'   Must be a data frame, typically created by \code{\link{read_testconfig_file}}
#'   which expands VISITNUM to one per row.
#'   Config must contain: TESTCAT (test category), VISITNUM (visit number, one per row).
#'   Generates expected visit-test combinations as skeleton,
#'   showing empty records (TESTDAT=NA) even when original data has no records.
#'   Use \code{\link{read_testconfig_file}} to read config from Excel/CSV files.
#'   The output of \code{\link{read_testwp_file}} is also accepted; its
#'   window-rule columns (wp_rule, ref, wp, type, wpvalue, wp_unit) are joined back to
#'   the result by TESTCAT + VISITNUM for downstream test-window checks.
#'   Randomization, first-dose and per-visit dosing dates / times
#'   (\code{rd_date}, \code{first_dose_date}, \code{first_dose_time},
#'   \code{cyc_dose_date}, \code{cyc_dose_time})
#'   are always attached from \code{data} via \code{\link{get_rand_date}},
#'   \code{\link{get_first_dose_date}} and \code{\link{get_cyc_dose_date}}
#'   (NA when the source datasets are absent; times NA when
#'   \code{ex_time_var} is NULL)
#' @param config_cat Character vector or list, test categories to filter from config (default: NULL).
#'   If NULL, uses all TESTCAT in config;
#'   If provided (e.g., c("CBC", "Chemistry")), only uses those TESTCAT records.
#'   For multiple datasets, use a named or unnamed list to specify categories
#'   separately, or an unnamed vector to reuse the same categories
#' @param filter_cond Character string or list, subject filter condition (default: NULL).
#'   For multiple datasets, use a named or unnamed list to specify conditions
#'   separately, or an unnamed string to reuse the same condition.
#'   Multiple conditions separated by semicolons (intersection/AND logic):
#'   - "ENROL|ENRYN=='Y'" - Filter enrolled subjects
#'   - "SUBJECT|SEX=='M'" - Filter males from SUBJECT dataset
#'   - "SUBJECT|AGE>=18" - Filter age >= 18 from SUBJECT
#'   - "ENROL|ENRYN=='Y';SUBJECT|SEX=='M'" - Enrolled males (intersection)
#'   If NULL, no subject filtering is applied
#' @param rd_datasets Character vector, randomization dataset names (default: "RAND")
#' @param rd_date_var Character vector, randomization date variable (default: "RANDDT")
#' @param ex_datasets Character vector, exposure dataset names (default: "EX")
#' @param ex_date_var Character vector, dosing date variable (default: "EXSTDAT")
#' @param ex_time_var Character vector, dosing time variable (default: NULL).
#'   If NULL or empty, \code{first_dose_time} and \code{cyc_dose_time} are NA
#'
#' @return Data frame with column order:
#'   \describe{
#'     \item{SUBJID}{Subject ID (from SV dataset)}
#'     \item{VISIT}{Visit name (from SV dataset)}
#'     \item{VISITNUM}{Visit number (from SV dataset)}
#'     \item{SVDAT}{Visit date (from SV dataset)}
#'     \item{TBNAME}{Dataset name (derived, mapped from tb_name_var or test_dataset)}
#'     \item{TESTCAT}{Test category (from config skeleton, always populated)}
#'     \item{TESTCAT_ORIG}{Original test category from test dataset. }
#'     \item{TESTDE}{Test name (derived, mapped from test_de_var)}
#'     \item{TESTYN}{Test performed flag (derived, mapped from test_yn_var)}
#'     \item{TESTDAT}{Test date (derived, mapped from test_date_var)}
#'     \item{TESTTIM}{Test time (derived, mapped from test_time_var)}
#'     \item{ORRES}{Test result (derived, mapped from test_result_var)}
#'     \item{rd_date}{Randomization date from \code{\link{get_rand_date}} (NA if unavailable)}
#'     \item{first_dose_date}{First dose date from \code{\link{get_first_dose_date}} (NA if unavailable)}
#'     \item{first_dose_time}{First dose time (NA if \code{ex_time_var} is NULL or unavailable)}
#'     \item{cyc_dose_date}{Per-visit dosing date from \code{\link{get_cyc_dose_date}} (NA if unavailable)}
#'     \item{cyc_dose_time}{Per-visit dosing time (NA if \code{ex_time_var} is NULL or unavailable)}
#'     \item{wp_rule, ref, wp, type, wpvalue, wp_unit}{Test-window rule columns, only
#'       present when config contains them (e.g. from \code{\link{read_testwp_file}})}
#'     \item{...}{All other original columns from test dataset}
#'   }
#'   Note: SV dataset only keeps SUBJID, VISIT, VISITNUM, SVDAT in output
#'
#' @examples
#' \dontrun{
#' # Read test config
#' testconfig <- read_testconfig_file("test_config.xlsx", visitcode = visitcode)
#'
#' # Prepare LB test data
#' lb_prepared <- prepare_test_data(
#'   data = data,
#'   test_dataset = "LB",
#'   test_date_var = "LBDAT",
#'   test_cat_var = "LBCAT",
#'   test_result_var = "ORRES",
#'   config = testconfig
#' )
#'
#' # Prepare EG test data with subject filter
#' eg_prepared <- prepare_test_data(
#'   data = data,
#'   test_dataset = "EG",
#'   test_date_var = "EGDAT",
#'   test_cat_var = "EGCAT",
#'   config = testconfig,
#'   filter_cond = "ENROL|ENRYN=='Y'"
#' )
#'
#' # Prepare multiple datasets and combine them by row
#' prepared_tests <- prepare_test_data(
#'   data = data,
#'   test_dataset = c(LB = "LB", VS = "VSLONG", EG = "EGLONG"),
#'   test_date_var = c(LB = "LBDAT", VS = "VSDAT", EG = "EGDAT"),
#'   test_time_var = c(LB = "LBTIM", VS = NA, EG = ""),
#'   test_yn_var = c(LB = "LBYN", VS = "VSYN", EG = "EGPERF"),
#'   test_result_var = c(
#'     LB = "LBORRES", VS = "VSORRES", EG = "EGORRES"
#'   ),
#'   test_cat_var = c(LB = "LBCAT", VS = "TNAME", EG = "TNAME"),
#'   test_de_var = c(LB = "LBTEST", VS = "VSTEST", EG = "EGTEST"),
#'   tb_name_var = NULL,
#'   config_cat = list(
#'     LB = c("CBC", "Chemistry"),
#'     VS = "Vital signs",
#'     EG = "12-lead ECG"
#'   ),
#'   filter_cond = "DSRAND|DSRANDYN=='Y'",
#'   config = testconfig
#' )
#'
#' # Unnamed single values are reused; unnamed equal-length arguments align
#' # by position. Named arguments are recommended to avoid positional mistakes.
#' prepared_tests <- prepare_test_data(
#'   data = data,
#'   test_dataset = c("LB", "VSLONG"),
#'   test_date_var = c("LBDAT", "VSDAT"),
#'   test_cat_var = c("LBCAT", "TNAME"),
#'   test_result_var = c("LBORRES", "VSORRES"),
#'   test_yn_var = c("LBYN", "VSYN"),
#'   test_de_var = c("LBTEST", "VSTEST"),
#'   config_cat = list(c("CBC", "Chemistry"), "Vital signs"),
#'   filter_cond = "DSRAND|DSRANDYN=='Y'",
#'   config = testconfig
#' )
#'
#' # Then check for missing tests
#' result <- check_missing_test(data = prepared_tests)
#' }
#'
#' @seealso
#' \code{\link{check_missing_test}} for checking missing tests
#' \code{\link{read_testconfig_file}} for reading test config files
#' \code{\link{read_testwp_file}} for reading test-window config files
#' \code{\link{generate_test_window_dates}} for deriving test windows
#' \code{\link{get_rand_date}} / \code{\link{get_cyc_dose_date}} for date extraction
#'
#' @family data preparation
#'
#' @importFrom dplyr left_join select mutate sym all_of bind_rows rename inner_join filter pull
#' @importFrom magrittr %>%
#' @export
#'
prepare_test_data <- function(data,
                              test_dataset,
                              test_date_var = getOption("pdchecker.test_date_var", "LBDAT"),
                              test_time_var = getOption("pdchecker.test_time_var", NULL),
                              test_yn_var = getOption("pdchecker.test_yn_var", "YN"),
                              test_result_var = getOption("pdchecker.test_result_var", "ORRES"),
                              test_cat_var = getOption("pdchecker.test_cat_var", "LBCAT"),
                              test_de_var = getOption("pdchecker.test_de_var", NULL),
                              tb_name_var = getOption("pdchecker.tb_name_var", NULL),
                              sv_dataset = getOption("pdchecker.sv_dataset", "SV"),
                              sv_visit_var = getOption("pdchecker.sv_visit_var", "VISIT"),
                              sv_visitnum_var = getOption("pdchecker.sv_visitnum_var", "VISITNUM"),
                              sv_date_var = getOption("pdchecker.sv_date_var", "SVDAT"),
                              config = NULL,
                              config_cat = NULL,
                              filter_cond = NULL,
                              rd_datasets = getOption("pdchecker.rd_datasets", "RAND"),
                              rd_date_var = getOption("pdchecker.rd_date_var", "RANDDT"),
                              ex_datasets = getOption("pdchecker.ex_datasets", "EX"),
                              ex_date_var = getOption("pdchecker.ex_date_var", "EXSTDAT"),
                              ex_time_var = getOption("pdchecker.ex_time_var", NULL)) {
  # ============================================================================
  # Parameter validation
  # ============================================================================

  if (!is.list(data)) {
    stop("'data' must be a list")
  }

  if (missing(test_dataset) || is.null(test_dataset)) {
    stop("'test_dataset' parameter is required")
  }

  # Single dataset: pass through unchanged for full backward compatibility
  if (length(test_dataset) == 1) {
    return(prepare_single_test_data(
      data, test_dataset,
      test_date_var = test_date_var, test_time_var = test_time_var,
      test_yn_var = test_yn_var, test_result_var = test_result_var,
      test_cat_var = test_cat_var, test_de_var = test_de_var,
      tb_name_var = tb_name_var,
      sv_dataset = sv_dataset, sv_visit_var = sv_visit_var,
      sv_visitnum_var = sv_visitnum_var, sv_date_var = sv_date_var,
      config = config, config_cat = config_cat, filter_cond = filter_cond,
      rd_datasets = rd_datasets, rd_date_var = rd_date_var,
      ex_datasets = ex_datasets, ex_date_var = ex_date_var, ex_time_var = ex_time_var
    ))
  }

  # ============================================================================
  # Multi-dataset path
  # ============================================================================

  ds_names <- names(test_dataset)
  if (!is.null(ds_names)) {
    if (any(ds_names == "") || anyDuplicated(ds_names)) {
      stop("'test_dataset' names must be unique and non-empty")
    }
  }
  test_dataset <- as.character(test_dataset)
  n_ds <- length(test_dataset)

  missing_ds <- setdiff(test_dataset, names(data))
  if (length(missing_ds) > 0) {
    stop("Test dataset(s) not found in data: ", paste(missing_ds, collapse = ", "))
  }
  if (!sv_dataset %in% names(data)) {
    stop(paste0("Visit dataset not found in data: ", sv_dataset))
  }

  test_date_var <- align_arg(test_date_var, ds_names, n_ds, "test_date_var")
  test_time_var <- align_arg(test_time_var, ds_names, n_ds, "test_time_var")
  test_yn_var <- align_arg(test_yn_var, ds_names, n_ds, "test_yn_var")
  test_result_var <- align_arg(test_result_var, ds_names, n_ds, "test_result_var")
  test_cat_var <- align_arg(test_cat_var, ds_names, n_ds, "test_cat_var")
  test_de_var <- align_arg(test_de_var, ds_names, n_ds, "test_de_var")
  tb_name_var <- align_arg(tb_name_var, ds_names, n_ds, "tb_name_var")
  config_cat <- align_arg(config_cat, ds_names, n_ds, "config_cat", list_mode = TRUE)
  filter_cond <- align_arg(filter_cond, ds_names, n_ds, "filter_cond", list_mode = TRUE)

  results <- lapply(seq_len(n_ds), function(i) {
    prepare_single_test_data(
      data, test_dataset[i],
      test_date_var = test_date_var[[i]],
      test_time_var = test_time_var[[i]],
      test_yn_var = test_yn_var[[i]],
      test_result_var = test_result_var[[i]],
      test_cat_var = test_cat_var[[i]],
      test_de_var = test_de_var[[i]],
      tb_name_var = tb_name_var[[i]],
      sv_dataset = sv_dataset, sv_visit_var = sv_visit_var,
      sv_visitnum_var = sv_visitnum_var, sv_date_var = sv_date_var,
      config = config, config_cat = config_cat[[i]], filter_cond = filter_cond[[i]],
      rd_datasets = rd_datasets, rd_date_var = rd_date_var,
      ex_datasets = ex_datasets, ex_date_var = ex_date_var, ex_time_var = ex_time_var
    )
  })

  combined <- bind_rows(results)
  combined <- align_columns(combined, results[[1]])
  return(combined)
}

# is_blank -------------------------------------------------------------------
# Treat NULL, NA, or a single empty string as "not specified".
# Used by prepare_single_test_data so that a per-dataset character argument
# (e.g. test_time_var = c(LB="LBTIM", VS=NA, EG="EG2TIM", PE1="")) means
# "this dataset does not need that variable" -> derived column set to NA,
# without a spurious "column not found" warning.
is_blank <- function(x) {
  is.null(x) || (length(x) == 1 && (is.na(x) || x == ""))
}

# align_arg ------------------------------------------------------------------
align_arg <- function(x, ds_names, n_ds, arg_name, list_mode = FALSE) {
  if (is.null(x)) {
    return(rep(list(NULL), n_ds))
  }

  x_names <- names(x)
  has_names <- !is.null(x_names) && !all(x_names == "")

  if (has_names) {
    if (is.null(ds_names)) {
      stop(
        "'", arg_name, "' has names but 'test_dataset' is unnamed. ",
        "Either name 'test_dataset' or do not name '", arg_name, "'."
      )
    }
    missing_in_x <- setdiff(ds_names, x_names)
    extra_in_x <- setdiff(x_names, ds_names)
    if (length(missing_in_x) > 0 || length(extra_in_x) > 0) {
      msg <- paste0(
        "'", arg_name, "' names do not match 'test_dataset' names."
      )
      if (length(missing_in_x) > 0) {
        msg <- paste0(msg, " Missing: ", paste(missing_in_x, collapse = ", "), ".")
      }
      if (length(extra_in_x) > 0) {
        msg <- paste0(msg, " Extra: ", paste(extra_in_x, collapse = ", "), ".")
      }
      stop(msg)
    }
    if (list_mode) {
      return(x[ds_names])
    }
    out <- as.list(x[ds_names])
    names(out) <- NULL
    return(out)
  }

  # No names
  if (length(x) == 1) {
    return(rep(list(x), n_ds))
  }
  if (length(x) == n_ds) {
    if (list_mode) {
      return(as.list(x))
    }
    return(as.list(x))
  }

  stop(
    "'", arg_name, "' length is invalid. Expected length 1 or ", n_ds,
    " (number of test datasets), got ", length(x), "."
  )
}

# align_columns --------------------------------------------------------------
align_columns <- function(df, template) {
  template_cols <- names(template)
  df_cols <- names(df)
  first_cols <- intersect(template_cols, df_cols)
  extra_cols <- setdiff(df_cols, template_cols)
  df <- df[, c(first_cols, extra_cols), drop = FALSE]
  return(df)
}

# prepare_single_test_data ---------------------------------------------------
prepare_single_test_data <- function(data,
                                     test_dataset,
                                     test_date_var = getOption("pdchecker.test_date_var", "LBDAT"),
                                     test_time_var = getOption("pdchecker.test_time_var", NULL),
                                     test_yn_var = getOption("pdchecker.test_yn_var", "YN"),
                                     test_result_var = getOption("pdchecker.test_result_var", "ORRES"),
                                     test_cat_var = getOption("pdchecker.test_cat_var", "LBCAT"),
                                     test_de_var = getOption("pdchecker.test_de_var", NULL),
                                     tb_name_var = getOption("pdchecker.tb_name_var", NULL),
                                     sv_dataset = getOption("pdchecker.sv_dataset", "SV"),
                                     sv_visit_var = getOption("pdchecker.sv_visit_var", "VISIT"),
                                     sv_visitnum_var = getOption("pdchecker.sv_visitnum_var", "VISITNUM"),
                                     sv_date_var = getOption("pdchecker.sv_date_var", "SVDAT"),
                                     config = NULL,
                                     config_cat = NULL,
                                     filter_cond = NULL,
                                     rd_datasets = getOption("pdchecker.rd_datasets", "RAND"),
                                     rd_date_var = getOption("pdchecker.rd_date_var", "RANDDT"),
                                     ex_datasets = getOption("pdchecker.ex_datasets", "EX"),
                                     ex_date_var = getOption("pdchecker.ex_date_var", "EXSTDAT"),
                                     ex_time_var = getOption("pdchecker.ex_time_var", NULL)) {
  # ============================================================================
  # Parameter validation
  # ============================================================================

  if (!test_dataset %in% names(data)) {
    stop(paste0("Test dataset not found in data: ", test_dataset))
  }

  if (!sv_dataset %in% names(data)) {
    stop(paste0("Visit dataset not found in data: ", sv_dataset))
  }

  # ============================================================================
  # Get base datasets
  # ============================================================================

  test_data <- data[[test_dataset]]
  sv_data <- data[[sv_dataset]]

  # ============================================================================
  # Process filter conditions
  # ============================================================================

  final_subjids <- NULL
  if (!is.null(filter_cond) && filter_cond != "") {
    final_subjids <- subj_filter(data, filter_cond)
  }

  # ============================================================================
  # Validate dataset columns
  # ============================================================================

  sv_required_cols <- c("SUBJID", sv_visit_var, sv_visitnum_var, sv_date_var)
  sv_missing_cols <- setdiff(sv_required_cols, names(sv_data))
  if (length(sv_missing_cols) > 0) {
    stop(paste0(
      "Visit dataset '", sv_dataset, "' is missing required columns: ",
      paste(sv_missing_cols, collapse = ", ")
    ))
  }

  test_required_cols <- c("SUBJID", sv_visit_var, sv_visitnum_var)
  test_missing_cols <- setdiff(test_required_cols, names(test_data))
  if (length(test_missing_cols) > 0) {
    stop(paste0(
      "Test dataset '", test_dataset, "' is missing required columns: ",
      paste(test_missing_cols, collapse = ", ")
    ))
  }

  # ============================================================================
  # Prepare visit data
  # ============================================================================

  sv_data_subset <- sv_data %>%
    select(
      SUBJID = SUBJID,
      VISIT = !!sym(sv_visit_var),
      VISITNUM = !!sym(sv_visitnum_var),
      SVDAT = !!sym(sv_date_var)
    ) %>%
    mutate(VISITNUM = as.character(VISITNUM)) %>%
    filter(!is_sas_na(SVDAT))

  # Apply subject filter
  if (!is.null(final_subjids) && length(final_subjids) > 0) {
    sv_data_subset <- sv_data_subset %>%
      filter(SUBJID %in% final_subjids)

    if (nrow(sv_data_subset) == 0) {
      warning("Visit dataset is empty after subject filtering")
    }
  }

  # ============================================================================
  # Process config and merge data
  # ============================================================================

  # Try to get config from caller's environment if NULL
  if (is.null(config)) {
    if (exists("testconfig", envir = parent.frame(), inherits = TRUE)) {
      config <- get("testconfig", envir = parent.frame(), inherits = TRUE)
    } else {
      stop(
        "'config' is required. Use read_testconfig_file() to create testconfig, ",
        "or pass it explicitly via the config parameter."
      )
    }
  }

  # Validate config type
  if (!is.data.frame(config)) {
    stop("'config' must be a data frame. Use read_testconfig_file() to read from Excel/CSV files.")
  }

  # Validate config columns
  if (!"TESTCAT" %in% names(config) || !"VISITNUM" %in% names(config)) {
    stop("Config must contain TESTCAT and VISITNUM columns")
  }

  # Ensure VISITNUM is character
  config_expanded <- config
  config_expanded$VISITNUM <- as.character(config_expanded$VISITNUM)

  # Filter by config_cat
  if (!is.null(config_cat) && length(config_cat) > 0) {
    config_expanded <- config_expanded %>%
      filter(TESTCAT %in% config_cat)

    if (nrow(config_expanded) == 0) {
      warning("No matching TESTCAT found after filtering by config_cat")
    }
  }

  # Generate skeleton
  # Remove VISIT from config if exists (VISIT should come from sv_data_subset)
  if ("VISIT" %in% names(config_expanded)) {
    config_for_join <- config_expanded %>%
      select(-VISIT)
  } else {
    config_for_join <- config_expanded
  }

  skeleton <- sv_data_subset %>%
    inner_join(config_for_join, by = "VISITNUM") %>%
    select(SUBJID, VISIT, VISITNUM, SVDAT, TESTCAT)

  # Standardize test data columns
  test_data_standard <- test_data %>%
    rename(
      VISIT = !!sym(sv_visit_var),
      VISITNUM = !!sym(sv_visitnum_var)
    ) %>%
    mutate(VISITNUM = as.character(VISITNUM))

  # Handle test_cat_var
  if (!is_blank(test_cat_var) && test_cat_var %in% names(test_data_standard)) {
    test_data_standard$TESTCAT_orig <- test_data_standard[[test_cat_var]]
  } else {
    if (!is_blank(test_cat_var) && !test_cat_var %in% names(test_data_standard)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_cat_var, ", TESTCAT will be set to NA")
      )
    }
    test_data_standard$TESTCAT_orig <- NA_character_
  }

  # Keep a copy of TESTCAT_orig before join (NA after join indicates skeleton-only row)
  test_data_standard$TESTCAT_ORIG <- test_data_standard$TESTCAT_orig

  # Merge with skeleton
  merged_data <- skeleton %>%
    left_join(
      test_data_standard,
      by = c("SUBJID", "VISIT", "VISITNUM", "TESTCAT" = "TESTCAT_orig")
    )

  # ============================================================================
  # Create derived columns
  # ============================================================================

  # TBNAME
  if (!is_blank(tb_name_var) && tb_name_var %in% names(merged_data)) {
    merged_data$TBNAME <- merged_data[[tb_name_var]]
  } else {
    merged_data$TBNAME <- test_dataset
  }

  # TESTCAT already exists from skeleton (via config), no additional handling needed

  # TESTDE
  if (!is_blank(test_de_var) && test_de_var %in% names(merged_data)) {
    merged_data$TESTDE <- as.character(merged_data[[test_de_var]])
  } else {
    if (!is_blank(test_de_var) && !test_de_var %in% names(merged_data)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_de_var, ", TESTDE will be set to NA")
      )
    }
    merged_data$TESTDE <- NA_character_
  }

  # TESTYN
  if (!is_blank(test_yn_var) && test_yn_var %in% names(merged_data)) {
    merged_data$TESTYN <- as.character(merged_data[[test_yn_var]])
  } else {
    if (!is_blank(test_yn_var) && !test_yn_var %in% names(merged_data)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_yn_var, ", TESTYN will be set to NA")
      )
    }
    merged_data$TESTYN <- NA_character_
  }

  # TESTDAT
  if (!is_blank(test_date_var) && test_date_var %in% names(merged_data)) {
    merged_data$TESTDAT <- merged_data[[test_date_var]]
  } else {
    if (!is_blank(test_date_var) && !test_date_var %in% names(merged_data)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_date_var, ", TESTDAT will be set to NA")
      )
    }
    merged_data$TESTDAT <- NA
  }

  # TESTTIM
  if (!is_blank(test_time_var) && test_time_var %in% names(merged_data)) {
    merged_data$TESTTIM <- as.character(merged_data[[test_time_var]])
  } else {
    if (!is_blank(test_time_var) && !test_time_var %in% names(merged_data)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_time_var, ", TESTTIM will be set to NA")
      )
    }
    merged_data$TESTTIM <- NA_character_
  }

  # ORRES
  if (!is_blank(test_result_var) && test_result_var %in% names(merged_data)) {
    if (test_result_var != "ORRES") {
      merged_data$ORRES <- as.character(merged_data[[test_result_var]])
    } else {
      merged_data$ORRES <- as.character(merged_data$ORRES)
    }
  } else {
    if (!is_blank(test_result_var) && !test_result_var %in% names(merged_data)) {
      warning(
        paste0("Column not found in test dataset '", test_dataset, "': ", test_result_var, ", ORRES will be set to NA")
      )
    }
    merged_data$ORRES <- NA_character_
  }

  # ============================================================================
  # Carry test-window columns from config (e.g. read_testwp_file output)
  # ============================================================================

  # If config comes from read_testwp_file(), it carries window-rule columns.
  # Join them back by TESTCAT + VISITNUM so downstream window checks can use
  # them. Plain testconfig files have none of these columns, so nothing changes.
  window_cols <- intersect(
    c("wp_rule", "ref", "wp", "type", "wpvalue", "wp_unit"),
    names(config_expanded)
  )
  conflict_cols <- intersect(window_cols, names(merged_data))
  if (length(conflict_cols) > 0) {
    warning(
      "Config window column(s) already exist in test data and were not added: ",
      paste(conflict_cols, collapse = ", ")
    )
    window_cols <- setdiff(window_cols, conflict_cols)
  }
  if (length(window_cols) > 0) {
    window_info <- config_expanded %>%
      select(TESTCAT, VISITNUM, all_of(window_cols)) %>%
      dplyr::distinct(TESTCAT, VISITNUM, .keep_all = TRUE)

    merged_data <- merged_data %>%
      left_join(window_info, by = c("TESTCAT", "VISITNUM"))
  }

  # ============================================================================
  # Attach RD / EX dates from data list
  # ============================================================================

  # Always add rd_date, first_dose_date/time and cyc_dose_date/time
  # (NA when source datasets are absent; times NA when ex_time_var is NULL)
  # so generate_test_window_dates() can use them as RD/FD/EX anchors.
  rd_dates <- get_rand_date(
    data,
    rd_datasets = rd_datasets,
    rd_date_var = rd_date_var
  )
  merged_data <- merged_data %>%
    left_join(rd_dates, by = "SUBJID")

  first_dose_dates <- get_first_dose_date(
    data,
    ex_datasets = ex_datasets,
    ex_date_var = ex_date_var,
    ex_time_var = ex_time_var
  )
  merged_data <- merged_data %>%
    left_join(first_dose_dates, by = "SUBJID")

  cyc_dose_dates <- get_cyc_dose_date(
    data,
    ex_datasets = ex_datasets,
    ex_date_var = ex_date_var,
    ex_time_var = ex_time_var,
    visitnum_var = sv_visitnum_var
  )
  merged_data <- merged_data %>%
    left_join(cyc_dose_dates, by = c("SUBJID", "VISITNUM"))

  # ============================================================================
  # Finalize output
  # ============================================================================

  # Fill NA values in TBNAME
  if (any(!is.na(merged_data$TBNAME))) {
    fill_value <- merged_data$TBNAME[!is.na(merged_data$TBNAME)][1]
  } else {
    fill_value <- test_dataset
  }
  merged_data$TBNAME <- ifelse(is.na(merged_data$TBNAME), fill_value, merged_data$TBNAME)

  # Reorder columns
  key_cols <- c("SUBJID", "VISIT", "VISITNUM", "SVDAT")
  derived_cols <- c("TBNAME", "TESTCAT", "TESTCAT_ORIG", "TESTDE", "TESTYN", "TESTDAT", "TESTTIM", "ORRES")
  date_cols <- c(
    "rd_date",
    "first_dose_date", "first_dose_time",
    "cyc_dose_date", "cyc_dose_time"
  )
  other_cols <- setdiff(
    names(merged_data),
    c(key_cols, derived_cols, date_cols, window_cols)
  )

  result <- merged_data %>%
    mutate(VISITNUM = as.numeric(VISITNUM)) %>%
    select(
      all_of(key_cols), all_of(derived_cols),
      all_of(date_cols), all_of(window_cols), all_of(other_cols)
    )

  return(result)
}
