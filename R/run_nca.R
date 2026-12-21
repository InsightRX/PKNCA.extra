#' Run a non-compartmental analysis
#' 
#' This function runs an NCA on a pre-parsed dataset. The NCA will be performed
#' using the PKNCA package. The NCA output object will be saved to an
#' rds file if `path` is specified.
#' 
#' There are four possible types of input datasets that can be used to run the
#' NCA:
#' 
#' 1. Using a separate data.frame for PK data (`data`) and dose data
#' (`dose_data`), with each PK or dosing event a row in the respective datasedt. 
#' Can be used for both single and multi-dose data.
#' 
#' 2. Using a single data.frame for PK and dose data (`data`), with event type 
#' separated using an evid column (specified in `dictionary`). PK data rows 
#' should be set to `evid=0`, and doses to `evid=1`. This is essentially a 
#' NONMEM-style dataset. Rows with other `evid` values will be ignored.
#' Can be used for both single and multi-dose data, the dosing occasions will
#' be determined from the dosing events. If an `evid` column is present in 
#' `data`, it will not attempt to use approach 3.
#' 
#' 3. Using a single data.frame (`data`) with PK data as rows, and a column for 
#' dose (with colum name specified in `dictionary`). A `dose_data` data.frame 
#' will be constructed from the dose column. Can only be used for single-dose 
#' data, unless `groups` are used to separate the dosing occasions. 
#' 
#' 4. Using a single data.frame (`data`) with PK data as rows, but no dosing 
#' info in the data. NCA can still compute AUC and Cmax etc, but parameters that
#' require the dose such as CL, V, etc will be returned as NA. Can only be used
#' for single dose, unless `groups` are used to separate the dosing occasions.
#' 
#' @param data dataset in pre-parse format, preferrably created using
#' `create_nca_data()`. Can also be a NONMEM-style dataset with EVID=0|1 column
#' indicating PK an dosing data.
#' @param dose_data optional, a data.frame with all dosing info. Useful for 
#' multi-dose NCAs. Alternative to specifying a NONMEM-style datasett to `data`.
#' @param path path to file to store output object from PKNCA as RDS (optional)
#' @param groups optional grouping variable, e.g. `ACTARM`.
#' @param check_grouping check whether the grouping specified in `groups` is 
#' likely to be correct for NCA, and is not creating groups that are too small
#' for NCA to be able to calculate half-life and other parameters. 
#' See `check_nca_grouping()` for details.
#' @param intervals specify time intervals for NCA calculations. The passed argument
#' should be a data.frame, with at least the `start` and `end` time for each
#' row that specifies the interval. `Inf` is allowed to specify the end of the
#' interval. Example:
#' ```
#' intervals = bind_rows(
#'    c(start = 0, end = 24), 
#'    c(start = 120, end = Inf)
#' )
#' ```
#' The `run_nca()` function will compute all parameters that are specified in
#' `settings()` or in the default settings.
#' An `impute` column can be added to specify PKNCA imputation methods for
#' the concentration at the interval start, which overrides the default
#' imputation (see *Imputation* below).
#' @param partial_auc a data.frame containing at least the `start` and `end`
#' time for each row that specifies the start- and endtime for the partial AUC
#' calculation. The partial AUC is computed as PKNCA's `aucint.last.dose`
#' (`aucint.last` when no dose data is available), which interpolates the
#' concentration to the `start` and `end` of the interval. Any other parameters
#' specified in the data.frame as column will also be calculated, e.g.
#' `cmax=TRUE`. Currently, only a single row can be supplied as argument.
#' For multi-dose data, PKNCA selects the intervals from the dosing schedule
#' and the partial AUC is not computed (with a warning); use `groups` to
#' analyze each dosing occasion separately.
#' @param add_auctau compute AUCtau whenever relevant? TRUE (default) / FALSE. 
#' For multi-dose PK data, this will add the parameter `auc_tau` to the NCA 
#' output data as the AUC for each interval with a finite end. If a
#' concentration was measured exactly at the end of the interval, this is the
#' AUClast for the interval. Otherwise (e.g. when the sample at the end of the
#' interval was drawn late), it is PKNCA's `aucint.last.dose` (`aucint.last`
#' without dose data), which interpolates the concentration to the end of the
#' interval. See the *AUCtau and partial AUC* section for limitations.
#' @param include_cols Optional. Character vector of column names in `data` that
#' should be merged in with NCA results (including only a single value for each
#' row). Merge will happen by subject ID, any supplied groupings, and 
#' `nca_start` time.
#' @param specification use specific options for the NCA and for mapping of
#' input / output data.
#' @param blq optional, string to match in concentration data, e.g. "<" or 
#' "BLQ>. If `conc` column in the data is `character` class, then if `blq` is
#' not NULL, it will detect any values that match this string and set those 
#' values to zero. If NULL, or `conc` data is numeric, the data will be used 
#' as-is.
#' @param dictionary abridged data dictionary for the input dataset, specified
#' as list object. Requires at least entries for `subject_id`, `time`, `conc`, 
#' `dose`. Optional entries are: `visit`, `route`, `duration`, `time_nominal`
#' and `lloq`. `time_nominal` should be a column in the PK data with the
#' nominal (planned) sampling times (if also present in the dose data, it is
#' used as the nominal dose time) and `lloq` a column with the lower limit of
#' quantification, both are used for the checks (see `checks`). `route`
#' should be a column in the dose data with the route of administration (e.g.
#' "IV", "intravenous", "oral"); intravenous routes are mapped to PKNCA's
#' "intravascular", all others to "extravascular". `duration` should be a
#' column with the dose duration (0 for bolus). Doses with an intravascular
#' route and zero duration are treated as IV bolus (see *Imputation* below).
#' If required entries are specified only partially, then default values 
#' (i.e. CDISC) nomenclature will be imputed for missing identifiers.
#' @param settings list of settings for NCA. Provided setting names can either
#' be settings recognized directly by `pknca`, or settings that are included in
#' the map provided by `nca_settings_map()` (which are then mapped to `pknca`
#' setting names). In addition to standard PKNCA settings, the following
#' settings are handled internally and not passed to PKNCA:
#'
#' - `min.hl.time` (or `minHalfLifeTime`): minimum time required for a data
#'   point to be eligible for the lambda-z (terminal slope) calculation. Any
#'   data points with time < this value are excluded from the lambda-z fit
#'   (but remain in the analysis for other parameters such as Cmax and AUClast).
#'   This is implemented by setting `exclude_lambda_z` flags internally.
#' @param sequence_from optional. Argument should specify the column name 
#' that indicates the treatment e.g. for food-effect cross-over trials. It
#' will then add sequence group and sequence description columns to the 
#' output data.
#' @param post named list of lists, indicating which hard-coded
#' post-processing steps to include, and options for each step. 
#' Possible post-processing steps include:
#' 
#' - `accumulation`: if NCA calculated for multiple non-overlapping intervals,
#' will add accumulation ratios for the parameters listed in the `parameters` 
#' argument to the NCA output table for each interval.
#' 
#' Other options may be added in future. Default is:
#' `list("accumulation" = list("parameters" = c("auclast", "cmax")))`.
#' 
#' @param exclude_points list of points to exclude for entire NCA analysis, 
#' based on name(s) in the list that should match column name in the input 
#' dataset. 
#' E.g. `list("sample_id" = c("12345", "23456"))`. This could similarly be used
#' to exclude entire subjects, e.g. `list("subject_id = c("103, "105")`
#' @param exclude_lambda_z list of points to exclude but exclusions are only
#' for the calculation of lambda-z and downstream parameters (halflife, CL, V,
#' AUCinf etc) but not summarization parameters like Cmax, Tmax, etc.
#' List with similar structure as `exclude_points`.
#' @param include_lambda_z list of points to include for the calculation of
#' lambda-z and downstream parameters (halflife, CL, V, AUCinf etc) but not
#' summarization parameters like Cmax, Tmax, etc.
#' List with similar structure as `exclude_points`.
#' Please note that for any subject and interval where
#' `include_lambda_z` are specified, PKNCA will not run the automated
#' curve-stripping procedure and the `exclude_lambda_z` argument (if specified)
#' will be ignored for that subject and AUC interval.
#' @param units optional units specification, passed to `PKNCA::PKNCAdata()`.
#' Either a named list with elements `concu`, `timeu`, `doseu`, and/or
#' `amountu`, which are forwarded to `PKNCA::pknca_units_table()` internally;
#' or a pre-built data frame from `PKNCA::pknca_units_table()`. When provided,
#' a `units` attribute containing a per-parameter units table is attached to
#' the returned data frame.
#'
#' To automatically simplify derived units (e.g. V in `L`, CL in `L/h`),
#' include `concu_pref` and/or `doseu_pref` in the list — these are forwarded
#' to `PKNCA::pknca_units_table()` and use the `units` R package to compute
#' conversion factors automatically. For example:
#' ```r
#' units = list(
#'   concu = "ng/mL", timeu = "h", doseu = "mg",
#'   concu_pref = "mg/L"   # makes V = mg/(mg/L) = L, CL = L/h
#' )
#' ```
#' @param conversions optional manual unit conversion table — a data.frame with
#' columns `PPORRESU` (original unit), `PPSTRESU` (preferred unit), and
#' `conversion_factor` (multiply PPORRESU value to obtain PPSTRESU value), as
#' accepted by `PKNCA::pknca_units_table(conversions = ...)`. This is an
#' alternative to `concu_pref`/`doseu_pref` that does not require the `units`
#' R package. Only used when `units` is a named list (not a pre-built
#' data.frame). See the *Unit strings and conversions* section for format
#' details.
#' @param exclude_subjects optional, vector of subjects to exclude from NCA
#' @param no_dots if `TRUE` (default) will replace any dots in parameter names
#' (e.g. `aucinf.obs`) with underscores (`aucinf_obs`).
#' @param format output as table in wide or long format.
#' @param verbose verbose output?
#' @param ... parameters passed to `PKNCA::pk.nca()`` function.
#' @param checks perform quality checks on the NCA results? Either `FALSE`
#' (default), `TRUE` to perform all checks, or a character vector with the
#' names of the checks to perform. The output from `check_nca()` is attached
#' to the results as attribute `checks`. Checks that compare actual to nominal
#' sampling times require `time_nominal` to be specified in `dictionary`. Note
#' that the leave-one-out check re-runs the NCA with each data point removed
#' in turn, which takes roughly the time of the NCA itself multiplied by the
#' number of data points per profile. Needs to be specified by name.
#'
#' @section Imputation:
#'
#' Unless an `impute` column is specified in `intervals`, the concentration at
#' the start of each NCA interval is handled as follows:
#'
#' - An observed concentration at the interval start (e.g. a pre-dose trough
#'   at the start of a dosing interval, or an observed C0) is always used and
#'   never overwritten.
#' - Otherwise, for IV bolus doses, C0 is back-extrapolated using log-linear
#'   regression of the first two concentrations after the dose.
#' - Otherwise, the last pre-dose concentration is used if it was taken
#'   within 5% of the interval length before the interval start.
#' - Otherwise, a concentration of 0 is imputed.
#'
#' See `PKNCA_impute_method_start_obs_predose_conc0()` and
#' `PKNCA_impute_method_start_obs_c0_logslope()`.
#'
#' @section AUCtau and partial AUC:
#'
#' `auclast` only integrates up to the last sample at or before the end of an
#' interval, so it is biased low when the sample at the end of the interval
#' was drawn late. Partial AUC and AUCtau therefore use PKNCA's
#' `aucint.last.dose` when needed (see `partial_auc` and `add_auctau`). Known
#' limitations, following PKNCA's behavior:
#'
#' - When there is no sample to interpolate the end of the interval from (the
#'   end is after the last measurable sample, or at the time of a next dose
#'   without a sample at that time), PKNCA extrapolates the concentration at
#'   the end as zero, so the AUC is still underestimated.
#' - `aucint.*` does not use the start-of-interval imputation (see
#'   *Imputation*), e.g. C0 back-extrapolation for an IV bolus.
#' - For multi-dose data, PKNCA only selects an interval between two doses
#'   when concentrations were measured exactly at both dose times, and the
#'   interval after the last dose when a concentration was measured exactly
#'   at the last dose time + tau. If no interval
#'   can be selected for any subject, `run_nca()` stops with an error. Partial
#'   AUC is not computed for multi-dose data.
#'
#' @section Unit strings and conversions:
#'
#' **Unit string format**
#'
#' The `concu`, `timeu`, `doseu`, and `amountu` fields in the `units` list are
#' free-form label strings. PKNCA passes them through as-is to build composite
#' unit labels for each NCA parameter (e.g. AUC = `timeu*concu`, V =
#' `doseu/(concu)`, CL = `doseu/(timeu*concu)`). There is no built-in
#' validation or normalisation, so:
#'
#' - **Use consistent, conventional abbreviations** throughout: `"mg"` not
#'   `"MG"` or `"milligram"`, `"h"` not `"hr"` or `"hours"`, `"ng/mL"` not
#'   `"ng*mL-1"`.
#' - **Case is significant**: `"mg"` and `"MG"` produce different PPORRESU
#'   strings, which matter when matching entries in `conversions`.
#' - **Concentration units** should be written as `"<mass>/<volume>"`, e.g.
#'   `"ng/mL"`, `"ug/mL"`, `"mg/L"`, `"nmol/L"`.
#' - **Dose units** may include a body-weight denominator, e.g. `"mg/kg"`.
#'
#' **Using `conversions` (no `units` package required)**
#'
#' The `conversions` data.frame maps a raw PPORRESU string to a preferred
#' display unit with a numeric conversion factor:
#'
#' | Column | Description |
#' |---|---|
#' | `PPORRESU` | Exact PPORRESU string as produced by PKNCA (case-sensitive) |
#' | `PPSTRESU` | Preferred output unit label |
#' | `conversion_factor` | Multiply the raw value by this to get the preferred value |
#'
#' PPORRESU strings for common NCA parameters follow these patterns (where the
#' unit variables are exactly the strings you passed in `units`):
#'
#' | Parameter type | PPORRESU pattern | Example |
#' |---|---|---|
#' | Concentration (Cmax, Ctrough) | `concu` | `"ng/mL"` |
#' | Time (t½, Tmax) | `timeu` | `"h"` |
#' | AUC | `timeu*concu` | `"h*ng/mL"` |
#' | AUMC | `timeu^2*concu` | `"h^2*ng/mL"` |
#' | Volume (Vz, Vss) | `doseu/(concu)` | `"mg/(ng/mL)"` |
#' | Clearance (CL) | `doseu/(timeu*concu)` | `"mg/(h*ng/mL)"` |
#'
#' Example — converting V and CL to L / L/h for `concu = "ng/mL"`,
#' `doseu = "mg"`, `timeu = "h"` (conversion factor = 1000 because
#' 1 mg/(ng/mL) = 1000 L):
#' ```r
#' run_nca(data,
#'   units = list(concu = "ng/mL", timeu = "h", doseu = "mg"),
#'   conversions = data.frame(
#'     PPORRESU          = c("mg/(ng/mL)",   "mg/(h*ng/mL)"),
#'     PPSTRESU          = c("L",            "L/h"),
#'     conversion_factor = c(1000,           1000)
#'   )
#' )
#' ```
#'
#' **Using `concu_pref` / `doseu_pref` (requires the `units` R package)**
#'
#' As an alternative, PKNCA can derive conversion factors automatically via the
#' `units` package. Pass `concu_pref` (and/or `doseu_pref`, `timeu_pref`,
#' `amountu_pref`) inside the `units` list. Unit strings for `_pref` fields
#' must be recognised by the `units` package (standard SI abbreviations).
#'
#' The preferred concentration unit controls the derived units. To obtain V in
#' L and CL in L/h, choose a `concu_pref` whose mass unit matches `doseu`:
#' ```r
#' # concu = "ng/mL", doseu = "mg" -> set concu_pref = "mg/L"
#' # V = mg / (mg/L) = L, CL = mg / (h * mg/L) = L/h
#' run_nca(data,
#'   units = list(concu = "ng/mL", timeu = "h", doseu = "mg",
#'                concu_pref = "mg/L")
#' )
#' ```
#'
#' @returns NULL
#' @export
#' 
#' @examples
#' \dontrun{
#' run_nca(
#'   data = data,
#'   path = "./outputs/nca.rds"
#' )
#' }
run_nca <- function(
  data,
  dose_data = NULL,
  specification = "default",
  dictionary = NULL,
  settings = NULL,
  blq = "<",
  groups = NULL,
  include_cols = NULL,
  intervals = data.frame(start = 0, end = Inf),
  partial_auc = NULL,
  exclude_points = NULL,
  exclude_subjects = NULL,
  exclude_lambda_z = NULL,
  include_lambda_z = NULL,
  units = NULL,
  conversions = NULL,
  sequence_from = NULL,
  add_auctau = TRUE,
  post = list(
    "accumulation" = list(
      "parameters" = c(
        "auctau",
        "cmax"
      )
    )
  ),
  format = c("wide", "long"),
  no_dots = TRUE,
  path = NULL,
  check_grouping = FALSE,
  verbose = FALSE,
  ...,
  checks = FALSE
) {

  ## arguments
  format <- match.arg(format)
  
  time_start <- Sys.time() 
  
  ## Read default NCA specs (parameters, and parameter mapping)
  spec <- read_spec_from_file(specification)

  ## Extract settings handled internally before passing to PKNCA mapping.
  ## min.hl.time (or its alias minHalfLifeTime) is converted to exclude_lambda_z
  ## flags internally and must not be forwarded to PKNCA.options().
  min_hl_time <- NULL
  if (!is.null(settings)) {
    min_hl_time <- if (!is.null(settings[["min.hl.time"]])) settings[["min.hl.time"]] else settings[["minHalfLifeTime"]]
    settings[["min.hl.time"]] <- NULL
    settings[["minHalfLifeTime"]] <- NULL
  }

  ## If user provided any settings (PKNCA options), override any default
  ## options with the user-provided ones
  pknca_options <- settings
  if(is.null(pknca_options)) {
    md <- jsonlite::read_json(system.file(package = "PKNCA.extra", file.path("nca", "pknca.json")))
    pknca_options <- md$defaults
  }
  pknca_options <- map_nca_settings(
    settings = pknca_options,
    mapping = "pknca"
  )

  ## Apply options. PKNCA options are global state, so restore the user's
  ## options on exit to ensure run_nca() has no side effects on the session.
  pknca_options_on_entry <- PKNCA::PKNCA.options()
  on.exit(restore_pknca_options(pknca_options_on_entry), add = TRUE)
  pknca_options <- apply_pknca_options(
    pknca_options,
    nca_parameters = spec$nca$pknca.parameters,
    verbose = FALSE
  )

  ## Set up data dictionary. If any missing values, use CDISC names
  default_dictionary <- list( 
    subject_id = "USUBJID",
    conc = "PCORRES",
    time = "PCTPTNUM",
    dose = "EXDOSE"
  )
  if(is.null(dictionary)) {
    dictionary <- default_dictionary
  }
  missing_dict <- setdiff(names(default_dictionary), names(dictionary))
  if(length(missing_dict) > 0) {
    cli::cli_alert_info(paste0("Assuming default data dictionary names for: ", paste0(missing_dict, collapse = ", ")))
    dictionary[missing_dict] <- default_dictionary[missing_dict]
  }

  ## Define concentration / dose / time columns for PKNCA
  ## Wrap column names in backticks so special characters (parentheses, slashes, etc.) are handled correctly.
  bt <- function(x) paste0("`", x, "`")
  groups_formula_part <- ifelse(
    is.null(groups), "",
    paste(paste(bt(groups), collapse = "+"), "+")
  )
  conc_formula <- as.formula(
    paste(bt(dictionary$conc), "~", bt(dictionary$time), "|", paste(groups_formula_part, bt(dictionary$subject_id)))
  )
  dose_formula <- as.formula(
    paste(bt(dictionary$dose), "~", bt(dictionary$time), "|", paste(groups_formula_part, bt(dictionary$subject_id)))
  )
  
  if(verbose) cli::cli_alert_info(paste0("Gathering input data for NCA"))
  
  ## Prepare `conc` column: set any datapoints matching BLQ string to 0
  if(inherits(data[[dictionary$conc]], "character") & !is.null(blq)) {
    suppressWarnings( # unhandled character conversion throws warnings that we don't need
      data <- data %>%
        dplyr::mutate(!!dictionary$conc := ifelse(stringr::str_detect(.data[[dictionary$conc]], blq), 0, as.numeric(.data[[dictionary$conc]])))
    )
  }

  ## Infer data input approach (see man page for description of approaches)
  ##
  evid <- names(data)[tolower(names(data)) == "evid"]
  if(!is.null(dose_data)) { # approach 1: separate datasets
    nca_approach <- 1
    pk_data <- data
  } else { # approach 2, 3, 4
    if(length(evid) > 0) { # approach 2: NONMEM-style dataset
      nca_approach <- 2
      pk_data <- data %>%
        dplyr::filter(!!rlang::sym(evid) == 0)
      dose_data <- data %>%
        dplyr::filter(!!rlang::sym(evid) == 1)
    } else {
      if(dictionary$dose %in% names(data)) { # approach 3: take dosing info from column
        nca_approach <- 3
        pk_data <- data
        dose_data <- data %>% # infer doses from PK data alone
          dplyr::group_by_at(unique(c(dictionary$subject_id, groups))) %>%
          dplyr::slice(1) %>%
          dplyr::mutate(
            !!dictionary$time := 0
          )
        ## the inferred dose is also planned at time 0
        if(!is.null(dictionary$time_nominal) && dictionary$time_nominal %in% names(dose_data)) {
          dose_data[[dictionary$time_nominal]] <- 0
        }
      } else { # approach 4, only PK data
        nca_approach <- 4
        pk_data <- data
      }
    }
  }
  if(verbose) {
    approaches <- list(
      "Separate data.frames for PK and dosing",
      "data.frame with EVID column (NONMEM-style)",
      "data.frame with PK data and dose column",
      "data.frame with PK data, no dose data"
    )
    cli::cli_alert_info("NCA input data type: {approaches[[nca_approach]]}")
  }

  if(check_grouping) {
    grouping_is_correct <- check_nca_grouping(
      data = pk_data,
      groups = groups,
      dictionary = dictionary,
      settings = settings,
      threshold = 0.7
    )
    if(!grouping_is_correct) {
      cli::cli_abort("The grouping is likely incorrect, and will results in too small groups for NCA to run properly. Please adjust `groups` argument.")
    }
  }

  ## Handle lambda-z exclusions
  lambda_z_excl_col <- NULL
  if (!is.null(exclude_lambda_z)) {
    if (verbose) cli::cli_alert_info("Applying exclusion of data points from lambda-z calculation")
    excl_lz <- parse_exclusions(pk_data, exclude_lambda_z)
    if (any(excl_lz$mask)) {
      lambda_z_excl_col <- "exclude_hl"
      pk_data[[lambda_z_excl_col]] <- excl_lz$mask
    } else {
      cli::cli_alert_warning("Requested lambda-z datapoints to be excluded not found in data")
    }
  }

  ## Handle min.hl.time: exclude all time points earlier than threshold from lambda-z
  if (!is.null(min_hl_time)) {
    if (verbose) cli::cli_alert_info("Excluding time points earlier than {min_hl_time} from lambda-z calculation")
    time_mask <- pk_data[[dictionary$time]] < min_hl_time
    if (any(time_mask)) {
      lambda_z_excl_col <- "exclude_hl"
      if (!is.null(pk_data[[lambda_z_excl_col]])) {
        pk_data[[lambda_z_excl_col]] <- pk_data[[lambda_z_excl_col]] | time_mask
      } else {
        pk_data[[lambda_z_excl_col]] <- time_mask
      }
    }
  }

  ## Handle lambda-z inclusions (force datapoints for use in half-life calculations)
  lambda_z_incl_col <- NULL
  if (!is.null(include_lambda_z)) {
    if (verbose) cli::cli_alert_info("Applying inclusion of specific data points in lambda-z calculation")
    incl_lz <- parse_exclusions(pk_data, include_lambda_z)
    if (any(incl_lz$mask)) {
      lambda_z_incl_col <- "include_hl"
      pk_data[[lambda_z_incl_col]] <- ifelse(incl_lz$mask, TRUE, NA)
    } else {
      cli::cli_alert_warning("Requested lambda-z datapoints to be included not found in data")
    }
  }

  ## Prepare id and time columns, and parse into an NCA-ready dataset
  ## Catching errors here, because we often have grouping errors that
  ## we want to communicate more clearly to the user.
  tryCatch({
    pknca_conc_args <- list(
      data = pk_data %>%
        dplyr::mutate(!!dictionary$time := dplyr::if_else(.data[[dictionary$time]] < 0, 0, .data[[dictionary$time]])),
      formula = conc_formula
    )
    if (!is.null(lambda_z_excl_col)) pknca_conc_args$exclude_half.life <- lambda_z_excl_col
    if (!is.null(lambda_z_incl_col)) pknca_conc_args$include_half.life <- lambda_z_incl_col
    if (!is.null(dictionary$time_nominal) && dictionary$time_nominal %in% names(pk_data)) {
      pknca_conc_args$time.nominal <- dictionary$time_nominal
    }
    conc_obj <- do.call(PKNCA::PKNCAconc, pknca_conc_args)
  }, error = function(e) {
    msg <- ""
    if (grepl("not unique per group", e$message)) {
      msg <- "It seems like concentration times are not unique for each NCA. Make sure you use the `groups` argument if concentration data were not collected following multiple dosing events."
    }
    cli::cli_abort(
      paste(
        "An error occurred parsing the concentration data.",
        msg,
        "\n\nFull error from PKNCA:\n",
        e$message,
        sep = "\n"
      )
    )
  })

  ## Get dose data
  if(!is.null(dose_data)) {
    pknca_dose_args <- list(
      data = dose_data,
      formula = dose_formula
    )
    if(!is.null(dictionary$route) && dictionary$route %in% names(dose_data)) {
      pknca_dose_args$data$nca_route <- normalize_nca_route(dose_data[[dictionary$route]])
      pknca_dose_args$route <- "nca_route"
    }
    if(!is.null(dictionary$duration) && dictionary$duration %in% names(dose_data)) {
      pknca_dose_args$duration <- dictionary$duration
    }
    if(!is.null(dictionary$time_nominal) && dictionary$time_nominal %in% names(dose_data)) {
      pknca_dose_args$time.nominal <- dictionary$time_nominal
    }
    dose_obj <- do.call(PKNCA::PKNCAdose, pknca_dose_args)
  } else {
    dose_obj <- NULL
  }

  ## Handle exclusions
  if(!is.null(exclude_points)) {
    if(verbose) cli::cli_alert_info("Applying exclusion of data points")
    exclusions <- parse_exclusions(conc_obj$data, exclude_points)
    ## Use PKNCA::exclude to keep track of excluded points
    if(any(exclusions$mask)) {
      conc_obj <- PKNCA::exclude(
        conc_obj,
        reason = exclusions$reason,
        mask = exclusions$mask
      )
    } else {
      cli::cli_alert_warning("Requested datapoints to be excluded not found in data")
    }
  }
  if(!is.null(exclude_subjects)) {
    if(verbose) cli::cli_alert_info("Applying exclusion of subjects / groups")
    exclusions_conc <- parse_exclusions(conc_obj$data, exclude_subjects)
    exclusions_dose <- parse_exclusions(dose_obj$data, exclude_subjects)
    ## can't use PKNCA::exclude() function for exclusion of entire groups/subjects, 
    ## need to hard-remove from the data:
    conc_obj$data <- conc_obj$data[!exclusions_conc$mask, ]
    dose_obj$data <- dose_obj$data[!exclusions_dose$mask, ]
  }

  ## Set computation options for intervals, if `intervals` is specified
  ## Create new intervals object from template, if not specified.
  if(!is.null(intervals)) {
    if(!inherits(intervals, "data.frame") || !all(c("start", "end") %in% names(intervals))) {
      stop("Argument `intervals` not specified in correct format (`data.frame` with entries `start` and `end`)")
    }
    ## switch on/off parameter calculation based on current options for single
    cols_specified <- names(intervals)
    auc_options_template <- pknca_options$single.dose.aucs %>%
      dplyr::select(-dplyr::any_of(cols_specified))
    intervals <- intervals %>%
      dplyr::mutate(auc_options_template)
  } else {
    intervals <- PKNCA::PKNCA.options()$single.dose.aucs
  }

  ## Partial AUC and AUCtau use PKNCA's `aucint.*`, which interpolates to the
  ## interval boundaries. The dose-aware variant doesn't use samples after a
  ## next dose for interpolation.
  aucint_param <- ifelse(is.null(dose_obj), "aucint.last", "aucint.last.dose")
  aucint_col <- ifelse(no_dots, gsub("\\.", "_", aucint_param), aucint_param)

  ## Add the intervals info for partial AUCs, where we're only going to compute
  ## the AUC for the given time periods
  if(!is.null(partial_auc)) {
    if(!inherits(partial_auc, "data.frame") || !all(c("start", "end") %in% names(partial_auc))) {
      stop("Argument `partial_auc` not specified in correct format (`data.frame` with entries `start` and `end`)")
    }
    if(nrow(partial_auc) > 1) {
      cli::cli_alert_warning("Currently, only a single time-vector can be requested as partial AUC. Only first row of `partial_auc` argument will be used.")
      partial_auc <- partial_auc[1,]
    }
    chk_duplicate <- paste(partial_auc$start, partial_auc$end) == paste(intervals$start, intervals$end)
    if(any(chk_duplicate)) {
      cli::cli_alert_warning(paste0("Partial AUC interval [", paste(partial_auc$start, partial_auc$end), "] already included in `intervals` argument and will be ignored"))
      partial_auc <- NULL
    } else {
      ## switch on `aucint` calculation. Every other parameter can stay off.
      partial_auc[[aucint_param]] <- TRUE
      intervals <- dplyr::bind_rows(intervals, partial_auc) %>%
        dplyr::mutate(dplyr::across(dplyr::everything(), function(x) ifelse(is.na(x), FALSE, x)))
    }
  }
  
  ## Check that start of interval always has sample at that time.
  ## If not, add (unless `auto_start_sample = FALSE`).
  
  ## Imputation of the concentration at the start of each interval.
  ## If the user did not specify an `impute` column in `intervals`, the
  ## method is chosen per interval after creating the PKNCAdata object (see
  ## `assign_nca_impute()`): observed concentrations are never overwritten,
  ## the pre-dose concentration is used if available, then 0, and for IV
  ## bolus doses C0 is back-extrapolated.
  user_impute <- !is.null(intervals$impute)
  if(user_impute) {
    user_impute_methods <- unique(intervals$impute)
    if(length(user_impute_methods) == 1) {
      ## single method: pass directly, also works when PKNCA generates the
      ## intervals from the dose data
      user_impute <- user_impute_methods
    } else if(!is.null(dose_obj)) {
      cli::cli_alert_warning("Multiple imputation methods in `intervals` are not supported when dose data is available, using {.val {user_impute_methods[1]}} for all intervals.")
      user_impute <- user_impute_methods[1]
    } else {
      user_impute <- "impute"
    }
  }
  
  ## Resolve units: convert named list to pknca_units_table data frame
  if (!is.null(units) && is.list(units) && !is.data.frame(units)) {
    ## Resolve conversions: explicit > auto-detect > none
    if (!is.null(conversions)) {
      units$conversions <- conversions
    }
    units <- do.call(PKNCA::pknca_units_table, units)
  } else if (!is.null(units) && is.data.frame(units) && !is.null(conversions)) {
    cli::cli_alert_warning(
      "The 'conversions' argument is ignored when 'units' is a pre-built data.frame. Include 'conversions' in the list form of 'units' instead."
    )
  } else if (is.null(units) && !is.null(conversions)) {
    cli::cli_alert_warning(
      "The 'conversions' argument was provided but 'units' is NULL, so no unit conversions will be applied. Please supply 'units' as a named list if you want conversions to be used."
    )
  }

  ## Combine to input object for PKNCA
  pknca_data_args_base <- list(
    impute = if(isFALSE(user_impute)) "start_obs_predose_conc0" else user_impute,
    options = list(single.dose.aucs = intervals)
  )
  if (!is.null(units)) pknca_data_args_base$units <- units

  if(!is.null(dose_obj)) {
    comb_obj <- tryCatch(
      do.call(
        PKNCA::PKNCAdata,
        c(list(data.conc = conc_obj, data.dose = dose_obj), pknca_data_args_base)
      ),
      error = function(e) {
        ## PKNCA fails with this error when it could not select an interval
        ## from the dosing schedule for any group
        if(grepl("data_intervals", conditionMessage(e))) {
          cli::cli_abort(c(
            "No NCA intervals could be selected from the dosing schedule.",
            "i" = "For multi-dose data, PKNCA only selects an interval between two doses when concentrations were measured exactly at both dose times, and the interval after the last dose when a concentration was measured exactly at the last dose time + tau.",
            "i" = "Use the `groups` argument to analyze each dosing occasion separately, e.g. when sampling times deviate from the dose times."
          ))
        }
        stop(e)
      }
    )
  } else {
    comb_obj <- do.call(
      PKNCA::PKNCAdata,
      c(list(data.conc = conc_obj, intervals = intervals), pknca_data_args_base)
    )
  }
  
  if(isFALSE(user_impute)) {
    comb_obj <- assign_nca_impute(comb_obj)
  }
  undo_expose <- expose_nca_impute_methods()
  on.exit(undo_expose(), add = TRUE)

  ## Switch on `aucint` for all bounded intervals, used for AUCtau. This is
  ## done on the PKNCAdata object, since for multi-dose data PKNCA selects the
  ## intervals itself.
  if(add_auctau && nrow(comb_obj$intervals) > 0) {
    is_requested <- comb_obj$intervals[[aucint_param]] %in% TRUE
    if(length(is_requested) == 0) is_requested <- FALSE
    comb_obj$intervals[[aucint_param]] <- is_requested | is.finite(comb_obj$intervals$end)
  }

  ## Perform NCA
  if(verbose) cli::cli_alert_info("Performing NCA using PKNCA package")
  res <- PKNCA::pk.nca(
    comb_obj,
    verbose = verbose,
    ...
  )
  if(no_dots) {
    res$result$PPTESTCD <- gsub("\\.", "_", res$result$PPTESTCD)
  }
  
  ## Combine results and parse into output structure
  if(verbose) cli::cli_alert_info("Parsing output from PKNCA")
  tmp <- res$result
  units_data <- NULL
  ## prefer standardized units (PPSTRESU) when conversions were specified
  units_col <- ifelse("PPSTRESU" %in% names(tmp), "PPSTRESU", "PPORRESU")
  value_col <- ifelse("PPSTRES" %in% names(tmp), "PPSTRES", "PPORRES")
  if(units_col %in% names(res$result)) { # remove units for wide-pivot, because they will introduce NA rows
    units_data <- get_nca_units(res, units_col)
    tmp$PPSTRESU <- NULL
    tmp$PPORRESU <- NULL
  }
  res_inf <- tmp %>%
    dplyr::mutate(
      value = .data[[value_col]],
      PPSTRES = NULL,
      PPORRES = NULL
    ) |>
    dplyr::select(-"exclude") %>%
    tidyr::pivot_wider(
      names_from = "PPTESTCD", 
      values_from = "value"
    ) %>%
    dplyr::mutate(
      # all columns with start/end matching partial_auc, and where other NCA params are NA
      is_partial = is.na(.data$tmax) & 
        (.data$start %in% partial_auc$start & .data$end %in% partial_auc$end)
    )
  res_partial <- dplyr::filter(res_inf, .data$is_partial)

  ## Keep columns in data that are often used for grouping.
  ## User can also specify `groups` as argument, this is just for convenience.
  common_group_names <- c("ACTARM", "GROUP", "ADM", "STUDYID", "EXROUTE")
  common_group_names <- common_group_names[common_group_names %in% names(data)]
  
  cols_groups <- unique(c(common_group_names, groups))
  cols_id_group <- c(dictionary$subject_id, cols_groups)
  cols_pknca <- intersect(
    get_pk_parameters_from_pknca_options(
      pknca_options$single.dose.aucs, 
      no_dots = no_dots
    ),
    unique(res$result$PPTESTCD)
  )
  ## Keep `aucint` column temporarily, needed for `auctau`
  keep_aucint <- add_auctau && !aucint_col %in% cols_pknca && aucint_col %in% names(res_inf)
  cols_out <- c(cols_id_group, "start", "end", cols_pknca, if(keep_aucint) aucint_col)
  joiner <- c(dictionary$subject_id, stats::setNames(groups, groups))
  nca_output <- res_inf %>%
    dplyr::filter(!.data$is_partial) %>%
    dplyr::left_join(
      data %>%
        dplyr::group_by_at(c(dictionary$subject_id, cols_groups)) %>%
        dplyr::slice(1) %>%
        dplyr::select(!!dictionary$subject_id, !!cols_groups),
      by = joiner
    ) %>%
      dplyr::select(!!cols_out) %>%
      data.frame()
  
  ## Add interval identifier, for easier stratifying by interval (e.g. for plotting)
  intv <- intervals %>%
    dplyr::select("start", "end") %>%
    dplyr::mutate(interval = paste(.data$start, .data$end, sep = " - "))
  nca_output <- nca_output %>%
    dplyr::left_join(intv, by = c("start", "end"))

  ## AUC to use for AUCtau: `auclast` if a concentration was measured exactly
  ## at the end of the interval (this also uses the start-of-interval
  ## imputation), otherwise `aucint`, which interpolates to the end.
  if(add_auctau) {
    auc_last <- if("auclast" %in% names(nca_output)) nca_output$auclast else NA_real_
    auc_int <- if(aucint_col %in% names(nca_output)) nca_output[[aucint_col]] else NA_real_
    use_auclast <- is_sampled_at_end(nca_output, comb_obj$conc) & !is.na(auc_last)
    nca_output$.auctau_auc <- ifelse(use_auclast, auc_last, auc_int)
    if(keep_aucint) nca_output[[aucint_col]] <- NULL
  }
  
  ## Bind partial AUC data together with overall NCA data
  name_partial_auc <- c()
  if(!is.null(partial_auc) && nrow(res_partial) == 0) {
    cli::cli_alert_warning(paste0(
      "Partial AUC [", partial_auc$start, ", ", partial_auc$end, "] was not computed. ",
      "For multi-dose data, PKNCA selects the intervals from the dosing schedule and `partial_auc` is not used. ",
      "Use the `groups` argument to analyze each dosing occasion separately."
    ))
  }
  if(nrow(res_partial) > 0) {
    name_partial_auc <- paste0("auc_partial_", partial_auc$start, "_", partial_auc$end)
    res_partial[[name_partial_auc]] <- res_partial[[aucint_col]]
    res_partial <- res_partial %>%
      dplyr::select(!!joiner, !!name_partial_auc) %>%
      dplyr::left_join(
        data %>%
          dplyr::group_by_at(c(dictionary$subject_id, cols_groups)) %>%
          dplyr::slice(1) %>%
          dplyr::select(!!dictionary$subject_id, !!cols_groups),
        by = joiner
      ) %>%
      data.frame()
    nca_output <- dplyr::full_join(
      nca_output, 
      res_partial,
      by = intersect(names(nca_output), names(res_partial))
    )
  }

  ## Remap NCA parameter names, if requested, and remove undesired parameters
  is_mapping_specified <- isTRUE(!is.null(spec$nca$pknca.parameter_mapping) && length(spec$nca$pknca.parameter_mapping) > 0)
  if(is_mapping_specified) {
    comb_map <- spec$nca$pknca.parameter_mapping
    if(verbose) cli::cli_alert_info(paste0("Remapping NCA parameter names to '", specification, "' output specifations"))
  } else {
    comb_map <- list()
  }
  
  ## Attach names of computed NCA paramters
  attr(nca_output, "parameters") <- unique(c(cols_pknca, name_partial_auc))
  
  # if mapping specified, then remap only the mapped variables, and return everything else normally
  nca_output <- remap_nca_output(
    nca_output,
    mapping = comb_map,
    exclude_unmapped = FALSE,
    keep = c(dictionary$subject_id, cols_groups, "start", "end", "interval", name_partial_auc, ".auctau_auc")
  ) %>%
    dplyr::rename(
      nca_start = "start",
      nca_end = "end"
    ) |>
    dplyr::mutate(nca_interval = paste0(.data$nca_start, " - ", .data$nca_end)) |>
    dplyr::select(-"interval")

  ## Add any input data columns?
  if(!is.null(include_cols) && length(include_cols) > 0) {
    if(verbose) 
      cli::cli_alert_info(paste0("Adding columns from input data to NCA output: ", paste0(include_cols, collapse = ", ")))
    join_data <- pk_data %>%
      dplyr::select_at(c(dictionary$subject_id, dictionary$time, cols_groups, include_cols))
    nca_output <- nca_output %>%
      dplyr::left_join(join_data, by = c(dictionary$subject_id, cols_groups)) %>%
      dplyr::group_by_at(c(dictionary$subject_id, "nca_interval", cols_groups)) %>%
      dplyr::filter(!!rlang::sym(dictionary$time) > .data$nca_start & # pick values from first obs > nca_start
                      !!rlang::sym(dictionary$time) <= .data$nca_end) %>% 
      dplyr::slice(1) %>%
      dplyr::select(- !!dictionary$time) %>%
      dplyr::ungroup()
  }
  
  ## Add sequence
  if(!is.null(sequence_from)) {
    if(length(sequence_from) != 1 || !inherits(sequence_from, "character")) {
      cli::cli_abort("`sequence_from` argument should be a character value of length 1.")
    } else {
      cli::cli_alert_info("Adding columns for treatment sequence")
    }
    seq_dat <- get_treatment_sequence(
      data = data,
      dictionary = dictionary,
      variable = sequence_from,
      groups = cols_groups
    )
    nca_output <- nca_output |>
      dplyr::left_join(seq_dat, by = dictionary$subject_id)
  }
  
  ## Add AUCtau (only for multi-dose data)?
  if(add_auctau) {
    nca_output <- nca_add_auctau(
      output = nca_output,
      dictionary = dictionary,
      auc_col = ".auctau_auc",
      verbose = verbose
    )    
    nca_output$.auctau_auc <- NULL
  }
  
  ## Post-processing steps
  if(!is.null(post) & length(names(post)) > 0) {
    allowed_post_steps <- c(
      "accumulation", 
      "bioavailability"
    )
    for(key in names(post)) {
      if(key %in% allowed_post_steps) {
        nca_output <- do.call(
          paste0("nca_post_", key), args = list(
            data = nca_output,
            dictionary = dictionary,
            options = post[[key]],
            groups = cols_groups,
            verbose = verbose
          )
        )
      } else {
        cli::cli_alert_warning(paste0("Requested post-processing step ", key, " not recognized, ignoring."))
      }
    }
  }
  
  ## Add lambdaz_fail: reason why lambda_z calculation failed, per subject/group/interval
  pknca_group_vars <- res$data$conc$columns$groups$group_vars
  lamz_rows <- as.data.frame(res$result)
  lamz_rows <- lamz_rows[
    grepl("^lambda[._]z$", lamz_rows$PPTESTCD),
    unique(c(pknca_group_vars, "start", "end", "exclude")),
    drop = FALSE
  ]
  names(lamz_rows)[names(lamz_rows) == "exclude"] <- "lambdaz_fail"
  names(lamz_rows)[names(lamz_rows) == "start"] <- "nca_start"
  names(lamz_rows)[names(lamz_rows) == "end"] <- "nca_end"
  join_keys <- intersect(names(lamz_rows)[names(lamz_rows) != "lambdaz_fail"], names(nca_output))
  if (length(join_keys) > 0) {
    nca_output <- dplyr::left_join(nca_output, lamz_rows[, c(join_keys, "lambdaz_fail")], by = join_keys)
  }

  ## Arrange output
  nca_output <- nca_output %>%
    dplyr::arrange_at(c(dictionary$subject_id, cols_groups, "nca_start"))

  ## Long format?
  if(format == "long") {
    cols_static <- c(names(nca_output)[1:match("nca_end", names(nca_output))], "nca_interval",
                     intersect("lambdaz_fail", names(nca_output)))
    cols_pivot <- names(nca_output)[! names(nca_output) %in% cols_static]
    nca_output <- nca_output |>
      tidyr::pivot_longer(cols = cols_pivot)
    if(!is.null(units_data)) {
      nca_output <- nca_output |>
        dplyr::left_join(units_data)
    }
  } else if (!is.null(units_data)) {
    tmp <- units_data |>
      dplyr::mutate(full_name = paste0(.data$name, " (", .data$unit, ")")) |>
      dplyr::filter(.data$name %in% names(nca_output))
    rename_obj <- as.list(tmp$name) |>
        stats::setNames(tmp$full_name)
    nca_output <- nca_output |>
        dplyr::rename(!!!rename_obj)
  }
  
  ## save PKNCA object to file?
  if(!is.null(path)) {
    saveRDS(res, path)
  }
  
  ## Attach PKNCA output
  attr(nca_output, "PKNCA_object") <- res

  ## Attach per-parameter units table when units were specified
  if (!is.null(units_data)) {
    attr(nca_output, "units") <- units_data
  }

  ## Attach excluded subjects/groups, if any
  if(!is.null(exclude_subjects)) {
    attr(nca_output, "excluded_subjects") <- exclude_subjects
  }
  ## Attach parameters dictionary
  attr(nca_output, "dictionary") <- dictionary

  ## Quality checks on the NCA results
  if(!isFALSE(checks) && !is.null(checks)) {
    if(verbose) cli::cli_alert_info("Performing checks on NCA results")
    check_args <- list(nca = res, verbose = verbose)
    if(is.character(checks)) check_args$checks <- checks
    if(!is.null(dictionary$lloq) && dictionary$lloq %in% names(pk_data)) {
      check_args$lloq <- dictionary$lloq
    }
    ## a failing check should not prevent the NCA results from being returned
    attr(nca_output, "checks") <- tryCatch(
      do.call(check_nca, check_args),
      error = function(e) {
        cli::cli_warn(c(
          "Checks on the NCA results could not be performed.",
          "x" = conditionMessage(e)
        ))
        NULL
      }
    )
  }
  
  time_end <- Sys.time()
  time_all <- round(as.numeric(time_end - time_start), 1)
  if (verbose) cli::cli_alert_success(paste0("Done (", time_all, "s)"))
  
  nca_output
}

#' Get the PK parameters requested in a PKNCA interval specification
#'
#' The PKNCA option `single.dose.aucs` (see `PKNCA::PKNCA.options()`) is a
#' data.frame with one row per NCA interval (`start`, `end`) and one logical
#' column per PK parameter. Wherever a parameter is set to `TRUE`, PKNCA will
#' compute it for that interval. This function returns the names of all
#' parameters requested for at least one interval, so that they can be made
#' available in the output from `run_nca()`.
#'
#' Only logical columns are considered parameter columns. Other columns (e.g.
#' `start`, `end`, `impute`) are ignored, regardless of their values. `NA`
#' values are treated as not requested.
#'
#' Parameters are returned in order of first appearance, scanning intervals
#' (rows) in order and, within each interval, parameter columns from left to
#' right. Each parameter is returned only once.
#'
#' The result depends only on `options`. When `options` is `NULL`, the
#' *currently active* PKNCA options are used, i.e.
#' `PKNCA::PKNCA.options()$single.dose.aucs`, so calling the function with
#' `NULL` or with that value explicitly gives identical results. Note that
#' `run_nca()` restores the PKNCA options on exit, so calling `run_nca()` does
#' not change the result of a later call with `options = NULL`.
#'
#' @param options data.frame with interval specification for NCA, in the
#' format of `PKNCA::PKNCA.options()$single.dose.aucs`. If `NULL` (default),
#' the currently active PKNCA option `single.dose.aucs` is used.
#' @param no_dots if `TRUE`, will replace any dots in parameter names (e.g.
#' `aucinf.obs`) with underscores (`aucinf_obs`). Default is `FALSE`, i.e.
#' PKNCA parameter names are returned unchanged.
#'
#' @returns character vector of PK parameter names (possibly of length 0).
get_pk_parameters_from_pknca_options <- function(options = NULL,
                                                 no_dots = FALSE) {
  if(is.null(options)) {
    options <- PKNCA::PKNCA.options()$single.dose.aucs
  }
  if(!inherits(options, "data.frame")) {
    cli::cli_abort("`options` should be a data.frame with NCA interval specifications, or `NULL`.")
  }
  if(!(isTRUE(no_dots) || isFALSE(no_dots))) {
    cli::cli_abort("`no_dots` should be either `TRUE` or `FALSE`.")
  }
  is_par_col <- vapply(options, is.logical, logical(1))
  par_options <- options[, is_par_col, drop = FALSE]
  cols <- character(0)
  for(i in seq_len(nrow(par_options))) {
    requested <- vapply(par_options[i, , drop = FALSE], isTRUE, logical(1))
    cols <- c(cols, names(par_options)[requested])
  }
  cols <- unique(cols)
  if(no_dots) {
    cols <- gsub(".", "_", cols, fixed = TRUE)
  }
  cols
}

#' Creates a data.frame specifying start and end time, and stores it as option
#' `single.dose.aucs` in PKNCA.options()
#'
#' Note: this modifies the global PKNCA options for the current session. Save
#' the options beforehand with `PKNCA::PKNCA.options()` and restore them with
#' `restore_pknca_options()` if this side effect is not desired.
#'
#' @param time numeric vector of length 2, with the start and end time of the
#' NCA interval.
#' @param parameters list of parameters to calculate, indicated by TRUE and
#' FALSE, e.g. `list(auc.inf.pred=TRUE, cmax.pred=FALSE, ...)`
#'
#' @returns The updated PKNCA options (invisibly), as returned by
#' `PKNCA::PKNCA.options()`.
#'
set_pknca_interval_parameters <- function(time, parameters) {
  if (!isTRUE(length(time) == 2)) {
    stop("`time` argument can only be of length 2 (start and end of NCA).")
  }
  intv_table <- data.frame(
    start = time[1],
    end = time[2],
    parameters
  )
  PKNCA::PKNCA.options(single.dose.aucs = intv_table)
}

#' Get a table of units from a raw PKNCA object
#' 
#' @param data PKNCA output object
#' @param units_col the name of the column holding the units, default is 
#' `PPSTRESU`
#' 
#' @returns data.frame with `name` and `unit` columns
#' 
get_nca_units <- function(data, units_col = "PPSTRESU") {
  units_data <- data$result %>%
    dplyr::select(name = .data$PPTESTCD, unit = .data[[units_col]]) %>%
    dplyr::distinct()
  ## TODO: infer units for auctau and auc_partial
  units_data
}
