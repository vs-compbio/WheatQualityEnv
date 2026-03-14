## Next stage of data cleaning (Stage 2)

## import packages and functions from sharedDeps.R
box::use(
  ./mod/sharedDeps[...]
)

# Stage-2 data cleaning script
#
# This module starts after the stage-1 cleaning step is already finished.
# It assumes the input data already has cleaned columns such as CLASS,
# YEARB, LOCATION, VAR, and numeric trait columns.
#
# Intended use:
# - import from another file with box::use()
# - run one class or all classes with the same QC logic
# - keep the output in memory for downstream modeling or reporting


box::use(
  dplyr[
    mutate, filter, select, across, all_of, any_of,
    group_by, summarise, arrange, desc, n_distinct, distinct,
    count, transmute, rename, left_join, case_when, if_else,
    row_number, pull, ungroup
  ],
  tidyr[pivot_longer, pivot_wider],
  stringr[str_squish, str_to_upper],
  purrr[imap, map_dfr],
  igraph[graph_from_data_frame, components, gorder],
  tibble[tibble]
)


#.................................................................
# required colun helper (It ensure that each function finds required set of columns in the data supplied)
# ................................................................
.require_cols <- function(dat, cols, fn = "This function") {
  missing_cols <- setdiff(cols, names(dat))

  if (length(missing_cols)) {
    stop(
      sprintf(
        "%s is missing required columns: %s",
        fn,
        paste(missing_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(NULL)
}

# ------------------------------------------------------------
# Resolve trait columns from positions or names
# ------------------------------------------------------------
# Accepts either:
# - numeric positions, e.g. 19:46
# - character names, e.g. c("TWT", "WPROT")
#
# Returns a character vector of trait names.

resolve_trait_cols <- function(dat, trait_cols) {
  if (is.numeric(trait_cols)) {
    if (any(is.na(trait_cols)) ||
        any(trait_cols %% 1 != 0) ||
        any(trait_cols < 1) ||
        any(trait_cols > ncol(dat))) {
      stop("trait_cols must contain valid column positions.", call. = FALSE)
    }
    trait_names <- names(dat)[trait_cols]

  } else if (is.character(trait_cols)) {
    missing_cols <- setdiff(trait_cols, names(dat))
    if (length(missing_cols) > 0) {
      stop("Trait columns not found: ",
           paste(missing_cols, collapse = ", "),
           call. = FALSE)
    }
    trait_names <- trait_cols

  } else {
    stop("trait_cols must be numeric positions or character names.", call. = FALSE)
  }

  unique(trait_names)
}

# ------------------------------------------------------------
# Prepare stage-2 input from stage-1 cleaned data
# ------------------------------------------------------------
# This is intentionally light-touch.
# It only adds a few standard ID columns that make the later QC code
# easier to reuse across projects and classes.
#
# Added columns:
# - MARKT_CLASS : cleaned version of CLASS
# - YEAR_ID     : character version of YEARB
# - LOCATION_ID : cleaned version of LOCATION
# - GENOTYPE_ID : cleaned version of VAR
# - ENV_ID      : stable environment ID built from year + location
prepare_stage2_input <- function(clean_dat,
                                 class_col = "CLASS",
                                 year_col = "YEARB",
                                 loc_col = "LOCATION",
                                 geno_col = "VAR",
                                 drop_missing_class = TRUE,
                                 drop_missing_genotype = TRUE) {
  
  .require_cols(
    clean_dat,
    c(class_col, year_col, loc_col, geno_col),
    call_name = "prepare_stage2_input"
  )

  out <- clean_dat |>              # rename some columns, make sure the datatype is correct (if not conver), and remove rows with missing market class and genotype ID values
    mutate(
      MARKT_CLASS = str_to_upper(str_squish(as.character(.data[[class_col]]))),
      YEAR_ID = as.character(.data[[year_col]]),
      LOCATION_ID = as.character(.data[[loc_col]]),
      GENOTYPE_ID = str_squish(as.character(.data[[geno_col]])),
      ENV_ID = paste(YEAR_ID, LOCATION_ID, sep = "_")
    )

  if (isTRUE(drop_missing_class)) {
    out <- out |>
      filter(!is.na(MARKT_CLASS), MARKT_CLASS != "")
  }

  if (isTRUE(drop_missing_genotype)) {
    out <- out |>
      filter(!is.na(GENOTYPE_ID), GENOTYPE_ID != "")
  }

  out
}

############################################