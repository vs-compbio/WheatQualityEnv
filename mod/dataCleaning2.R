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
.require_cols <- function(dat, cols, fnCall = "This function") {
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
  if (is.numeric(trait_cols)) {   ## if numeric valeus for column index are provided
    if (any(is.na(trait_cols)) ||
        any(trait_cols %% 1 != 0) ||
        any(trait_cols < 1) ||
        any(trait_cols > ncol(dat))) {
      stop("trait_cols must contain valid column positions.", call. = FALSE)
    }
    trait_names <- names(dat)[trait_cols]

  } else if (is.character(trait_cols)) {   # if character vector of column names are provided
    missing_cols <- setdiff(trait_cols, names(dat))
    if (length(missing_cols) > 0) {
      stop("Trait columns not found: ",
           paste(missing_cols, collapse = ", "),
           call. = FALSE)  # makes the function cleaner without printing the default error warning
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

# Only adds a few standard ID columns that make the later QC code
# easier to reuse across the pipelines.
#
# Added columns:
# - MARKT_CLASS : cleaned version of CLASS
# - YEAR_ID    : character version of YEARB
# - LOCATION_ID  : cleaned version of LOCATION
# - GENOTYPE_ID: cleaned version of VAR
# - ENV_ID: stable environment ID built from YEARB x LOCATION
prepare_stage2_input <- function(clean_dat,
                                 class_col = "CLASS",
                                 year_col = "YEARB",
                                 loc_col = "LOCATION",
                                 geno_col = "VAR",
                                 drop_missing_class = TRUE,
                                 drop_missing_genotype = TRUE) {
  
  .require_cols(
    clean_dat,    # clean_dat should be a cleaned version of data from stage1 cleaning
    c(class_col, year_col, loc_col, geno_col),
    fnCall = "prepare_stage2_input"
  )

  out <- clean_dat |>              # rename some columns, make sure the datatype is correct (if not conver), and remove rows with missing market class and genotype ID values
    mutate(
      MARKET_CLASS = str_to_upper(str_squish(as.character(.data[[class_col]]))),
      YEAR_ID = as.character(.data[[year_col]]),
      LOCATION_ID = as.character(.data[[loc_col]]),
      GENOTYPE_ID = str_squish(as.character(.data[[geno_col]])),
      ENV_ID = paste(YEAR_ID, LOCATION_ID, sep = "_")
    )

  if (isTRUE(drop_missing_class)) {
    out <- out |>
      filter(!is.na(MARKET_CLASS), MARKET_CLASS != "")
  }

  if (isTRUE(drop_missing_genotype)) {
    out <- out |>
      filter(!is.na(GENOTYPE_ID), GENOTYPE_ID != "")
  }

  out
}

############################################

# ------------------------------------------------------------
# Build environment network
# ------------------------------------------------------------
# Two environments are connected if they share at least min_shared_genotypes (a given number) entries.

build_environment_network <- function(dat,
                                      env_col = "ENV_ID",
                                      geno_col = "GENOTYPE_ID",
                                      min_shared_genotypes = 2) {   # play with this parameter and see how it afects the total number of ENVs
  .require_cols(dat, c(env_col, geno_col), call_name = "build_environment_network")

  env_geno <- dat |>  # creates a dataframe with unique env and geno combination
    filter(!is.na(.data[[env_col]]), !is.na(.data[[geno_col]]), .data[[geno_col]] != "") |>
    distinct(
      env = .data[[env_col]],
      genotype = .data[[geno_col]]
    )

  pairs <- env_geno |>
    dplyr::inner_join(          # inner joins the env_geno to itself by "genotype" column in evo_geno variable. It shows 
      env_geno,
      by = "genotype",
      relationship = "many-to-many",
      suffix = c("_x", "_y")
    ) |>
    filter(env_x < env_y) |>
    count(env_x, env_y, name = "shared_genotypes") |>
    filter(shared_genotypes >= min_shared_genotypes) |>
    transmute(
      from = env_x,
      to = env_y,
      weight = shared_genotypes
    )

  vertices <- tibble(name = sort(unique(dat[[env_col]])))

  graph <- graph_from_data_frame(
    d = pairs,
    directed = FALSE,
    vertices = vertices
  )

  list(
    edges = pairs,
    graph = graph
  )
}


build_environment_network <- function(dat,
                                      env_col = "ENV_ID",
                                      geno_col = "GENOTYPE_ID",
                                      market_col = "MARKET_CLASS",
                                      min_shared_genotypes = 2) {
  .require_cols(
    dat,
    c(env_col, geno_col, market_col),
    call_name = "build_environment_network"
  )

  env_geno <- dat |>
    filter(
      !is.na(.data[[env_col]]),
      !is.na(.data[[geno_col]]),
      .data[[geno_col]] != "",
      !is.na(.data[[market_col]]),
      .data[[market_col]] != ""
    ) |>
    distinct(
      market_class = .data[[market_col]],
      env = .data[[env_col]],
      genotype = .data[[geno_col]]
    )

  pairs <- env_geno |>
    dplyr::inner_join(
      env_geno,
      by = c("market_class", "genotype"),
      relationship = "many-to-many",
      suffix = c("_x", "_y")
    ) |>
    filter(env_x < env_y) |>
    count(market_class, env_x, env_y, name = "shared_genotypes") |>
    filter(shared_genotypes >= min_shared_genotypes) |>
    transmute(
      market_class = market_class,
      from = env_x,
      to = env_y,
      weight = shared_genotypes
    )

  vertices_by_market <- env_geno |>
    distinct(market_class, name = env)

  graphs <- split(pairs, pairs$market_class) |>
    lapply(function(edge_df) {
      mc <- unique(edge_df$market_class)

      vertex_df <- vertices_by_market |>
        filter(market_class == mc) |>
        select(name)

      graph_from_data_frame(
        d = edge_df |> select(from, to, weight),
        directed = FALSE,
        vertices = vertex_df
      )
    })

  list(
    edges = pairs,
    graph = graphs
  )
}
