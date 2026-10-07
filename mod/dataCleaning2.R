## Next stage of data cleaning (Stage 2)

## import packages and functions from sharedDeps.R
box::use(
  ./sharedDeps[...]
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
    row_number, pull, ungroup, bind_rows, anti_join, semi_join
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
.require_cols <- function(dat, cols, call_name = "This function") {
  missing_cols <- setdiff(cols, names(dat))

  if (length(missing_cols)) {
    stop(
      sprintf(
        "%s is missing required columns: %s",
        call_name,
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
#' @export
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
    stop("trait_cols must be supplied as numeric positions or character names.", call. = FALSE)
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
# - MARKET_CLASS : cleaned version of CLASS
# - YEAR_ID    : character version of YEARB
# - LOCATION_ID  : cleaned version of LOCATION
# - GENOTYPE_ID: cleaned version of VAR
# - ENV_ID: stable environment ID built from YEARB x LOCATION
#' @export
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
    call_name = "prepare_stage2_input"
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
#' @export
build_environment_network <- function(dat,
                                      env_col = "ENV_ID",
                                      geno_col = "GENOTYPE_ID",
                                      market_col = "MARKET_CLASS",
                                      min_shared_genotypes = 2) {   # play with this parameter and see how it afects the total number of ENVs
  .require_cols(
    dat,
    c(env_col, geno_col, market_col),
    call_name = "build_environment_network"
  )

  env_geno <- dat |>      # creates a dataframe with unique env and geno combination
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

  pairs <- env_geno |>              # inner joins the env_geno to itself by "genotype" column in evo_geno variable. It shows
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


#..................................................................###
# Keep the largest connected network component
###...............................................................
#' @export
keep_largest_env_component <- function(dat,
                                       env_col = "ENV_ID",
                                       geno_col = "GENOTYPE_ID",
                                       market_col = "MARKET_CLASS",
                                       min_shared_genotypes = 2) {
  net <- build_environment_network(
    dat = dat,
    env_col = env_col,
    geno_col = geno_col,
    market_col = market_col,
    min_shared_genotypes = min_shared_genotypes
  )

  all_envs <- dat |>
    filter(
      !is.na(.data[[market_col]]),
      .data[[market_col]] != "",
      !is.na(.data[[env_col]]),
      .data[[env_col]] != ""
    ) |>
    distinct(
      market_class = .data[[market_col]],
      env = .data[[env_col]]
    )

  env_split <- split(all_envs, all_envs$market_class)

  graph_list <- lapply(names(env_split), function(mc) {
    g <- net$graph[[mc]]

    if (is.null(g)) {
      g <- graph_from_data_frame(
        d = tibble(
          from = character(),
          to = character(),
          weight = numeric()
        ),
        directed = FALSE,
        vertices = env_split[[mc]] |>
          transmute(name = env)
      )
    }

    g
  })
  names(graph_list) <- names(env_split)

  env_keep <- lapply(names(graph_list), function(mc) {
    g <- graph_list[[mc]]

    if (gorder(g) == 0) {
      return(tibble(
        market_class = mc,
        env = character()
      ))
    }

    comp <- components(g)
    largest_id <- which.max(comp$csize)

    tibble(
      market_class = mc,
      env = names(comp$membership[comp$membership == largest_id])
    )
  }) |>
    bind_rows()

  env_removed <- all_envs |>
    anti_join(env_keep, by = c("market_class", "env"))

  join_by_env_market <- stats::setNames(
    c("env", "market_class"),
    c(env_col, market_col)
  )

  dat_keep <- dat |>
    semi_join(env_keep, by = join_by_env_market)

  list(
    env_keep = env_keep,
    env_removed = env_removed,
    data = dat_keep,
    edges = net$edges,
    graph = graph_list
  )
}


#.................................................................................................
# Outlier detection
#...................................................................................................
# Four methods of outlier detection are used
# flags are generated and new dataframe is produced. It is upto the us to decalre a value outlier or not!

#' @export
outlier_detection <- function(data, env_col, trait_cols) {
  # --- Internal Helper Functions ---
  .flag_mad <- function(x) {
    if (sum(!is.na(x)) < 5) return(rep(0L, length(x)))
    z_mad <- abs(x - median(x, na.rm = TRUE)) / (mad(x, na.rm = TRUE) + 1e-9)
    as.integer(replace_na(z_mad > 3, FALSE))
  }

  .flag_tukey <- function(x) {
    if (sum(!is.na(x)) < 5) return(rep(0L, length(x)))
    x_nonmiss <- x[!is.na(x)]
    q1 <- quantile(x_nonmiss, 0.25, names = FALSE)
    q3 <- quantile(x_nonmiss, 0.75, names = FALSE)
    iqr <- q3 - q1
    
    lower <- q1 - 1.5 * iqr
    upper <- q3 + 1.5 * iqr
    
    as.integer(tidyr::replace_na(x < lower | x > upper, FALSE))
  }

  .flag_huber <- function(x) {
    if (sum(!is.na(x)) < 5) return(rep(0L, length(x)))
    z <- 0.6745 * (x - median(x, na.rm = TRUE)) / (mad(x, na.rm = TRUE) + 1e-9)
    as.integer(replace_na(abs(z) > 3, FALSE))
  }

  .flag_gesd <- function(x, grp = NULL) {
  flags <- rep(0L, length(x))
  valid_idx <- which(!is.na(x))
  n <- length(valid_idx)

  if (n < 10) return(flags)

  k <- if (n < 15) 1L else if (n < 25) 2L else 3L

  res <- tryCatch(
    withCallingHandlers(
      EnvStats::rosnerTest(x[valid_idx], k = k, alpha = 0.05),
      warning = function(w) {
        message("rosner warning in group ", grp, ": ", conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )

  if (!is.null(res) && any(res$all.stats$Outlier)) {
    out_in_valid <- res$all.stats$Obs.Num[res$all.stats$Outlier]
    flags[valid_idx[out_in_valid]] <- 1L
  }

  return(flags)
}

  # --- Main Logic ---
  
  existing_traits <- intersect(trait_cols, names(data))

  scored_data_all <- data |>
    group_by(across(all_of(env_col))) |>
    mutate(across(all_of(existing_traits),
                  list(md = .flag_mad, tk = .flag_tukey, hb = .flag_huber, gs = .flag_gesd),
                  .names = "{.col}_{.fn}")) |>  # create per-method flags for each trait
    mutate(across(all_of(existing_traits),
                  ~ rowSums(across(all_of(paste0(cur_column(), c("_md", "_tk", "_hb", "_gs"))))),
                  .names = "score_{.col}")) |>  # sum the 4 method flags into one score per trait
    ungroup()

  audit_df <- scored_data_all |>
    filter(if_any(starts_with("score_"), ~ . > 0))  # keep rows where any trait has any positive outlier score

  scored_data <- scored_data_all |>
    select(-ends_with("_md"), -ends_with("_tk"), -ends_with("_hb"), -ends_with("_gs"))  # drop method-wise flags only from full_data
  
  return(list(
    full_data = scored_data,
    audit_data = audit_df
  ))
}



## ......................................main trait QC
#' @export
run_trait_qc <- function(dat,
                         trait_cols = NULL,
                         #min_n_env_trait = NULL,
                         env_col = "ENV_ID",
                         geno_col = "GENOTYPE_ID",
                         year_col = "YEAR_ID",
                         loc_col = "LOCATION_ID") {

  .require_cols(dat, c(env_col, geno_col), call_name = "run_trait_qc")  # check required ID columns
  trait_names <- resolve_trait_cols(dat, trait_cols)  # resolve trait columns to process

  id_keep <- c(env_col, geno_col, year_col, loc_col)  # candidate ID/meta columns to carry along
  id_keep <- id_keep[id_keep %in% names(dat)]  # keep only columns that actually exist

  base_dat <- dat |>
    mutate(.row_id = row_number())  # add stable row ID for joining long/wide outputs

  qc_res <- outlier_detection(
    data = base_dat,
    env_col = env_col,
    trait_cols = trait_names
  )  # run environment-wise outlier scoring only

  score_cols <- paste0("score_", trait_names)  # expected score columns from outlier_detection
  score_cols <- score_cols[score_cols %in% names(qc_res$full_data)]  # keep only score columns that were created

  score_long <- qc_res$full_data |>
    select(.row_id, all_of(score_cols)) |>
    pivot_longer(
      cols = all_of(score_cols),
      names_to = "score_trait",
      values_to = "outlier_score"
    ) |>
    mutate(
      trait = sub("^score_", "", score_trait),
      outlier_score = if_else(is.na(outlier_score), 0L, outlier_score)
    ) |>
    select(.row_id, trait, outlier_score)  # convert score columns to long form by trait

  long_flags <- base_dat |>
    select(.row_id, all_of(c(id_keep, trait_names))) |>
    pivot_longer(
      cols = all_of(trait_names),
      names_to = "trait",
      values_to = "value"
    ) |>
    left_join(score_long, by = c(".row_id", "trait")) |>
    rename(
      env = all_of(env_col),
      genotype = all_of(geno_col)
    ) |>
    mutate(
      outlier_score = if_else(is.na(outlier_score), 0L, outlier_score),
      is_env_outlier = outlier_score > 0L,
      exclude = FALSE,
      value_clean = value
    )  # flag only; do not exclude or overwrite values

  if (year_col %in% names(dat)) {
    long_flags <- long_flags |>
      rename(year = all_of(year_col))  # standardize year column name if present
  }

  if (loc_col %in% names(dat)) {
    long_flags <- long_flags |>
      rename(location = all_of(loc_col))  # standardize location column name if present
  }

  flagged_data <- qc_res$full_data |>
    select(-.row_id)  # keep original data with added score_* columns

  audit_data <- qc_res$audit_data |>
    select(-.row_id)  # keep only rows with at least one non-zero outlier score

  list(
    long_flags = long_flags,
    flagged_data = flagged_data,
    clean_data = flagged_data,
    audit_data = audit_data,
    trait_names = trait_names
  )  # clean_data kept for backward compatibility; nothing is removed
}


############ internal worker for runall classes function
#' @export
.run_class_qc <- function(class_dat,
                          class_value,
                          trait_cols = NULL,
                          min_shared_genotypes = 2,
                          keep_largest_component = TRUE,
                          min_n_env_trait = 10
                          #mad_k = 6,
                          #dup_disagree_k = 7
                        ) {
  network <- keep_largest_env_component(
    dat = class_dat,
    min_shared_genotypes = min_shared_genotypes
  )

  analysis_data <- if (isTRUE(keep_largest_component)) network$data else class_dat

  qc <- run_trait_qc(
    dat = analysis_data,
    trait_cols = trait_cols,
    #min_n_env_trait = min_n_env_trait
    #mad_k = mad_k,
    #dup_disagree_k = dup_disagree_k
  )

  list(
    class_value = class_value,
    class_data = class_dat,
    analysis_data = analysis_data,
    network = network,
    qc = qc
  )
}




###------------------------------------------------------------
# Run one class
#------------------------------------------------------------
#' @export
run_one_class_qc <- function(prepared_dat,
                             class_value,
                             trait_cols = NULL,
                             min_shared_genotypes = 2,
                             keep_largest_component = TRUE,
                             min_n_env_trait = 10
                             #mad_k = 6,
                             #dup_disagree_k = 7
                             ) {
  .require_cols(prepared_dat, "MARKET_CLASS", call_name = "run_one_class_qc")

  class_value <- str_to_upper(str_squish(as.character(class_value)))

  class_dat <- prepared_dat |>
    filter(MARKET_CLASS == class_value)

  if (nrow(class_dat) == 0) {
    stop("No rows found for class: ", class_value, call. = FALSE)
  }

  .run_class_qc(
    class_dat = class_dat,
    class_value = class_value,
    trait_cols = trait_cols,
    min_shared_genotypes = min_shared_genotypes,
    keep_largest_component = keep_largest_component,
    min_n_env_trait = min_n_env_trait
    #mad_k = mad_k,
    #dup_disagree_k = dup_disagree_k
  )
}


# run all classes
run_all_class_qc <- function(prepared_dat,
                             trait_cols = NULL,
                             class_values = NULL,
                             min_shared_genotypes = 2,
                             keep_largest_component = TRUE,
                             min_n_env_trait = NULL
                             #mad_k = NULL,
                             #dup_disagree_k = NULL
                             ) {
  .require_cols(prepared_dat, "MARKET_CLASS", call_name = "run_all_class_qc")

  available_classes <- prepared_dat |>
    filter(!is.na(MARKET_CLASS), MARKET_CLASS != "") |>
    distinct(MARKET_CLASS) |>
    arrange(MARKET_CLASS) |>
    pull(MARKET_CLASS)

  if (is.null(class_values)) {
    class_values <- available_classes
  } else {
    class_values <- str_to_upper(str_squish(as.character(class_values)))
    class_values <- intersect(class_values, available_classes)
  }

  if (length(class_values) == 0) {
    stop("No valid class values were found in prepared_dat.", call. = FALSE)
  }

  split_data <- split(prepared_dat, prepared_dat$MARKET_CLASS, drop = TRUE)
  split_data <- split_data[class_values]

  by_class <- purrr::imap(
    split_data,
    ~ .run_class_qc(
      class_dat = .x,
      class_value = .y,
      trait_cols = trait_cols,
      min_shared_genotypes = min_shared_genotypes,
      keep_largest_component = keep_largest_component,
      min_n_env_trait = min_n_env_trait
      #mad_k = mad_k,
      #dup_disagree_k = dup_disagree_k
    )
  )

  list(
    class_values = class_values,
    by_class = by_class
  )
}



#########################################################################################################################################################################################
########################..............................................RUNNING AL THE FUNCTION IN ONE FUNCTION.......................................................................

# internal helper
.combine_all_classes_outputs <- function(all_class_res) {
  by_class <- all_class_res$by_class   # extract result of each class

  list(
    class_data = map_dfr(by_class, ~ .x$class_data, .id = "result_class" ),
    analysis_data = map_dfr(by_class, ~ .x$analysis_data, .id = "result_class"),
    audit_data = map_dfr(by_class, ~ .x$audit_data, .id = "result_class"),
    flagged_data = map_dfr(by_class, ~ .x$flagged_data, .id = "result_class"),
    long_flags = map_dfr(by_class, ~ .x$long_flags, .id = "result_class"),
    env_keep = map_dfr(by_class, ~ .x$env_keep, .id = "result_class"),
    env_remove = map_dfr(by_class, ~ .x$env_remove, .id = "result_class"),
    network_edges = map_dfr(by_class, ~ .x$network_edges, .id = "result_class"),

  )

}
#............................................................................................................
#### Main stage 2 analysis function which will actually do the QC
# ...........................................................................................................
#' @export
run_stage2Cleaning <-function(clean_dat,
                              trait_cols,
                              run_mode = c("all", "one"), # chose between "all" and "one"
                              class_value = NULL,
                              class_values = NULL,
                              class_col = "CLASS",
                              year_col = "YEARB",
                              loc_col = "LOCATION",
                              geno_col = "VAR",
                              drop_missing_class =TRUE,
                              drop_missing_genotype = TRUE,
                              min_shared_genotypes = 2,
                              keep_largest_component = TRUE,
                              min_n_env_trait = NULL,
                              make_combined_tables = TRUE) {
  
  run_mode <- match.arg(run_mode)

  prepare_dat <- prepare_stage2_input(
    clean_dat = clean_dat,
    class_col = class_col,
    year_col = year_col,
    loc_col = loc_col,
    geno_col = geno_col,
    drop_missing_class = drop_missing_class,
    drop_missing_genotype = drop_missing_genotype
  )

  if (run_mode == "one") {
    if (is.null(class_value) || length(class_value) != 1) {
      stop("For run_mod = 'one', supply exactly one class value.", call. = FALSE)
    }

    res <- run_one_class_qc(       # run one selected class
      prepared_dat = prepare_dat,
      class_value = class_value,
      trait_cols = trait_cols,
      min_shared_genotypes = min_shared_genotypes,
      keep_largest_component = keep_largest_component,
      min_n_env_trait = min_n_env_trait      
    )

    return(list(
      prepare_data = prepare_dat,
      result = res
    ))
  } 

  res <- run_all_class_qc(
    prepared_dat = prepare_dat,
    trait_cols = trait_cols,
    class_values = class_values,
    min_shared_genotypes = min_shared_genotypes,
    keep_largest_component = keep_largest_component,
    min_n_env_trait = min_n_env_trait
  )

  combined <- NULL
  if (isTRUE(make_combined_tables)) {
    combined = .combine_all_classes_outputs(res)  # build stacked tables in output
  }

  list(
    prepare_dat = prepare_dat,
    result = res,
    combined = combined

  )
}


# ------------------------------------------------------------
# Run stage-2 cleaning for one class and mask strong outliers
# ------------------------------------------------------------
# This helper wraps `run_stage2Cleaning(..., run_mode = "one")`
# and then replaces trait values with NA when all four outlier
# methods agree for that trait row (`score_* > outlier_score_cutoff`).
#' @export
process_outliers2NA <- function(resultStage2, trait_cols, outlier_score_cutoff = 3) {
  flagged_data <- resultStage2$result$qc$flagged_data
  score_cols <- grep("^score_", names(flagged_data), value = TRUE)
  
  missing_traits <- setdiff(trait_cols, names(flagged_data))
  if (length(missing_traits) > 0) {
    stop(
      paste("Missing trait columns in flagged_data:", paste(missing_traits, collapse = ", ")),
      call. = FALSE
    )
  }

  flagged_data_updated <- flagged_data
  
  for (score_col in score_cols) {
    trait_col <- sub("score_", "", score_col) # get the corresponding trait column name
    flagged_data_updated <- flagged_data_updated |>
      mutate(!!sym(trait_col) := if_else(!!sym(score_col) > outlier_score_cutoff, NA_real_, !!sym(trait_col)))
  }
  print("NA counts for each trait column before processing:")
  print(sapply(trait_cols, function(col) sum(is.na(flagged_data[[col]]))))
  print("NA counts for each trait column after processing:")
  print(sapply(trait_cols, function(col) sum(is.na(flagged_data_updated[[col]]))))
  print(paste("Total NA before:", sum(sapply(trait_cols, function(col) sum(is.na(flagged_data[[col]]))))))
  print(paste("Total NA after:", sum(sapply(trait_cols, function(col) sum(is.na(flagged_data_updated[[col]]))))))
  return(flagged_data_updated)
}
