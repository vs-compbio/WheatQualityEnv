## This script will import data from the excel file with multiple sheets and will do the initial cleanup

# box based optimization of code: imprting functions from packages
# box::use(
#   readxl[read_excel, excel_sheets],
#   dplyr[
#     mutate, rename_with, relocate, filter, select, across, any_of,
#     group_by, summarise, arrange, desc, n_distinct, pull, left_join,
#     if_else, recode, distinct
#   ],
#   purrr[map_dfr],
#   janitor[clean_names],
#   readr[parse_integer, parse_number, read_csv],
#   stringr[
#     str_extract, str_remove, str_squish, str_to_upper,
#     str_detect, word
#   ]
# )
box::use(
  ./sharedDeps[...]
)


# management condition markers ...............................................................
default_mgmt_terms <- c("IRR", "DRY", "FALLOW", "LATE", "ANNUAL")

# to edit location names to avoid duplications and missing envs...............................
default_location_map <- c(
  "LIND FALLOW"      = "LIND",
  "ABERDEEN"         = "ABERDEEN",
  "BONNERS FERRYCL"  = "BONNERS FERRY",
  "BOZEMAN DRY"      = "BOZEMAN",
  "BOZEMAN IRR"      = "BOZEMAN",
  "BURLEY IRR"       = "BURLEY",
  "COLFAX"           = "COLFAX",
  "CORVALLIS"        = "CORVALLIS",
  "CORVALLIS2X"      = "CORVALLIS",
  "CORVALLLIS"       = "CORVALLIS",
  "HERMISTON IRR"    = "HERMISTON",
  "HYSLOP"           = "CORVALLIS",
  "KASEBERGS"        = "KASEBERG",
  "LA GRANDE"        = "LAGRANDE",
  "MOSCOW"           = "MOSCOW",
  "NEZ PERCECL"      = "NEZPERCE",
  "PENDELTON"        = "PENDLETON",
  "PENDLETON2"       = "PENDLETON",
  "PENDLETON2X"      = "PENDLETON",
  "PULLMAN"          = "PULLMAN",
  "SIDNEY DRY"       = "SIDNEY",
  "SIDNEY IRR"       = "SIDNEY",
  "WALLA WALLA"      = "WALLA WALLA",
  "BENDLETON"        = "PENDLETON",
  "GEN"              = "GENESEE",
  "PUL"              = "PULLMAN",
  "MF"               = "MILTON",
  "KALAMATH FALLS"   = "KLAMATH FALLS"
)

# string formatting of column and valeus......................................................
normalize_named_vector <- function(x) {
  stats::setNames(
    stringr::str_to_upper(stringr::str_squish(unname(x))),
    stringr::str_to_upper(stringr::str_squish(names(x)))
  )
}

#............................................................................................
# function to read each sheet from the excel file
#.............................................................................................

read_one_sheet <- function(file, sheet_name, skip = 2) { ## reading one sheet and skipping first 2 rows
  read_excel(
    path = file,
    sheet = sheet_name,
    skip = skip,
    col_names = TRUE,
    col_types = "text"
  ) |>
    clean_names() |>
    rename_with(toupper) |>
    mutate(
      YEARB = parse_integer(as.character(sheet_name))
    )
}

#..........................................................................................
# function to import all the files and do row_binding to make one large dataframe
#.........................................................................................

read_all_sheets <- function(file, skip = 2) {
  sheets <- excel_sheets(file)
  map_dfr(sheets, ~ read_one_sheet(file, .x, skip = skip))
}

#..............................................................................................
# The supposed to be numeric columns became character. This will use a vector of colum names to make them numeric again. And will convert --
# -- missing values with unwanted symbols to NA
#...............................................................................................

coerce_numeric_columns <- function(df, numeric_cols = numeric_cols) {
  if (is.null(numeric_cols)) return(df)

  df |>
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(numeric_cols),
        \(x) readr::parse_number(as.character(x), na = c("", ".", "NA", "N/A", "-", "--"))
      )
    )
}

#.........................................................................................
# Reorder columns 
#.........................................................................................

#' @export
reorder_core_columns <- function(df) {
  core_order <- c("OBS", "YEAR", "YEARB", "CLASS", "LOCATION", "VAR", "ENV", "MTYPE")
  df |> relocate(any_of(core_order))
}

#........................................................................................
# Parse environment field
#.......................................................................................

#' @export
parse_env_fields <- function(df) {
  if (!"ENV" %in% names(df)) return(df)
  
  out <- df |>
    mutate(
      leading_n = str_extract(ENV, "^\\d+"),
      trailing_n = str_extract(ENV, "\\d+$"),
      LOCATIONEx = ENV |>
        str_remove("^\\d+") |>
        str_remove("\\d+$") |>
        str_squish(),
      LOCATIONEx = dplyr::na_if(LOCATIONEx, ""),
      trailing_n = if_else(str_detect(ENV, "^\\d+$"), NA_character_, trailing_n),
      leading_n = parse_integer(leading_n),
      trailing_n = parse_integer(trailing_n)
    )
  
  if ("LOCATION" %in% names(out)) {
    out <- out |> relocate(LOCATIONEx, trailing_n, leading_n, .after = LOCATION)
  }
  
  out
}
#......................................
# drops missing locations 
#......................................

drop_missing_locations <- function(df) {
  if (!"LOCATION" %in% names(df)) return(df)
  
  df |>
    filter(!is.na(LOCATION), str_squish(LOCATION) != "")
}

add_management_flag <- function(df, mgmt_terms = default_mgmt_terms) {
  if (!"LOCATION" %in% names(df)) return(df)
  
  mgmt_terms <- str_to_upper(mgmt_terms)
  
  df |>
    mutate(
      LOCATION = str_squish(LOCATION),
      last_token = word(LOCATION, -1),
      Management = if_else(
        str_to_upper(last_token) %in% mgmt_terms,
        str_to_upper(last_token),
        NA_character_
      )
    ) |>
    select(-last_token)
}

#........................................................................
# Standardize location names 
#........................................................................
#' @export
standardize_locations <- function(df, location_map = default_location_map) {
  if (!"LOCATION" %in% names(df)) return(df)
  
  location_map <- normalize_named_vector(location_map)
  
  df |>
    mutate(
      LOCATION = str_to_upper(str_squish(LOCATION)),
      LOCATION = recode(LOCATION, !!!location_map)
    )
}


#............................................................................
# Summarize location x year to generate report on how many years each location is represented
#............................................................................

#' @export
summarize_location_years <- function(df) {
  if (!all(c("LOCATION", "YEARB") %in% names(df))) {
    return(data.frame())
  }
  
  df |>
    group_by(LOCATION) |>
    summarise(
      n_years = n_distinct(YEARB),
      .groups = "drop"
    ) |>
    arrange(desc(n_years), LOCATION)
}

#..............................................................................
# read coordinates from coordinate files and standardize location names so that it can match the main dataframe
#.............................................................................

#' @export
read_coordinates <- function(coord_file) {
  read_csv(coord_file, show_col_types = FALSE) |>
    clean_names() |>
    rename_with(toupper) |>
    mutate(
      LOCATION = str_to_upper(str_squish(LOCATION))
    ) |>
    filter(!is.na(LATITUDE), !is.na(LONGITUDE)) |>
    distinct(LOCATION, .keep_all = TRUE)
}
#............................................................................
# Join coordinatess to the main data frame having trait data
#...........................................................................

#' @export
join_coordinates <- function(df, coord_df) {
  out <- df |>
    left_join(coord_df, by = "LOCATION")
  
  if (all(c("LOCATION", "Management", "LATITUDE", "LONGITUDE") %in% names(out))) {
    out <- out |>
      relocate(Management, LATITUDE, LONGITUDE, .after = LOCATION)
  }
  
  out |>
    filter(!is.na(LATITUDE), !is.na(LONGITUDE))
}

#...............................................................................
# (HELPER FUNCTION) Filter location x year to keep only those location which is represented by a minimum number of years in the data
#................................................................................

filter_locations_by_years <- function(df, min_years = 5, keep_rule = c("gt", "gte")) {
  keep_rule <- match.arg(keep_rule)
  
  location_years <- summarize_location_years(df)
  
  keep_locations <- if (keep_rule == "gt") {
    location_years |>
      filter(n_years > min_years) |>
      pull(LOCATION)
  } else {
    location_years |>
      filter(n_years >= min_years) |>
      pull(LOCATION)
  }
  
  df |> filter(LOCATION %in% keep_locations)
}

#................................................................................................................................................
#............................................................ MAIN DATA CLEANING FUNCTION....
# ................................................................................................................................................
#' @export
run_stage1Cleaning <- function(file,
                                coord_file = NULL,
                                skip = 2,
                                numeric_cols = numeric_cols,
                                min_years = 5,
                                keep_rule = "gt",
                                location_map = default_location_map,
                                mgmt_terms = default_mgmt_terms) {
  
  data_clean <- read_all_sheets(file, skip = skip) |>
    coerce_numeric_columns(numeric_cols = numeric_cols) |>
    reorder_core_columns() |>
    parse_env_fields() |>
    drop_missing_locations() |>
    add_management_flag(mgmt_terms = mgmt_terms) |>
    standardize_locations(location_map = location_map)
  
  location_years <- summarize_location_years(data_clean)
  
  if (!is.null(min_years)) {
    data_clean <- filter_locations_by_years(
      data_clean,
      min_years = min_years,
      keep_rule = keep_rule
    )
  }
  
  unmatched_locations <- character(0)
  
  if (!is.null(coord_file)) {
    coord_df <- read_coordinates(coord_file)
    
    unmatched_locations <- setdiff(
      sort(unique(data_clean$LOCATION)),
      sort(unique(coord_df$LOCATION))
    )
    
    data_clean <- join_coordinates(data_clean, coord_df)
  }
  
  list(
    data = data_clean,
    location_years = location_years,
    unmatched_locations = unmatched_locations
  )
}
