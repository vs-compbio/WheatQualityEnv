## This script will import data from the excel file with multiple sheets and will do the initial cleanup



# select columns which are supposed to have numeric values
default_numeric_idx <- c(10:40)

# management condition markers
default_mgmt_terms <- c("IRR", "DRY", "FALLOW", "LATE", "ANNUAL")

# to edit location names to avoid duplications and missing envs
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

# string formatting of column and valeus
normalize_named_vector <- function(x) {
  stats::setNames(
    stringr::str_to_upper(stringr::str_squish(unname(x))),
    stringr::str_to_upper(stringr::str_squish(names(x)))
  )
}

# function to read each sheet from th excel file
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

# function to import all the files and do row_binding to make one large dataframe
read_all_sheets <- function(file, skip = 2) {
  sheets <- excel_sheets(file)
  map_dfr(sheets, ~ read_one_sheet(file, .x, skip = skip))
}


# 