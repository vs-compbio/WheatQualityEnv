## This script will import data from the excel file with multiple sheets and will do the initial cleanup




default_numeric_idx <- c(13:40)
default_mgmt_terms <- c("IRR", "DRY", "FALLOW", "LATE", "ANNUAL")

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
