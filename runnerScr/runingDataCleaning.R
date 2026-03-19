############# RUNNIGN THE dATA CLEANING STAGE 1 and 2 
box::purge_cache()  
box::use(
  mod/sharedDeps[...],
  mod/dataCleaning1[...],
  mod/dataCleaning2[...]
)

numeric_cols <- c(
  "TWT", "WPROT", "FYELD", "BKFYELD", "MSCOR", "FASH", "FPROT",
  "SKHRD", "SKWT", "SKSIZE", "CODI", "CAVOL", "FSV", "MABS",
  "BABS", "MTIME", "LVOL", "PVOL", "BCRGR", "FSDS", "FSR_W",
  "FSR_L", "FSR_S", "FSR_C", "MP_TIME", "MP_W2", "MP_HT", "MP_W"
)

trait_cols <- numeric_cols

########..................................................... Data Cleaning Stage 1
resultStage1 <- run_stage1Cleaning(
  file = "./data/raw_csv/Data1997to2024.xlsx",
  coord_file = "./data/raw_csv/coordinatesFile2col.csv",
  skip = 2,
  numeric_cols = numeric_cols,  # kept from your original script
  min_years = 0,
  keep_rule = "gt"                # keeps locations with > 5 years
)

# # save 3 component sof the results
# writexl::write_xlsx(result$data, "./data/processed/wheat_quality_cleaned_stage1.xlsx")
# writexl::write_xlsx(result$location_years, "./output/final/location_year_counts_stage1.xlsx")
# writexl::write_xlsx(as.data.frame(result$unmatched_locations), "./output/final/unmatcheFromStage1Cleaning.xlsx")

# count the number of rows in each market class
market_class_counts <- cleandatStage1 %>%
  group_by(CLASS) %>%
  summarise(count = n()) %>%
  arrange(desc(count))


########..................................................... Data Cleaning Stage 2 : SWW market class
cleandatStage1 <- resultStage1$data
resultStage2SWW <- run_stage2Cleaning(
  clean_dat = cleandatStage1,
  trait_cols = trait_cols,
  run_mode = "one",
  class_value = "SWW",
  min_shared_genotypes = 2,
  #min_n_env_trait = 10,
  keep_largest_component = TRUE
)

# MAsking outlier values fo reach trait by converting them to NA
cleanData_noOutliers_SWW <- process_outliers2NA(resultStage2SWW, trait_cols, 3)

# count the total datapoitns across the trait_cols excluding NAs
total_datapoints_SWW <- cleanData_noOutliers_SWW %>%
  select(any_of(trait_cols)) %>%
  summarise(across(everything(), ~ sum(!is.na(.)))) %>%
  pivot_longer(everything(), names_to = "trait", values_to = "non_na_count")

########..................................................... 
# run the above code for each market class separately
#join the total datapoints for all market classes into one dataframe
cleanedData_all_classes <- bind_rows(
  cleanData_noOutliers_SWW,
  cleanData_noOutliers_HRW,
  cleanData_noOutliers_HWW,
  cleanData_noOutliers_CLUB,
  cleanData_noOutliers_SWS,
  cleanData_noOutliers_HRS,
  cleanData_noOutliers_HWS,
)

# remove all columns where colnames are starting with score_
cleanedData_all_classes <- cleanedData_all_classes %>%
  select(-starts_with("score_"))


