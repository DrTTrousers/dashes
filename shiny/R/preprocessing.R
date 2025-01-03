# copied from SQLRender, so we don't need to include this dependency (and rJava)
snakeCaseToCamelCase <- function(string) {
  string <- tolower(string)
  for (letter in letters) {
    string <- gsub(paste("_", letter, sep = ""), toupper(letter), string)
  }
  string <- gsub("_([0-9])", "\\1", string)
  return(string)
}

# label cdm function: Assign 'IQVIA DA Germany' label to cdm name
labelCDM <- function(df) {
  if ("cdm_name" %in% colnames(df)) {
    df <- df %>% mutate(cdm_name = case_when(
      cdm_name == "German Disease Analyzer 202312" ~
        "IQVIA DA Germany",
      TRUE ~ cdm_name))
  }

  return(df)
}



# load data functions

loadFile <- function(file, folder) {
  message("loading file:", file)
  tableName <- gsub(".csv$", "", file)
  camelCaseName <- snakeCaseToCamelCase(tableName)
  data <- read_csv(file.path(folder, file), col_types = cols(.default = "c"),
                   guess_max = 1e7, locale = locale(encoding = "UTF-8"))
  data <- labelCDM(data)
  assign(camelCaseName, data, envir = .GlobalEnv)
  invisible(NULL)
}

# Loading CSV files from /data folder: --------------------------------------
dataFolder <- here("shiny/data")
csvFiles <- list.files(dataFolder, pattern = "*.csv", full.names = TRUE)

lapply(csvFiles, function(file) {
  loadFile(basename(file), folder = dataFolder)
})



# dataFolder <- here::here("shiny/data")
#
#
# loadDatabaseResults <- function(dataFolder,dbName){
#
#   message("Loading results from ",dataFolder," and dbName: ",dbName)
#   # label cdm function
#   labelCDM <- function(df) {
#     if ("cdm_name" %in% colnames(df)) {
#       df <- df %>% mutate(cdm_name = case_when(
#         cdm_name == "German Disease Analyzer 202312" ~ "IQVIA DA Germany",
#         .default = cdm_name))
#     }
#
#     return(df)
#   }
#
#   # load data functions
#
#   loadFile <- function(file, folder) {
#     message("loading file:", file)
#     #tableName <- gsub(".csv$", "", file)
#     tableName <- gsub(paste0("_",dbName,".csv$"), "", file)
#     camelCaseName <- snakeCaseToCamelCase(tableName)
#     encoding <- guess_encoding(file.path(folder, file))[1,]
#     data <- read_csv(file.path(folder, file), col_types = cols(.default = "c"),
#                      guess_max = 1e7,
#                      locale = locale(encoding = encoding$encoding)#locale = locale(encoding = "UTF-8")
#     )
#     data <- labelCDM(data)
#     assign(camelCaseName, data, envir = .GlobalEnv)
#     invisible(NULL)
#   }
#
#   loadCSVFiles <- function(dataFolder,pattern){
#     message(glue("----> Loading files from {dataFolder}"))
#
#     csvFiles <- list.files(dataFolder, pattern = pattern, full.names = TRUE,recursive = F)
#
#     lapply(csvFiles, function(file) {
#       loadFile(basename(file), folder = dataFolder)
#     })
#
#   }



  # load csv files

  # csvFilesGermany <- list.files(here::here(dataFolder,"IQVIA_DA_Germany"), pattern = "IQVIA_DA_Germany.csv", full.names = TRUE,recursive = F)
  # csvFilesIPCI <- list.files(dataFolder, pattern = "IPCI.csv", full.names = TRUE)

  #for(folder in list.files(dataFolder)){

  #message("---Folder:",folder,"--dbName:",dbName)
  # loadCSVFiles(dataFolder=here::here(dataFolder,dbName),pattern=paste0(dbName,".csv"))
  #}



#   addCohortLabel <- function(df){
#
#     var_name <- deparse(substitute(df))
#
#     df <- df |> mutate(outcome_cohort_name=case_when(
#       grepl("NewUserCohortRecurrentFalls",var_name) ~ "New drug user with recurrent falls",
#       grepl("NewUserCohortWithoutFalls",var_name) ~ "New drug users without recurrent falls",
#       grepl("RecurrentFallsCohort",var_name) ~ "With recurrent falls",
#       grepl("DrugsRecurrentFallsObj3",var_name) ~ "New drug users with recurrent falls",
#       grepl("RecurrentFallsObj1",var_name) ~ "With recurrent falls",
#       grepl("NewUserWithoutRecurrentFallsObj6",var_name) ~ "New drug users without recurrent falls",
#       grepl("NewUserRecurrentFallsObj6",var_name) ~ "New drug users with recurrent falls",
#       grepl("DrugUseRecurrentFallsObj4",var_name) ~ "Drug use recurrent falls cohort",
#       grepl("DeathCohort",var_name) ~ "Death cohort recurrent falls",
#       grepl("RecurrentFallsSurvival",var_name) ~ "Survival cohort recurrent falls",
#       grepl("RecurrentFallsObj1",var_name) ~ "Demographics recurrent falls cohort",
#       grepl("DrugsRecurrentFallsObj3",var_name) ~ "Demographics new users with recurrent falls",
#       grepl("DrugUseRecurrentFallsObj3",var_name) ~ "With recurrent falls",
#       grepl("DrugUseWithoutRecurrentFallsObj3",var_name) ~ "Without recurrent falls",
#       grepl("drugProductNewUserFallsObj6",var_name) ~ "With recurrent falls",
#       grepl("drugProductNewUserWithoutRecurrentFallsObj6",var_name) ~ "Without recurrent falls"
#
#     ))
#
#     return(df)
#   }
#
#   addCohortNameLabel <- function(df){
#
#     var_name <- deparse(substitute(df))
#
#     df <- df |> mutate(cohort_name=case_when(
#       grepl("incidenceDrugUseRecurrentFallsObj4",var_name) ~ "With recurrent falls",
#       grepl("incidenceDrugUseWithoutRecurrentFallsObj4",var_name) ~ "Without recurrent falls",
#       grepl("DrugUseRecurrentFallsObj3",var_name) ~ "With recurrent falls",
#       grepl("DrugUseWithoutRecurrentFallsObj3",var_name) ~ "Without recurrent falls"
#     ))
#
#     return(df)
#   }
#
#   cohhortSettingsAll <- rbind(data.frame(cohort_definition_id = "1111",cohort_name ="Recurrent falls",gap_era=NA,prior_use_washout=NA),
#                               cohortSettingsDrugsAll) |> dplyr::select(cohort_definition_id,cohort_name)
#
#   addCohortNameFromID <- function(df){
#     df <- left_join(df, cohhortSettingsAll , by="cohort_definition_id") |>
#       mutate(cohort_name = if_else(cohort_definition_id=="1111",outcome_cohort_name,cohort_name))
#     return(df)
#   }
#
#   addCDMLabel <- function(df){
#     # var_name <- deparse(substitute(df))
#     # df <- df |> mutate(cdm_name = case_when(
#     #   grepl("IqviaDaGermany",var_name) ~ "IQVIA DA Germany", .default = cdm_name
#     # ))
#
#     df <- df |> mutate(cdm_name=dbName)
#
#     return(df)
#   }
#
#   # Concat Databases to one set of tables -----------------------------------------------------------
#
#   # Prepare database details (snapshot.csv) tables: ----
#   databaseDetailsALL <- cdmSnapshot
#
#   # Prepare attrition tables:
#   attritionTableAll <- rbind(attritionRecurrentFallsCohort |> addCohortLabel() |> addCDMLabel(),
#                              attritionNewUserCohortRecurrentFalls |> addCohortLabel() |> addCDMLabel(),
#                              attritionNewUserCohortWithoutFalls |> addCohortLabel() |> addCDMLabel(),
#                              attritionRecurrentFallsSurvivalCohort |> addCohortLabel() |> addCDMLabel(),
#                              attritionDeathCohort |> addCohortLabel() |> addCDMLabel()) |> addCohortNameFromID()
#
#
#   # Prepare demographics tables: ----
#   demographicsAll <- rbind(
#     demographicsDrugsRecurrentFallsObj3 |> addCohortLabel() |> addCDMLabel(),
#     demographicsRecurrentFallsObj1 |> addCohortLabel() |> addCDMLabel()
#   )
#
#   # Objective 1: Prepare patient-level characteristics tables: ----
#   # Patient-level characterisation, recurrent falls cohort in terms of
#   # risk factors and comedications:
#   if(dbName == "IQVIA_DA_Germany"){
#     patlevelcharRecurrentFallsObj1All <- rbind(patlevelcharRecurrentFallsObj1 |> mutate(healthcare_setting="all"),
#                                                patlevelcharRecurrentFallsObj1Gp |> mutate(healthcare_setting="Primary-care (GP)"),
#                                                patlevelcharRecurrentFallsObj1Nongp |> mutate(healthcare_setting="Secondary-care (non-GP)")) |>
#       addCDMLabel() |>
#       mutate(time_window=case_when(grepl("0 to 0",additional_level) ~ "0 to 0",
#                                    grepl("-365 to -1",additional_level) ~ "-365 to -1"))
#
#
#     # Prepare lscConditions tables:
#     # Comorbidities cohort with recurrent falls - objective 1
#     lscConditionsAll <- rbind(lscconditionsRecurrentFallsObj1 |> mutate(healthcare_setting="all"),
#                               lscconditionsRecurrentFallsObj1Gp |> mutate(healthcare_setting="Primary-care (GP)"),
#                               lscconditionsRecurrentFallsObj1Nongp |> mutate(healthcare_setting="Secondary-care (non-GP)")
#     ) |> addCDMLabel()
#
#     # lscDrugs (comedications), recurrent falls cohort
#     lscDrugExposureAll_obj1 <- rbind(lscdrugsRecurrentFallsObj1 |> mutate(healthcare_setting="all"),
#                                      lscdrugsRecurrentFallsObj1Gp |> mutate(healthcare_setting="Primary-care (GP)"),
#                                      lscdrugsRecurrentFallsObj1Nongp |> mutate(healthcare_setting="Secondary-care (non-GP)")
#     ) |> addCDMLabel()
#
#   }else{
#
#     patlevelcharRecurrentFallsObj1All <- patlevelcharRecurrentFallsObj1 |> mutate(healthcare_setting="all") |>
#       addCDMLabel() |>
#       mutate(time_window=case_when(grepl("0 to 0",additional_level) ~ "0 to 0",
#                                    grepl("-365 to -1",additional_level) ~ "-365 to -1"))
#
#     # Prepare lscConditions tables:
#     # Comorbidities cohort with recurrent falls - objective 1
#     lscConditionsAll <- lscconditionsRecurrentFallsObj1 |> mutate(healthcare_setting="all") |> addCDMLabel()
#
#     # lscDrugs (comedications), recurrent falls cohort
#     lscDrugExposureAll_obj1 <- lscdrugsRecurrentFallsObj1 |> mutate(healthcare_setting="all") |> addCDMLabel()
#
#   }
#
#
#
#   # Objective 2: Prepare survival tables -----
#   survivalAllObj2 <- rbind(
#     survivalRecurrentFallsOverallObj2 |> addCDMLabel(),
#     survivalRecurrentFallsYear1Obj2 |> addCDMLabel(),
#     survivalRecurrentFallsYear3Obj2 |> addCDMLabel(),
#     survivalRecurrentFallsYear5Obj2 |> addCDMLabel()
#   ) |> dplyr::select(-`CDM name`) |> relocate(cdm_name)
#
#   colnames(survivalAllObj2) <- c("cdm_name","cohort","outcome_name","number_records","number_events","Median survival (95% CI)","Restricted mean survival (SE)","follow_up")#
#
#   survivalAllProbabilities <- rbind(survivalObjectRecurrentFallsOverallObj2 |> mutate(result_id = "1") |> addCDMLabel(),
#                                     survivalObjectRecurrentFallsYear1Obj2 |> mutate(result_id = "2") |> addCDMLabel(),
#                                     survivalObjectRecurrentFallsYear3Obj2 |> mutate(result_id = "3") |> addCDMLabel(),
#                                     survivalObjectRecurrentFallsYear5Obj2 |> mutate(result_id ="4") |> addCDMLabel()
#   )
#
#
#   # Objective 3: Prepare prevalence tables: -----
#
#   prevSeperateProductsAll <- rbind(
#     prevalencePeriodDrugUseRecurrentFallsObj3 |>  addCohortNameLabel() |>  addCDMLabel() ,
#     prevalencePeriodDrugUseWithoutRecurrentFallsObj3 |> addCohortNameLabel() |>  addCDMLabel()
#   )
#
#
#   # Objective 4: Prepare incidence tables: -----
#   incSeperateProductsAll <- rbind(
#     incidenceDrugUseRecurrentFallsObj4 |>  addCohortNameLabel() |>  addCDMLabel() ,
#     incidenceDrugUseWithoutRecurrentFallsObj4 |> addCohortNameLabel() |>  addCDMLabel()
#   )
#
#
#   # Objective 5: Prepare summary substances new users with recurrent falls tables: -----
#   drugSubstancesTable <- summarySubstancesNewUserCohortRecurrentFallsObj5 |> addCDMLabel()
#
#   # Prepare lscDrugs, Comedications new users with recurrent falls:
#   lscDrugExposureTable_newUsersObj5 <- lscdrugsNewUserCohortRecurrentFallsObj5 |> addCDMLabel() # Obj5
#
#
#   # Objective 6: Prepare drug duration tables: ----
#   drugDurationAll <- rbind(
#     drugutilisationNewUserRecurrentFallsObj6 |> addCohortLabel() |> addCDMLabel(), # Drug duration recurrent falls
#     drugutilisationNewUserWithoutRecurrentFallsObj6 |> addCohortLabel() |> addCDMLabel() # Drug duration without recurrent falls
#   ) |> mutate(estimate_value = as.numeric(estimate_value))
#
#   # Product names with details on strength, formulation and volume:
#   # Note. include files: drug_product_new_user_falls_obj6_IQVIA_DA_Germany.csv
#   productNamesTable <- rbind(drugProductNewUserFallsObj6 |> addCDMLabel() |> addCohortLabel(),
#                              drugProductNewUserWithoutRecurrentFallsObj6 |> addCDMLabel() |> addCohortLabel()) |>
#     mutate(estimate_value = if_else(estimate_value=="<5",-5, suppressWarnings(as.numeric(estimate_value)))) |>
#     mutate_at(vars(one_of(c("estimate_value"))), function(x) as.numeric(x))
#
#
#
#   results <- list("databaseDetailsALL"=databaseDetailsALL,
#                   "attritionTableAll"=attritionTableAll,
#                   "demographicsAll" = demographicsAll,
#                   "patlevelcharRecurrentFallsObj1All" = patlevelcharRecurrentFallsObj1All,
#                   "lscConditionsAll" =lscConditionsAll,
#                   "lscDrugExposureAll_obj1" = lscDrugExposureAll_obj1,
#                   "survivalAllObj2"=survivalAllObj2,
#                   "survivalObjectsObj2"=survivalAllProbabilities,
#                   "prevSeperateProductsAll"=prevSeperateProductsAll,
#                   "incSeperateProductsAll"=incSeperateProductsAll,
#                   "drugSubstancesTable"=drugSubstancesTable,
#                   "lscDrugExposureTable_newUsersObj5"=lscDrugExposureTable_newUsersObj5,
#                   "drugDurationAll"=drugDurationAll,
#                   "productNamesTable"=productNamesTable,
#                   "lsccomorbiditiesNewUserCohortRecurrentFallsObj5"=lsccomorbiditiesNewUserCohortRecurrentFallsObj5)
#
#   names(results) <- paste0(names(results),"_",dbName)
#
#
#   return(results)
#
# }
#
#
# results_IQVIA_DA_Germany <- loadDatabaseResults(dataFolder = dataFolder, dbName = "IQVIA_DA_Germany")
# results_SIDIAP <- loadDatabaseResults(dataFolder = dataFolder, dbName = "SIDIAP")
# results_FinOMOP_HILMO <- loadDatabaseResults(dataFolder = dataFolder, dbName = "FinOMOP_HILMO")
# results_CPRD_GOLD <- loadDatabaseResults(dataFolder = dataFolder, dbName = "CPRD_GOLD")
# results_NAJS <- loadDatabaseResults(dataFolder = dataFolder, dbName = "NAJS")
#
# # Processed tables:
#
# databaseDetailsTable <- rbind(results_IQVIA_DA_Germany$databaseDetailsALL_IQVIA_DA_Germany,
#                               results_SIDIAP$databaseDetailsALL_SIDIAP,
#                               results_FinOMOP_HILMO$databaseDetailsALL_FinOMOP_HILMO,
#                               results_CPRD_GOLD$databaseDetailsALL_CPRD_GOLD,
#                               results_NAJS$databaseDetailsALL_NAJS)
#
# attritionTable <- rbind(results_IQVIA_DA_Germany$attritionTableAll_IQVIA_DA_Germany,
#                         results_SIDIAP$attritionTableAll_SIDIAP,
#                         results_FinOMOP_HILMO$attritionTableAll_FinOMOP_HILMO,
#                         results_CPRD_GOLD$attritionTableAll_CPRD_GOLD,
#                         results_NAJS$attritionTableAll_NAJS)
#
# demographicsTable <- rbind(results_IQVIA_DA_Germany$demographicsAll_IQVIA_DA_Germany,
#                            results_SIDIAP$demographicsAll_SIDIAP,
#                            results_FinOMOP_HILMO$demographicsAll_FinOMOP_HILMO,
#                            results_CPRD_GOLD$demographicsAll_CPRD_GOLD,
#                            results_NAJS$demographicsAll_NAJS
# )
#
# charIndicationsTable <- rbind(results_IQVIA_DA_Germany$patlevelcharRecurrentFallsObj1All_IQVIA_DA_Germany,
#                               results_SIDIAP$patlevelcharRecurrentFallsObj1All_SIDIAP,
#                               results_FinOMOP_HILMO$patlevelcharRecurrentFallsObj1All_FinOMOP_HILMO,
#                               results_CPRD_GOLD$patlevelcharRecurrentFallsObj1All_CPRD_GOLD,
#                               results_NAJS$patlevelcharRecurrentFallsObj1All_NAJS) # Obj1
#
# lscConditionsTable <- rbind(results_IQVIA_DA_Germany$lscConditionsAll_IQVIA_DA_Germany,
#                             results_SIDIAP$lscConditionsAll_SIDIAP,
#                             results_FinOMOP_HILMO$lscConditionsAll_FinOMOP_HILMO,
#                             results_CPRD_GOLD$lscConditionsAll_CPRD_GOLD,
#                             results_NAJS$lscConditionsAll_NAJS
# ) # Obj1
#
# lscDrugExposureTable <- rbind(results_IQVIA_DA_Germany$lscDrugExposureAll_obj1_IQVIA_DA_Germany, #Obj1
#                               results_SIDIAP$lscDrugExposureAll_obj1_SIDIAP,
#                               results_FinOMOP_HILMO$lscDrugExposureAll_obj1_FinOMOP_HILMO,
#                               results_CPRD_GOLD$lscDrugExposureAll_obj1_CPRD_GOLD,
#                               results_NAJS$lscDrugExposureAll_obj1_NAJS)
#
# survivalAll <- rbind(results_IQVIA_DA_Germany$survivalAllObj2_IQVIA_DA_Germany,
#                      results_SIDIAP$survivalAllObj2_SIDIAP,
#                      results_FinOMOP_HILMO$survivalAllObj2_FinOMOP_HILMO,
#                      results_CPRD_GOLD$survivalAllObj2_CPRD_GOLD,
#                      results_NAJS$survivalAllObj2_NAJS) #Obj2
#
# survivalObjectsAll <- rbind(results_IQVIA_DA_Germany$survivalObjectsObj2_IQVIA_DA_Germany,
#                             results_SIDIAP$survivalObjectsObj2_SIDIAP,
#                             results_FinOMOP_HILMO$survivalObjectsObj2_FinOMOP_HILMO,
#                             results_CPRD_GOLD$survivalObjectsObj2_CPRD_GOLD,
#                             results_NAJS$survivalObjectsObj2_NAJS) |>
#   dplyr::rename(follow_up =`Follow up`)  #Obj2
#
# prevSeperateProductsTable <- rbind(results_IQVIA_DA_Germany$prevSeperateProductsAll_IQVIA_DA_Germany ,
#                                    results_SIDIAP$prevSeperateProductsAll_SIDIAP,
#                                    results_FinOMOP_HILMO$prevSeperateProductsAll_FinOMOP_HILMO,
#                                    results_CPRD_GOLD$prevSeperateProductsAll_CPRD_GOLD,
#                                    results_NAJS$prevSeperateProductsAll_NAJS |> filter(as.Date(prevalence_start_date) >= as.Date("2017-01-01")) # Data from NAJS is annotated from 2017
# ) # Obj3
#
# incSeperateProductsTable <- rbind(results_IQVIA_DA_Germany$incSeperateProductsAll_IQVIA_DA_Germany,
#                                   results_SIDIAP$incSeperateProductsAll_SIDIAP,
#                                   results_FinOMOP_HILMO$incSeperateProductsAll_FinOMOP_HILMO,
#                                   results_CPRD_GOLD$incSeperateProductsAll_CPRD_GOLD,
#                                   results_NAJS$incSeperateProductsAll_NAJS |> filter(as.Date(incidence_start_date) >= as.Date("2017-01-01")) # Data from NAJS is annotated from 2017
# ) #Obj4
#
# lscDrugExposureTable_newUsersObj5All <- rbind(results_IQVIA_DA_Germany$lscDrugExposureTable_newUsersObj5_IQVIA_DA_Germany,
#                                               results_SIDIAP$lscDrugExposureTable_newUsersObj5_SIDIAP,
#                                               results_FinOMOP_HILMO$lscDrugExposureTable_newUsersObj5_FinOMOP_HILMO,
#                                               results_CPRD_GOLD$lscDrugExposureTable_newUsersObj5_CPRD_GOLD,
#                                               results_NAJS$lscDrugExposureTable_newUsersObj5_NAJS
# ) # # Obj5
#
# lsccomorbiditiesNewUserCohortRecurrentFallsObj5All <- rbind(results_IQVIA_DA_Germany$lsccomorbiditiesNewUserCohortRecurrentFallsObj5_IQVIA_DA_Germany,
#                                                             results_SIDIAP$lsccomorbiditiesNewUserCohortRecurrentFallsObj5_SIDIAP,
#                                                             results_FinOMOP_HILMO$lsccomorbiditiesNewUserCohortRecurrentFallsObj5_FinOMOP_HILMO,
#                                                             results_CPRD_GOLD$lsccomorbiditiesNewUserCohortRecurrentFallsObj5_CPRD_GOLD,
#                                                             results_NAJS$lsccomorbiditiesNewUserCohortRecurrentFallsObj5_NAJS
# ) |>
#   mutate(estimate_value = if_else(estimate_value=="<5",-5, suppressWarnings(as.numeric(estimate_value)))) |>
#   mutate_at(vars(one_of(c("estimate_value"))), function(x) as.numeric(x)) # Obj5
#
# drugSubstancesTable <- rbind(results_IQVIA_DA_Germany$drugSubstancesTable_IQVIA_DA_Germany,
#                              results_SIDIAP$drugSubstancesTable_SIDIAP,
#                              results_FinOMOP_HILMO$drugSubstancesTable_FinOMOP_HILMO,
#                              results_CPRD_GOLD$drugSubstancesTable_CPRD_GOLD,
#                              results_NAJS$drugSubstancesTable_NAJS) #(summary substances ) # Obj5
#
# drugDurationTable <- rbind(results_IQVIA_DA_Germany$drugDurationAll_IQVIA_DA_Germany,
#                            results_SIDIAP$drugDurationAll_SIDIAP,
#                            results_FinOMOP_HILMO$drugDurationAll_FinOMOP_HILMO,
#                            results_CPRD_GOLD$drugDurationAll_CPRD_GOLD,
#                            results_NAJS$drugDurationAll_NAJS) # Obj6
#
# productNamesTable <- rbind(results_IQVIA_DA_Germany$productNamesTable_IQVIA_DA_Germany,
#                            results_SIDIAP$productNamesTable_SIDIAP,
#                            results_FinOMOP_HILMO$productNamesTable_FinOMOP_HILMO,
#                            results_CPRD_GOLD$productNamesTable_CPRD_GOLD,
#                            results_NAJS$productNamesTable_NAJS) #Obj6
#
#
#
