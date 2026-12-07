# Copyright 2026 European Medicines Agency
#
# This software is developed by the DARWIN EU Coordination Centre
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# This study code contains unmodified open source dependencies. 

# load packages -----
library(shiny)
library(shinydashboard)
library(dplyr)
library(readr)
library(here)
library(stringr)
library(PatientProfiles)
library(DT)
library(shinycssloaders)
library(shinyWidgets)
library(gt)
library(CohortSurvival)
library(scales)
library(kableExtra)
library(tidyr)
library(stringr)
# library(TreatmentPatterns)
library(ggplot2)

# functions ----
nice.num3<-function(x) {
  trimws(format(x,
                big.mark=",", nsmall = 3, digits=3, scientific=FALSE))}
nice.num1<-function(x) {
  trimws(format(round(x,2),
                big.mark=",", nsmall = 1, digits=1, scientific=FALSE))}
nice.num.count<-function(x) {
  trimws(format(x,
                big.mark=",", nsmall = 0, digits=1, scientific=FALSE))}

rename_db <- function(result){
  result<- result %>%
    mutate(cdm_name = recode(cdm_name, 
                             'Clinical DataWarehouse Bordeaux University Hospital' = 'CDWBordeaux', 
                             "German Disease Analyzer" = "IQVIA DA Germany",
                             "Institut Municipal Assistència Sanitària Information System" = "IMASIS",
                             "Netherlands Cancer Registry" = "NCR",
                             "Estonian_Biobank,_University_Tartu" = "EBB"))
  if("strata_level" %in% colnames(result)){
    result<- result %>%
      mutate(strata_level = if_else(strata_level == "70 to 150",
                                 ">=70", strata_level))
    
  }
  if("variable_level" %in% colnames(result)){
    result<- result %>%
      mutate(variable_level = if_else(variable_level == "70 to 150",
                                    ">=70", variable_level))
    
  }  
  
  
  
  result
  
}
# read results from data folder ----
results<-list.files(here("data"), full.names = TRUE)

# cdm snapshot ------
cdm_snapshot_files<-results[stringr::str_detect(results, ".csv")]
cdm_snapshot_files<-results[stringr::str_detect(results, "cdm_snapshot")]
cdm_snapshot <- list()
for(i in seq_along(cdm_snapshot_files)){
  cdm_snapshot[[i]]<-readr::read_csv(cdm_snapshot_files[[i]], 
                                     show_col_types = FALSE) %>% 
    select("cdm_name", "person_count", "observation_period_count" ,
           "vocabulary_version")
}
cdm_snapshot <- dplyr::bind_rows(cdm_snapshot)
cdm_snapshot <- rename_db(cdm_snapshot)
cdm_snapshot <- cdm_snapshot %>% 
  mutate(person_count = nice.num.count(person_count), 
         observation_period_count = nice.num.count(observation_period_count)) %>% 
  rename("Database name" = "cdm_name",
         "Persons in the database" = "person_count",
         "Number of observation periods" = "observation_period_count",
         "OMOP CDM vocabulary version" = "vocabulary_version")

# cohort_attrition ------
cohort_attrition_files<-results[stringr::str_detect(results, ".csv")]
cohort_attrition_files<-results[stringr::str_detect(results, "cohort_attrition")]
cohort_attrition <- list()
for(i in seq_along(cohort_attrition_files)){
  cohort_attrition[[i]]<-readr::read_csv(cohort_attrition_files[[i]], 
                                     show_col_types = FALSE)
}
cohort_attrition <- dplyr::bind_rows(cohort_attrition) %>%
  filter(reason != "Qualifying initial records")

cohort_attrition <- rename_db(cohort_attrition)


cohort_attrition_1 <- cohort_attrition %>% 
  filter(cohort_name == "Multiple myeloma (365 days prior observation)") %>% 
  filter(reason %in%  c("MM cohort", "No prior diagnosis of cancer",
                        "Year of prior observation"))
cohort_attrition_2 <- cohort_attrition %>% 
  filter(cohort_name == "Multiple myeloma (1 year of potential follow-up)") %>% 
  filter(reason %in%  c("MM cohort","No prior diagnosis of cancer",
                        "1 year of potential follow-up"))
cohort_attrition_3 <- cohort_attrition %>% 
  filter(cohort_name == "Multiple myeloma (30 days follow-up)") %>% 
  filter(reason %in%  c("MM cohort","No prior diagnosis of cancer",
                        "30 days of follow-up"))
cohort_attrition_4 <- cohort_attrition %>% 
  filter(cohort_name == "Multiple myeloma")%>% 
  filter(reason %in%  c("MM cohort", "No prior diagnosis of cancer"))

cohort_attrition <- dplyr::bind_rows(cohort_attrition_1, cohort_attrition_2,
                                     cohort_attrition_3, cohort_attrition_4)

cohort_attrition<-cohort_attrition %>% 
  filter(cohort_name!= "Multiple myeloma (365 days prior observation)" |
           cdm_name != "NCR")

cohort_attrition<-cohort_attrition %>% 
  filter(cohort_name!= "Multiple myeloma (30 days follow-up)" |
           cdm_name != "SIDIAP") %>% 
  filter(cohort_name!= "Multiple myeloma (30 days follow-up)" |
           cdm_name != "IQVIA DA Germany")

cohort_attrition<-cohort_attrition %>% 
  filter(cohort_name!= "Multiple myeloma (1 year of potential follow-up)" |
          cdm_name != "IQVIA DA Germany")

cohort_attrition <- cohort_attrition %>% 
  arrange(cdm_name) %>% 
  select("cdm_name",  "cohort_name", "reason",
         "number_subjects") %>% 
  pivot_wider(names_from = "cdm_name", 
              values_from = c("number_subjects"))

# summaryDemographics ------
results_summaryDemographics_files<-results[stringr::str_detect(results, 
                                                              "summaryDemographics")]
results_summaryDemographics <- list()
for(i in seq_along(results_summaryDemographics_files)){
  results_summaryDemographics[[i]]<-readr::read_csv(results_summaryDemographics_files[[i]], 
                                                   show_col_types = FALSE) 
}
results_summaryDemographics <- dplyr::bind_rows(results_summaryDemographics)
results_summaryDemographics <- rename_db(results_summaryDemographics)

results_summaryDemographics<-results_summaryDemographics %>% 
  filter(group_level!= "Multiple myeloma (365 days prior observation)" |
           cdm_name != "NCR")

results_summaryDemographics<-results_summaryDemographics %>% 
  filter(group_level!= "Multiple myeloma (30 days follow-up)" |
           cdm_name != "SIDIAP") %>% 
  filter(group_level!= "Multiple myeloma (30 days follow-up)" |
           cdm_name != "IQVIA DA Germany")

results_summaryDemographics<-results_summaryDemographics %>% 
  filter(group_level!= "Multiple myeloma (1 year of potential follow-up)" |
           cdm_name != "IQVIA DA Germany")

# summaryComorbidity ------
results_summaryComorbidity_files<-results[stringr::str_detect(results, 
                                                             "summaryComorbidity")]
results_summaryComorbidity <- list()
for(i in seq_along(results_summaryComorbidity_files)){
  results_summaryComorbidity[[i]]<-readr::read_csv(results_summaryComorbidity_files[[i]], 
                                     show_col_types = FALSE) 
}
results_summaryComorbidity <- dplyr::bind_rows(results_summaryComorbidity) %>% 
  filter(variable_type == "binary") %>% 
  pivot_wider(names_from = estimate_type,
              values_from = estimate) %>% 
  select(!c("result_type", "group_name", "variable_type",
            "strata_name")) %>% 
  rename("cohort_name"= "group_level") %>% 
  rename("time_window"= "variable") %>%
  filter(count != "<5") %>% 
  mutate(count=as.numeric(count)) %>% 
  mutate(percentage=round(as.numeric(percentage),2)) %>% 
  mutate(count_percentage = paste0(count, " (", percentage, "%)")) %>% 
  mutate(time_window = str_remove(time_window, "Comorbidities flag "))


results_summaryComorbidity <- results_summaryComorbidity %>%
  mutate(variable_level = recode(variable_level, 
                                 'Copd' = 'COPD', 
                                 "Adhd" = "Attention deficit hyperactivity disorder",
                                 "Uti" = "Urinary tract infection",
                                 "Gerd" = "Gastro-esophageal reflux disease (GERD)",
                                 "Gi hemorrhage" = "GI-Bleeding",
                                 "Hiv" = "Human Immunodeficiency Virus (HIV)",
                                 "Gerd" = "Gastro-esophageal reflux disease (GERD)",
                                 "Crohns disease"= "Crohn´s disease")) %>%
  mutate(variable_level = recode(variable_level, 
                                 'Cld' = 'Chronic liver disease', 
                                 "Collitis" = "Ulcerative collitis",
                                 "Crohns" = "Crohn´s disease",
                                 "Depress" = "Depressive disorder",
                                 "Diabetes" = "Diabetes mellitus",
                                 "Gi hem" = "GI-Bleeding",
                                 "Hyperlip" = "Hyperlipidemia",
                                 "Hyperten"= "Hypertension",
                                 "Malign" = "Malignancy",
                                 "Oa"="Osteoarthritis",
                                 "Parkinson"="Parkinson disease",
                                 "Pneum" = "Pneumonia",
                                 "Renal imp" = "Renal impairment" ,
                                 "Schizoph" = "Schizophrenia"))


results_summaryComorbidity <- rename_db(results_summaryComorbidity)


results_summaryComorbidity <- results_summaryComorbidity %>% 
  filter(time_window != "-inf to 0 days") %>%
  mutate(time_window = recode(time_window, 
                              "-999999 to -366 days" = "Any time prior to 366 days prior",
                              "-365 to -31 days"="365 days prior to 31 day prior",
                              "-30 to -1 days" = "30 days prior to 1 day prior",
                              "0 to 0" = "On index")) %>% 
  mutate(time_window = factor(time_window,
                              levels = c("Any time prior to 366 days prior",
                              "365 days prior to 31 day prior",
                              "30 days prior to 1 day prior",
                              "On index")))
                              


# summaryMedications ------
results_summaryMedications_files<-results[stringr::str_detect(results, 
                                                              "summaryMedications")]
results_summaryMedications <- list()
for(i in seq_along(results_summaryMedications_files)){
  results_summaryMedications[[i]]<-readr::read_csv(results_summaryMedications_files[[i]], 
                                                   show_col_types = FALSE) 
}
results_summaryMedications <- dplyr::bind_rows(results_summaryMedications) %>% 
  filter(variable_type == "binary") %>% 
  pivot_wider(names_from = estimate_type,
              values_from = estimate) %>% 
  select(!c("result_type", "group_name", "variable_type",
            "strata_name")) %>% 
  rename("cohort_name"= "group_level") %>% 
  rename("time_window"= "variable") %>%
  filter(count != "<5") %>% 
  mutate(count=as.numeric(count)) %>% 
  mutate(percentage=round(as.numeric(percentage),2)) %>% 
  mutate(count_percentage = paste0(count, " (", percentage, "%)")) %>% 
  mutate(time_window = str_remove(time_window, "Medications flag "))
results_summaryMedications <- rename_db(results_summaryMedications)

results_summaryMedications <- results_summaryMedications %>% 
  filter(time_window != "-365 to -1 days") %>%
  mutate(time_window = recode(time_window, 
                              "-365 to -31 days"="365 days prior to 31 day prior",
                              "-30 to -1 days" = "30 days prior to 1 day prior",
                              "0 to 0" = "On index",
                              "1 to 30" = "1 day post to 30 day post",
                              "1 to 90"= "1 day post to 90 day post",
                              "1 to 365"= "1 day post to 365 day post"
                              )) %>% 
  mutate(time_window = factor(time_window,
                              levels = c("365 days prior to 31 day prior",
                                         "30 days prior to 1 day prior",
                                         "On index",
                                         "1 day post to 30 day post",
                                         "1 day post to 90 day post",
                                         "1 day post to 365 day post")))

  table(results_summaryMedications$variable_level)

  results_summaryMedications <-  results_summaryMedications %>%
    mutate(variable_level = recode(variable_level, 
                                   'Drug ag ren ang' = 'Agents acting on the renin-angiotensin system', 
                                   'Drug ag ren' = 'Agents acting on the renin-angiotensin system',
                                   "Drug antibacterials" = "Antibacterials for systemic use",
                                   "Drug antibac" = "Antibacterials for systemic use",
                                   "Drug antidep" = "Antidepressants",
                                   "Drug antidepressants" = "Antidepressants",
                                   "Drug antiep"   ="Antiepileptics",
                                   "Drug antiepileptics" = "Antiepileptics",
                                   "Drug antiinf"="Antiinflammatory and antirheumatic products",
                                   "Drug antiinf antirh"="Antiinflammatory and antirheumatic products",
                                   "Drug antineopl"="Antineoplastic agents",
                                   "Drug antineoplastic"="Antineoplastic agents",
                                   "Drug antipsor"="Antipsoriatics",
                                   "Drug antipsoriatics"="Antipsoriatics",
                                   "Drug antithrom" ="Antithrombotic agents", 
                                   "Drug antithrombotics"="Antithrombotic agents", 
                                   "Drug beta blockers"  ="Beta blocking agents",       
                                   "Drug beta bs" ="Beta blocking agents", 
                                   "Drug cc blockers" = "Calcium channel blockers", 
                                   "Drug cc bs"="Calcium channel blockers", 
                                   "Drug diuretics" =  "Diuretics", 
                                   "Drug acid rel" =  "Drugs for acid related disorders", 
                                   "Drug acid rel disord" =  "Drugs for acid related disorders", 
                                   "Drug obs a" = "Drugs for obstructive airway diseases", 
                                   "Drug obs airway" = "Drugs for obstructive airway diseases", 
                                   "Drug in diab" = "Drugs used in diabetes", 
                                   "Drug immuno" = "Immunosuppressants", 
                                   "Drug lipid"="Lipid modifying agents", 
                                   "Drug lipid modifying"="Lipid modifying agents", 
                                   "Drug opioids"  ="Opioids", 
                                   "Drug psychol" ="Psycholeptics", 
                                   "Drug psycholeptics" ="Psycholeptics", 
                                   "Drug psychostim"= "Psychostimulants",
                                   "Drug psychost"= "Psychostimulants"))

  
  

# summaryTreatments ------
results_summaryTreatments_files<-results[stringr::str_detect(results, 
                                                              "summaryTreatments")]
results_summaryTreatments <- list()
if(length(results_summaryTreatments_files>0)){

for(i in seq_along(results_summaryTreatments_files)){
  results_summaryTreatments[[i]]<-readr::read_csv(results_summaryTreatments_files[[i]], 
                                                   show_col_types = FALSE) 
}
results_summaryTreatments <- dplyr::bind_rows(results_summaryTreatments) %>% 
  filter(variable_type == "binary") %>% 
  pivot_wider(names_from = estimate_type,
              values_from = estimate) %>% 
  select(!c("result_type", "group_name", "variable_type",
            "strata_name")) %>% 
  rename("cohort_name"= "group_level") %>% 
  rename("time_window"= "variable") %>%
  filter(count != "<5") %>% 
  mutate(count=as.numeric(count)) %>% 
  mutate(percentage=round(as.numeric(percentage),2)) %>% 
  mutate(count_percentage = paste0(count, " (", percentage, "%)")) %>% 
  mutate(time_window = str_remove(time_window, "Treatments flag "))

results_summaryTreatments <- results_summaryTreatments %>% 
  mutate(type = if_else(str_starts(variable_level, "Class"),
                        "Class", "Treatment")) %>% 
  mutate(variable_level    = str_remove(variable_level   , "Med ")) %>% 
  mutate(variable_level    = str_remove(variable_level   , "Class ")) %>% 
  mutate(variable_level    = str_to_sentence(variable_level))


results_summaryTreatments %>%
  mutate(variable_level )

results_summaryTreatments <- results_summaryTreatments %>%
  mutate(variable_level = recode(variable_level, 
                                 'Chem' = 'Chemotherapies', 
                                 "Lenalid" = "Lenalidomide",
                                 "Zoled" = "Zoledronic acid",
                                 "Immuno" = "Immunomodulatory agents",
                                 "Monocl" = "monoclonal antibodies",
                                 "Cyclopho" = "Cyclophosphamide",
                                 "Protea" = "Proteasome inhibitors",
                                 "Dexa"  = "Dexamethasone",  
                                 "Daratu" = "Daratumumab",         
                                 "Gluco" ="Glucocorticoids",
                                 "Bisph" = "Bisphosphonates",
                                 "Lisocabl" = "Lisocabtagene",
                                 "Car t cell" = "CAR T-cell",
                                 "Axicab" = "Axicabtagene", 
                                 "Nuclear" = "Nuclear export inhibitor",
                                 "Clodronic" = "Clodronic acid",      
                                 "Idecab" = "Idecabtagene vicleucel",
                                 "Brexucab"  = "Brexucabtagene autoleucel",
                                 "Benda" = "Bendamustine"   ))


results_summaryTreatments <- results_summaryTreatments %>%
  mutate(variable_level = recode(variable_level, 
                                 'Bortezo' = 'Bortezomib',  
                                 "Car t c" = "CAR T-cell",
                                 "Carfilzo" = "Carfilzomib",
                                 "Doxorub" = "Doxorubicin",
                                 "Denos" = "Denosumab",
                                 "Elotuz" = "Elotuzumab",
                                 "Iband" = "Ibandronate",
                                 "Isatuxim" = "Isatuximab",
                                 "Melph" = "Melphalan",
                                 "Pamid" = "Pamidronate",
                                 "Panobino" = "Panobinostat",
                                 "Pomalid" = "Pomalidomide",
                                 "Prednis" = "Prednisone",
                                 "Thalid" = "Thalidomide",
                                 "Tisagenl" = "Tisagenlecleucel",
                                 "Veneto" = "Venetoclax",
                                 "Vincris" = "Vincristine"))



}
results_summaryTreatments <- rename_db(results_summaryTreatments)


# results_summaryTreatments %>% 
#   filter(strata_level == "Overall") %>% 
#   mutate(name = paste0(variable_level, " [", time_window, "]")) %>% 
#   ggplot()+
#   geom_point(aes(name,percentage, colour = variable_level)) +
#   facet_wrap(vars(cdm_name, strata_level)) +
#   theme(legend.position = "bottom")

# summaryLS -----
results_summaryLS_files<-results[stringr::str_detect(results, "ls_")]
if(length(results_summaryLS_files>0)){
results_summaryLS <- list()
for(i in seq_along(results_summaryLS_files)){
  results_summaryLS[[i]]<-readr::read_csv(results_summaryLS_files[[i]], 
                                                   show_col_types = FALSE) 
}
results_summaryLS <- dplyr::bind_rows(results_summaryLS)

results_summaryLS <- results_summaryLS %>% 
  pivot_wider(names_from = estimate_type,
              values_from = estimate) 

results_summaryLS <- results_summaryLS %>% 
  select(!c("result_type", "group_name", "analysis", "type",
            "strata_name")) %>% 
  rename("cohort_name"= "group_level")  %>% 
  rename("time_window"= "variable_level")  %>% 
  rename("domain"= "table_name") 
}
results_summaryLS <- rename_db(results_summaryLS)


results_summaryLS <- results_summaryLS %>% 
  filter(time_window != "-inf to 0") %>%
  filter(time_window != "-365 to -1") %>%
  mutate(time_window = recode(time_window, 
                              "-999999 to -366" = "Any time prior to 366 days prior",
                              "-365 to -31"="365 days prior to 31 day prior",
                              "-30 to -1" = "30 days prior to 1 day prior",
                              "0 to 0" = "On index",
                              "1 to 30" = "1 day post to 30 day post",
                              "1 to 90"= "1 day post to 90 day post",
                              "1 to 365"= "1 day post to 365 day post")) %>% 
  mutate(time_window = factor(time_window,
                              levels = c("Any time prior to 366 days prior",
                                         "365 days prior to 31 day prior",
                                         "30 days prior to 1 day prior",
                                         "On index",
                                         "1 day post to 30 day post",
                                         "1 day post to 90 day post",
                                         "1 day post to 365 day post"))) %>% 
  mutate(count_percentage = paste0(count, " (", round(percentage,2), "%)"))

results_summaryLS<-results_summaryLS %>% 
  filter(variable!="No matching concept")

top_10 <- list()
for(i in seq_along(unique(results_summaryLS$cdm_name))){
  working_db<-unique(results_summaryLS$cdm_name)[i]
  top_10[[i]] <- results_summaryLS %>%
    filter(cdm_name == working_db) %>%
    slice_max(count, n=10) %>%
    mutate(!!paste0(working_db, "_top_10") := paste0(variable, " [",concept ,"]",
                                                 ": ", count_percentage )) %>%
    select(paste0(working_db, "_top_10"))
}
top_10 <- bind_cols(top_10)

# survival -----
results_survival_files<-results[stringr::str_detect(results, "survival")]
if(length(results_survival_files>0)){
results_survival <- list()
for(i in seq_along(results_survival_files)){
  results_survival[[i]]<-readr::read_csv(results_survival_files[[i]], 
                                          show_col_types = FALSE) 
}
results_survival <- dplyr::bind_rows(results_survival) 
results_survival <- rename_db(results_survival)


results_survival <- results_survival %>% 
  mutate(strata_name = if_else(strata_name == "age_group", "Age Group", strata_name)) %>% 
  mutate(strata_name = if_else(strata_name == "sex", "Sex", strata_name)) %>% 
  mutate(strata_name = if_else(strata_name == "study_period", "Study period", strata_name))

results_summary_survival <- results_survival %>% 
     filter(estimate_type == "Survival summary") %>% 
   filter(!is.na("n_start")) %>% 
filter(variable_type %in%  c("n_start", "events", "median_survival", 
                             "restricted_mean")) %>% 
  select(!c( "estimate_type", "group_name",
            "time", "analysis_type", "outcome", "variable", "variable_level"))
results_summary_survival <- results_summary_survival %>%
  pivot_wider(names_from = variable_type,
              values_from = estimate)
}
results_summary_survival<- results_summary_survival %>% select(!c("cohort_definition_id", "number_records" ,
                                       "number_subjects", "reason_id", "reason", "result_type",
                                       "excluded_records", "excluded_subjects"))

results_summary_survival <- results_summary_survival %>% 
  mutate(restricted_mean_year = restricted_mean/365.25,
         median_survival_year = median_survival/365.25) %>% 
  select(!c("restricted_mean", "median_survival")) %>% 
  rename("Restricted mean survival (years)" = "restricted_mean_year") %>% 
  rename("Median survival (years)" = "median_survival_year") 

y1_survival <-results_survival %>% 
  filter(time == 365) %>% 
  filter(estimate_type == "Survival probability") %>% 
  filter(variable_type %in%  c("estimate", "estimate_95CI_lower","estimate_95CI_upper")) %>% 
  pivot_wider(names_from = variable_type, values_from = estimate) %>% 
  mutate("1 year survival" = paste0(round(estimate,2), " (",round(estimate_95CI_lower,2), " to ",
                                    round(estimate_95CI_upper,2), ")")) %>% 
  select(cdm_name, strata_level, "1 year survival")
y3_survival <-results_survival %>% 
  filter(time == 1096) %>% 
  filter(estimate_type == "Survival probability") %>% 
  filter(variable_type %in%  c("estimate", "estimate_95CI_lower","estimate_95CI_upper")) %>% 
  pivot_wider(names_from = variable_type, values_from = estimate) %>% 
  mutate("3 year survival" = paste0(round(estimate,2), " (",round(estimate_95CI_lower,2), " to ",
                                    round(estimate_95CI_upper,2), ")")) %>% 
  select(cdm_name, strata_level, "3 year survival")
y5_survival <-results_survival %>% 
  filter(time == 1826) %>% 
  filter(estimate_type == "Survival probability") %>% 
  filter(variable_type %in%  c("estimate", "estimate_95CI_lower","estimate_95CI_upper")) %>% 
  pivot_wider(names_from = variable_type, values_from = estimate) %>% 
  mutate("5 year survival" = paste0(round(estimate,2), " (",round(estimate_95CI_lower,2), " to ",
                                    round(estimate_95CI_upper,2), ")")) %>% 
  select(cdm_name, strata_level, "5 year survival")
y10_survival <-results_survival %>% 
  filter(time == 3653) %>% 
  filter(estimate_type == "Survival probability") %>% 
  filter(variable_type %in%  c("estimate", "estimate_95CI_lower","estimate_95CI_upper")) %>% 
  pivot_wider(names_from = variable_type, values_from = estimate) %>% 
  mutate("10 year survival" = paste0(round(estimate,2), " (",round(estimate_95CI_lower,2), " to ",
                                    round(estimate_95CI_upper,2), ")")) %>% 
  select(cdm_name, strata_level, "10 year survival")


results_summary_survival<-results_summary_survival %>% 
  left_join(y1_survival) %>% 
  left_join(y3_survival) %>% 
  left_join(y5_survival)%>% 
  left_join(y10_survival)

# treatment patterns  -----
# meds 
med_tp_files<-results[stringr::str_detect(results, "treatmentPathways_med")]

med_tp<- list()
for(i in seq_along(med_tp_files)){
  working_cdm_name <- unlist(strsplit(med_tp_files[i], "/"))
  working_cdm_name <- working_cdm_name[length(working_cdm_name)]
  working_cdm_name <- str_remove(working_cdm_name, "treatmentPathways_med_")
  working_cdm_name <- str_remove(working_cdm_name, ".csv")
  
  med_tp[[i]] <- readr::read_csv(med_tp_files[i], 
                                                  show_col_types = FALSE) %>% 
    mutate(cdm_name = working_cdm_name)
}
med_tp <- bind_rows(med_tp) %>% 
  filter(path != "None")

# iknl - restrict to first line
med_tp <- bind_rows(med_tp %>%  
  filter(cdm_name != "iknl"),
 med_tp %>%  
   filter(cdm_name == "iknl") %>% 
  mutate(path = str_remove(path, "-.*")))


med_tp <- bind_rows(
# overall
med_tp %>% 
  filter(indexYear == "all",
         sex == "all",
         age == "all")  %>% 
  mutate(strata_name = "Overall") %>% 
  mutate(strata_level = "Overall",
         n = freq)%>% 
  select(path, cdm_name, strata_name, strata_level, n),
# age gr
med_tp %>% 
  filter(indexYear == "all",
         sex == "all",
         age != "all")  %>% 
  mutate(strata_name = "Age group") %>% 
  rename("strata_level" = "age") %>% 
  mutate(n = freq)%>% 
  select(path, cdm_name, strata_name, strata_level, n),
# age gr
med_tp %>% 
  filter(indexYear == "all",
         sex != "all",
         age == "all")  %>% 
  mutate(strata_name = "Sex") %>% 
  rename("strata_level" = "sex") %>% 
  mutate(n = freq)%>% 
  select(path, cdm_name, strata_name, strata_level, n),
# study period
med_tp %>% 
  filter(indexYear!= "all",
         sex == "all",
         age == "all") %>% 
  mutate(study_period = if_else(as.numeric(indexYear)<=2017,
                                "2017 or earlier",   "2018 or later" )) %>% 
  group_by(path, study_period, cdm_name) %>% 
  summarise(n = sum(freq)) %>% 
  rename("strata_level" = "study_period") %>% 
  mutate(strata_name = "Study period")%>% 
  select(path, cdm_name, strata_name, strata_level, n))



med_tp <- med_tp %>% 
  left_join(med_tp %>% 
  group_by(strata_name , strata_level, cdm_name) %>% 
  summarise(total=sum(n))) %>% 
  mutate(percentage = round( (n/total)*100, 2))


med_tp <- med_tp %>%
  mutate(path = str_remove_all(path, 'med_'))

med_tp <- med_tp %>% 
  mutate(path = str_replace_all(path, 'bortezomib', 'bortezo')) %>% 
  mutate(path = str_replace_all(path, 'bortezo', 'Bortezomib')) %>%
  mutate(path = str_replace_all(path, 'dexa', 'Dexamethasone')) %>%
  mutate(path = str_replace_all(path, 'carfilzomib', 'Carfilzomib')) %>%
  mutate(path = str_replace_all(path, 'melphalan', 'Melphalan')) %>%
  mutate(path = str_replace_all(path, 'cyclopho', 'Cyclophosphamide')) %>%
  mutate(path = str_replace_all(path, 'daratu', 'Daratumumab')) %>%
  mutate(path = str_replace_all(path, 'lenalid', 'Lenalidomide')) %>%
  mutate(path = str_replace_all(path, 'prednisone', 'prednis')) %>%
  mutate(path = str_replace_all(path, 'prednis', 'Prednisone')) %>%
  mutate(path = str_replace_all(path, 'melph', 'Melphalan')) %>%
  mutate(path = str_replace_all(path, 'thalidomide', 'thalid')) %>%
  mutate(path = str_replace_all(path, 'thalid', 'Thalidomide')) %>%
  mutate(path = str_replace_all(path, 'doxorub', 'Doxorubicin')) %>%
  mutate(path = str_replace_all(path, 'ixazomib', 'Ixazomib'))%>%
  mutate(path = str_replace_all(path, 'zoled', 'Zoledronic acid'))
  



# 
# 
# working_cdm <- "iknl"
# TreatmentPatterns::createSunburstPlot(
#     treatmentPathways = med_tp %>%
#     filter(cdm_name == working_cdm),
#     outputFile = here(paste0("sunburst_med_", working_cdm, ".html"))
#   )
# 




# for(i in seq_along(unique(med_tp$cdm_name))){
# for(j in seq_along(unique(med_tp$strata_level))){
#   working_cdm <- unique(med_tp$cdm_name)[i]
#   working_str<-unique(med_tp$strata_level)[j]
#   working_tp <- med_tp %>%
#     filter(strata_level == working_str) %>%
#     mutate(freq=n) %>%
#     filter(cdm_name == working_cdm) %>%
#     select(path, freq)
#   if(nrow(working_tp)>=1){
#   TreatmentPatterns::createSunburstPlot(
#     treatmentPathways = working_tp,
#     outputFile = here("data","tp_rendered",
#                       paste0("sunburst_", working_str, "_",
#                              working_cdm,
#                              ".html"))
#   )
#     if(any(str_detect(working_tp$path, "-"))){
#     TreatmentPatterns::createSankeyDiagram(
#       treatmentPathways = working_tp,
#       outputFile = here("data","tp_rendered",
#                         paste0("sankey_", working_str, "_",
#                                working_cdm,
#                                ".html"))
#     )
#   }}
# }}

# )
# html_content <- readLines(here("data","tp_rendered", 
#                                paste0("sunburst_", "bordeaux", ".html"))
#                           , warn = FALSE)
# 
# webshot2::webshot(here("data","tp_rendered", 
#                              paste0("sunburst_", "bordeaux", ".html")), 
#                   file =  here("data","tp_rendered", 
#                            paste0("sunburst_", "bordeaux", ".png")),
#                            vwidth = 800, vheight = 600)

                           