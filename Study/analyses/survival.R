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

if(cdm$death %>% head(5) %>% count() %>% pull("n") > 0){
# generate death cohort ----
cli::cli_alert_info("Generating death cohort")
cdm <- generateDeathCohortSet(cdm = cdm,
                              name = "mm_death",
                              overwrite = TRUE)

# estimate survival ----
cli::cli_alert_info("Estimating survival")
surv <- estimateSingleEventSurvival(cdm = cdm,
                                    followUpDays = 3653,
                                    timeGap = c(365, 1096, 1826, 3653) ,
                                    targetCohortTable = "mm_cohort",
                                    targetCohortId = mm_surv_cohort_id,
                                    outcomeCohortTable = "mm_death",
                                    strata = list(c("sex"),
                                                  c("age_group")),
                                    minCellCount = 5)

surv_study_p <- estimateSingleEventSurvival(cdm = cdm,
                                            followUpDays = 1096,
                                            timeGap = c(365, 1096) ,
                                    targetCohortTable = "mm_cohort",
                                    targetCohortId = mm_surv_cohort_id,
                                    outcomeCohortTable = "mm_death",
                                    strata = list(c("study_period")),
                                    minCellCount = 5)
surv_study_p<- surv_study_p %>%
  filter(strata_level != "Overall")
# export survival ----
write_csv(bind_rows(surv,surv_study_p),
          here("Results", paste0(
  "survival_", cdmName(cdm), ".csv"
)))
}


