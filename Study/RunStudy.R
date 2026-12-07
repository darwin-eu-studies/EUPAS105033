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

# cdm snapshot ----
cli::cli_text("- Getting cdm snapshot")
write_csv(snapshot(cdm), here("Results", paste0(
  "cdm_snapshot_", cdmName(cdm), ".csv"
)))

# Cohort generation ----
cli::cli_text("- Cohort generation")
source(here("cohorts", "cohort_generation.R"))
# characterisation analysis -----
if(isTRUE(run_characterisation)){
cli::cli_text("- Running characterisation")
  tryCatch({
    source(here("analyses", "characterisation.R"))
  }, error = function(e) {
    writeLines(as.character(e),
               here("Results", "error_characterisation.txt"))
  })
}

# survival analysis ----
if(isTRUE(run_survival)){
cli::cli_text("- Running survival analysis")
  tryCatch({
    source(here("analyses", "survival.R"))
  }, error = function(e) {
    writeLines(as.character(e),
               here("Results", "error_survival.txt"))
  })
}

# treatment patterns ----
if(isTRUE(run_treatment_patterns)){
  cli::cli_text("- Running treatment patterns")
  tryCatch({
    source(here("analyses", "treatment_patterns.R"))
  }, error = function(e) {
    writeLines(as.character(e),
               here("Results", "error_treatment_patterns.txt"))
  })
}


# zip results ----
# zip all results
zip(zipfile = file.path(here("Results",
                             paste0("Results_", db_name, ".zip"))),
files = list.files(here("Results"), full.names = TRUE, recursive = TRUE))

print("Done!")
print("-- If all has worked, there should now be a zip folder with your results in the Results folder to share")
print("-- Thank you for running the study!")
