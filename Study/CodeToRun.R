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

# Dependency management -----
# install.packages("renv") # if not already installed, install renv from CRAN
# renv::restore() # this should prompt you to install the various packages required for the study
# renv::activate()

# Load packages ------
library(lubridate)
library(CodelistGenerator)
library(CDMConnector)
library(IncidencePrevalence)
library(here)
library(DBI)
library(dbplyr)
library(dplyr)
library(CohortSurvival)
library(PatientProfiles)
library(ggplot2)
library(cli)
library(readr)
library(TreatmentPatterns)
library(here)
library(DBI)
library(readr)

# database metadata and connection details -----
# The name/ acronym for the database
db_name <- "....."

# Database connection details -----
db <- dbConnect(".....")
cdm <- CDMConnector::cdm_from_con(".....")

# Run the study ------
run_characterisation <- TRUE
run_survival <- TRUE
run_treatment_patterns <- FALSE
source(here("RunStudy.R"))
