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

# ui shiny ----
ui <- dashboardPage(
  dashboardHeader(title = "Menu"),
  ## menu ----
  dashboardSidebar(
    sidebarMenu(
      menuItem(
        text = "Background",
        tabName = "background"
      ),
      menuItem(
        text = "Databases",
        tabName = "dbs",
        menuSubItem(
          text = "Database details",
          tabName = "cdm_snapshot"
        )
      ),
      menuItem(
        text = "Cohorts",
        tabName = "cohorts",
        menuSubItem(
          text = "Cohort attrition",
          tabName = "cohort_attrition"
        )
      ),
      menuItem(
        text = "Characteristics",
        tabName = "chars",
        menuSubItem(
          text = "Demographics",
          tabName = "dems"
        ),
        menuSubItem(
          text = "Comorbidities",
          tabName = "cmorbs"
        ),
        menuSubItem(
          text = "Medications",
          tabName = "meds"
        ),
        menuSubItem(
          text = "Large scale characteristics",
          tabName = "ls"
        )
      ),
      menuItem(
        text = "Treatments",
        tabName = "treatments",
        menuSubItem(
          text = "Treatments",
          tabName = "treatmentSummary"
        ),
        menuSubItem(
          text = "Treatment Pathways",
          tabName = "treatmentPathwaysClass"
        )
      ),
  menuItem(
    text = "Survival",
    tabName = "Survival",
    menuSubItem(
      text = "Survival",
      tabName = "Survival"
    )
  )
)
),

  ## body ----
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "background",
        h3("Multiple myeloma: patient characterisation, treatments and survival in the period 2012-2022"),
        h5("This app is a companion to a DARWIN EU(R) study on multiple myeloma. 
           For more details see ",
           tags$a(href="https://www.encepp.eu/encepp/viewResource.htm?id=106363", 
                  "EU PAS Register (EUPAS105033)",
                  target="_blank")
           ),
        a(img(src="logo.png", align = "right",
              height="3%", width="30%"), href="https://darwin-eu.org/",
          target="_blank")
      ),
      tabItem(
        tabName = "cdm_snapshot",
        htmlOutput('tbl_cdm_snaphot'),
        tags$hr(),
        div(style="display:inline-block",
            downloadButton(
              outputId = "gt_cdm_snaphot_word",
              label = "Download table as word"
            ), 
            style="display:inline-block; float:right")
      ),
      tabItem(
        tabName = "cohort_attrition",
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "attr_cdm",
            label = "Database",
            choices = colnames(cohort_attrition)[3:8],
            selected = colnames(cohort_attrition)[3:8],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "attr_cohort_name",
            label = "Study cohort",
            choices = unique(cohort_attrition$cohort_name),
            selected = "Multiple myeloma",
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        DT::dataTableOutput(outputId = "dt_cohort_attrition"),
        div(style="display:inline-block",
            downloadButton(
              outputId = "gt_cohort_attrition_word",
              label = "Download table as word"
            ), 
            style="display:inline-block; float:right")
      ),
      tabItem(
        tabName = "dems",
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "dems_cdm",
            label = "Database",
            choices = unique(results_summaryDemographics$cdm_name),
            selected = unique(results_summaryDemographics$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE, 
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "dems_cohort_name",
            label = "Study cohort",
            choices = unique(results_summaryDemographics$group_level),
            selected ="Multiple myeloma",
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = FALSE
          )
        ),
        gt_output("gt_summaryDemographics") %>% withSpinner(),
        div(style="display:inline-block",
            downloadButton(
              outputId = "gt_summaryDemographics_word",
              label = "Download table as word"
            ), 
            style="display:inline-block; float:right")
        
      ),
      
   # cmorbs   ------
      tabItem(
        tabName = "cmorbs",
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "cmorbs_cdm",
            label = "Database",
            choices = unique(results_summaryComorbidity$cdm_name),
            selected = unique(results_summaryComorbidity$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "cmorbs_cohort_name",
            label = "Study cohort",
            choices = unique(results_summaryComorbidity$cohort_name),
            selected = unique(results_summaryComorbidity$cohort_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "cmorbs_time_window",
            label = "Time window",
            choices = levels(results_summaryComorbidity$time_window),
            selected = levels(results_summaryComorbidity$time_window)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "cmorbs_strata_level",
            label = "Strata",
            choices = unique(results_summaryComorbidity$strata_level),
            selected = unique(results_summaryComorbidity$strata_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "cmorbs_variable_level",
            label = "Variable",
            choices = sort(unique(results_summaryComorbidity$variable_level)),
            selected = sort(unique(results_summaryComorbidity$variable_level)),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = TRUE
          )
        ),
        DT::dataTableOutput("dt_summaryComorbidity") %>% withSpinner(),
        div(style="display:inline-block",
            downloadButton(
              outputId = "dt_summaryComorbidity_csv",
              label = "Download csv"
            ), 
            style="display:inline-block; float:right")
      ),
   # meds -----
   tabItem(
     tabName = "meds",
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "meds_cdm",
         label = "Database",
         choices = unique(results_summaryMedications$cdm_name),
         selected = unique(results_summaryMedications$cdm_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),

     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "meds_cohort_name",
         label = "Study cohort",
         choices = unique(results_summaryMedications$cohort_name),
         selected = unique(results_summaryMedications$cohort_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "meds_time_window",
         label = "Time window",
         choices = levels(results_summaryMedications$time_window),
         selected = levels(results_summaryMedications$time_window)[1],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "meds_strata_level",
         label = "Strata",
         choices = unique(results_summaryMedications$strata_level),
         selected = unique(results_summaryMedications$strata_level),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "meds_variable_level",
         label = "Variable",
         choices = unique(results_summaryMedications$variable_level),
         selected = unique(results_summaryMedications$variable_level),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     DT::dataTableOutput("dt_summaryMedications") %>% withSpinner(),
     div(style="display:inline-block",
         downloadButton(
           outputId = "dt_summaryMedications_csv",
           label = "Download csv"
         ), 
         style="display:inline-block; float:right")
   ),
   # ls -----
   tabItem(
     tabName = "ls",
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "ls_cdm",
         label = "Database",
         choices = unique(results_summaryLS$cdm_name),
         selected = unique(results_summaryLS$cdm_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "ls_cohort_name",
         label = "Study cohort",
         choices = unique(results_summaryLS$cohort_name),
         selected = unique(results_summaryLS$cohort_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "ls_time_window",
         label = "Time window",
         choices = levels(results_summaryLS$time_window),
         selected = levels(results_summaryLS$time_window)[4],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "ls_strata_level",
         label = "Strata",
         choices = unique(results_summaryLS$strata_level),
         selected = unique(results_summaryLS$strata_level)[1],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "ls_domain",
         label = "Domain",
         choices = unique(results_summaryLS$domain),
         selected = unique(results_summaryLS$domain),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     tabsetPanel(
       type = "tabs",
       tabPanel(
         "Large scale characterisation",
     DT::dataTableOutput("dt_summaryLS") %>% withSpinner(),
     div(style="display:inline-block",
         downloadButton(
           outputId = "dt_summaryLS_csv",
           label = "Download csv"
         ), 
         style="display:inline-block; float:right")
       ),
     
     tabPanel(
       "Most frequent codes",
       numericInput("top_n", "Top n:", 10, min = 1, max = 100),
       DT::dataTableOutput("dt_top") %>% withSpinner(),
       div(style="display:inline-block",
           downloadButton(
             outputId = "dt_top_csv",
             label = "Download csv"
           ), 
           style="display:inline-block; float:right")
     )
     )
     
   ),
   
   # surv -----
   tabItem(
     tabName = "Survival",
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "surv_cdm",
         label = "Database",
         choices = unique(results_survival$cdm_name[!is.na(results_survival$strata_level)]),
         selected = unique(results_survival$cdm_name[!is.na(results_survival$strata_level)]),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "surv_strata_level",
         label = "Strata",
         choices = c("Overall","Female","Male", "0 to 17", "18 to 44","45 to 59","60 to 69",">=70","2017 or earlier", "2018 or later")  ,
         selected = "Overall",
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     tabsetPanel(
       type = "tabs",
       tabPanel(
         "Survival summary",
     DT::dataTableOutput("dt_surv") %>% withSpinner(),
     tags$h5("Note, median survival is not calculated for groups where survival was more than 50% in the group at the last time point.")
     
       ),
     
     tabPanel(
       "Survival plot",
       div(
         style = "display: inline-block;vertical-align:top; width: 150px;",
         pickerInput(
           inputId = "surv_facet",
           label = "Facet by",
           choices = c("none", "cdm_name", "strata_level", "strata_name"),
           selected = c("cdm_name","strata_name"),
           options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
           multiple = TRUE
         )
       ),
       div(
         style = "display: inline-block;vertical-align:top; width: 150px;",
         pickerInput(
           inputId = "surv_colour",
           label = "Colour by",
           choices = c("none", "cdm_name", "strata_level", "strata_name"),
           selected = "strata_level",
           options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
           multiple = FALSE
         )
       ),
       checkboxInput("surv_cumulative", "Cumulatice failure rate", FALSE),
       plotOutput("surv_plot") %>% withSpinner(),h4("Download figure"),
       div("height:", style = "display: inline-block; font-weight: bold; margin-right: 5px;"),
       div(
         style = "display: inline-block;",
         textInput("surv_download_height", "", 10, width = "50px")
       ),
       div("cm", style = "display: inline-block; margin-right: 25px;"),
       div("width:", style = "display: inline-block; font-weight: bold; margin-right: 5px;"),
       div(
         style = "display: inline-block;",
         textInput("surv_download_width", "", 20, width = "50px")
       ),
       downloadButton("surv_download_plot", "Download plot")
     ))
     
   ),
   
   # treatments -----
   tabItem(
     tabName = "treatmentSummary",
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_cdm",
         label = "Database",
         choices = unique(results_summaryTreatments$cdm_name),
         selected = unique(results_summaryTreatments$cdm_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),

     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_cohort_name",
         label = "Study cohort",
         choices = unique(results_summaryTreatments$cohort_name),
         selected = unique(results_summaryTreatments$cohort_name),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_time_window",
         label = "Time window",
         choices = unique(results_summaryTreatments$time_window),
         selected = unique(results_summaryTreatments$time_window)[1],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_strata_level",
         label = "Strata",
         choices = unique(results_summaryTreatments$strata_level),
         selected = unique(results_summaryTreatments$strata_level)[1],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_variable_level",
         label = "Variable",
         choices = sort(unique(results_summaryTreatments$variable_level)),
         selected = sort(unique(results_summaryTreatments$variable_level)),
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     
     div(
       style = "display: inline-block;vertical-align:top; width: 150px;",
       pickerInput(
         inputId = "treat_type",
         label = "Group",
         choices = unique(results_summaryTreatments$type),
         selected = unique(results_summaryTreatments$type)[1],
         options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
         multiple = TRUE
       )
     ),
     tabsetPanel(
       type = "tabs",
       tabPanel(
         "Table",
     DT::dataTableOutput("dt_summaryTreatments") %>% withSpinner(),
     div(style="display:inline-block",
         downloadButton(
           outputId = "dt_summaryTreatments_csv",
           label = "Download csv"
         ), 
         style="display:inline-block; float:right"),
     tags$hr()
     
       ),
     tabPanel(
       "Plot",
         plotOutput("treatment_plot") %>% withSpinner(),
       
       div("height:", style = "display: inline-block; font-weight: bold; margin-right: 5px;"),
       div(
         style = "display: inline-block;",
         textInput("treatment_download_height", "", 15, width = "50px")
       ),
       div("cm", style = "display: inline-block; margin-right: 25px;"),
       div("width:", style = "display: inline-block; font-weight: bold; margin-right: 5px;"),
       div(
         style = "display: inline-block;",
         textInput("treatment_download_width", "", 20, width = "50px")
       ),
       downloadButton("treatment_download_plot", "Download plot")
    
     
     )
   )
   ),

      # tp -----
      tabItem(
        tabName = "treatmentPathwaysClass",
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "tp_cdm",
            label = "Database",
            choices = unique(med_tp$cdm_name),
            selected = unique(med_tp$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = FALSE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 150px;",
          pickerInput(
            inputId = "tp_strata_level",
            label = "Strata level",
            choices = unique(med_tp$strata_level),
            selected = unique(med_tp$strata_level)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 3"),
            multiple = FALSE
          )
        ),
        
        
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Treatment Pathways",
        DT::dataTableOutput(outputId = "treatmentPathways")
          ),
        
        tabPanel(
          "Sunburst Plot",
          uiOutput(outputId = "sunburst")
        ),
        
        tabPanel(
          "Sankey Diagram", 
          uiOutput("sankey")
        )
        ))
    )
  )
)


