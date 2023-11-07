library(rio)
library(tidyverse)
library(survey)
library(viridis)
library(shiny)
library(shinyWidgets)

# Load the dataset
ess_raw <- import("ess.Rdata")
ess_means <- import("ess_means.Rdata")

# Create a mapping between values and labels
subgroup_labels <- c(
        "uni" = "University student or graduate",
        "gender" = "Gender",
        "ctzcntr" = "Citizen of country",
        "brncntr" = "Born in country",
        "rlgblg" = "Belongs to religion or denomination",
        "dscrgrp" = "Member of a group discriminated against in country",
        "uemp12m" = "Unemployed",
        "mbtru" = "Member of a trade union"
)

participation_labels <- c(
        "demo" = "Attended a demonstration",
        "bghtprd" = "Bought a product",
        "bctprd" = "Boycotted a product",
        "contplt" = "Contacted politician",
        "badge" = "Displayed campaign sticker",
        "donprty" = "Donated to a party",
        "ilglpst" = "Participated in illegal protest activities",
        "pstplonl" = "Posted about politics online",
        "sgnptit" = "Signed a petition",
        "volunfp" = "Volunteered for an organization",
        "voted" = "Voted in the last national election",
        "wrkprty" = "Worked in a political party or action group",
        "wrkorg" = "Worked in another organization or association"
)

# Define UI for the app
ui <- fluidPage(
        
        # Application title
        titlePanel("Analyse Political Participation in Europe"),
        
        # Sidebar layout with input
        sidebarLayout(
                sidebarPanel(
                        # Remove deselect all from dropdowns
                        tags$style(".bs-deselect-all {display: none;}"),
                        
                        conditionalPanel(
                                condition = "input.tabs == 'Longitudinal Analysis'",
                                
                                # Level of Analysis Dropdown
                                selectInput("levelOfAnalysis1", 
                                            label = "Level of Analysis", 
                                            choices = c("Europe", "Regions", "Countries"),
                                            selected = "Europe"),
                                
                                # Regions Dropdown

                                pickerInput("regionsDropdown1", 
                                            label = "Regions", 
                                            choices = sort(c("Western Europe", "Central and Eastern Europe", 
                                                             "Northern Europe", "Southern Europe")),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = sort(c("Western Europe", "Central and Eastern Europe", 
                                                              "Northern Europe", "Southern Europe"))),
                                
                                # Countries Dropdown
                                pickerInput("countriesDropdown1", 
                                            label = "Countries", 
                                            choices = sort(c("Belgium", "Bulgaria", "Switzerland", "Czechia", "Estonia", 
                                                             "Finland", "France", "United Kingdom", "Greece", "Croatia", 
                                                             "Hungary", "Ireland", "Iceland", "Italy", "Lithuania", 
                                                             "Montenegro", "Netherlands", "Norway", 
                                                             "Portugal", "Slovenia", "Slovakia", "Austria", "Germany", 
                                                             "Denmark", "Spain", "Luxembourg", "Poland", "Sweden", 
                                                             "Turkey", "Ukraine", "Cyprus", "Russia", "Latvia")),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = sort(c("Belgium", "Bulgaria", "Switzerland", "Czechia", "Estonia", 
                                                              "Finland", "France", "United Kingdom", "Greece", "Croatia", 
                                                              "Hungary", "Ireland", "Iceland", "Italy", "Lithuania", 
                                                              "Montenegro", "Netherlands", "Norway", 
                                                              "Portugal", "Slovenia", "Slovakia", "Austria", "Germany", 
                                                              "Denmark", "Spain", "Luxembourg", "Poland", "Sweden", 
                                                              "Turkey", "Ukraine", "Cyprus", "Russia", "Latvia"))),
                                
                                # Participation Types Dropdown
                                pickerInput("participationDropdown1",
                                            label = "Participation Types",
                                            choices = c("Attended a demonstration" = "demo",
                                                        "Boycotted a product" = "bctprd",
                                                        "Contacted a politician" = "contplt",
                                                        "Displayed a campaign sticker" = "badge",
                                                        "Signed a petition" = "sgnptit",
                                                        "Voted in the last national election" = "voted"),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = c("voted", "contplt"))
                        ),
                        
                        conditionalPanel(
                                condition = "input.tabs == 'Subgroup Analysis'",
                                
                                # Years
                                selectInput("yearsDropdown2", 
                                            label = "Years", 
                                            choices = seq(2002, 2020, by = 2), 
                                            selected = 20),
                                
                                # Subgroups
                                selectInput("subgroupDropdown2",
                                            label = "Respondent Subgroups",
                                            choices = c("University student or graduate" = "uni",
                                                        "Gender" = "gender",
                                                        "Citizen of country" = "ctzcntr",
                                                        "Born in country" = "brncntr",
                                                        "Belongs to religion or denomination" = "rlgblg",
                                                        "Member of a group discriminated against in country" = "dscrgrp",
                                                        "Unemployed" = "uemp12m",
                                                        "Member of a trade union" = "mbtru"),
                                            selected = "uni"),
                                
                                # Level of Analysis Dropdown
                                selectInput("levelOfAnalysis2", 
                                            label = "Level of Analysis", 
                                            choices = c("Europe", "Regions", "Countries"),
                                            selected = "Europe"),
                                
                                # Regions Dropdown
                                pickerInput("regionsDropdown2", 
                                            label = "Regions", 
                                            choices = sort(c("Western Europe", "Central and Eastern Europe", 
                                                             "Northern Europe", "Southern Europe")),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = sort(c("Western Europe", "Central and Eastern Europe", 
                                                              "Northern Europe", "Southern Europe"))),
                                
                                # Countries Dropdown
                                pickerInput("countriesDropdown2", 
                                            label = "Countries", 
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            choices = NULL),
                                
                                # Participation Types Dropdown
                                selectInput("participationDropdown2",
                                            label = "Participation Types",
                                            choices = NULL)
                        )
                ),
                
                # Main panel for displaying outputs
                mainPanel(
                        tabsetPanel(id = "tabs",
                                    tabPanel("Longitudinal Analysis", plotOutput("longitudinalPlot")),
                                    tabPanel("Subgroup Analysis", plotOutput("subgroupPlot"))
                        )
                )
        )
)

# Define server logic
server <- function(input, output, session) {
        
        observe({
                if (input$tabs == "Longitudinal Analysis") {
                        
                        # Reactive object that filters data based on regions and countries dropdowns
                        filtered_data <- reactive({
                                
                                if (input$levelOfAnalysis1 %in% c("Europe", "Regions")) {
                                        
                                        data <- ess_raw |>
                                                filter(region %in% input$regionsDropdown1,
                                                       country %in% input$countriesDropdown1)
                                        
                                } else {
                                        
                                        data <- ess_means |>
                                                filter(is.na(subgroup)) |>
                                                filter(country %in% input$countriesDropdown1)
                                        
                                }
                                
                                return(data)
                        })
                        
                        # Reactive object that computes survey means based on participation types
                        survey_means <- reactive({
                                
                                # Constructing the by formula based on the levelOfAnalysis1 input
                                if (input$levelOfAnalysis1 == "Europe") {
                                        
                                        des <- svydesign(ids = ~1, data = filtered_data(), weights = ~pspwght * pweight)
                                        
                                        # Computing the survey means
                                        means <- svyby(formula = as.formula(paste("~", paste(input$participationDropdown1, collapse = "+"))),
                                                       na.rm = TRUE,
                                                       by = as.formula("~ year"),
                                                       design = des,
                                                       FUN = svymean)
                                        
                                } else if (input$levelOfAnalysis1 == "Regions") {
                                        
                                        des <- svydesign(ids = ~1, data = filtered_data(), weights = ~pspwght * pweight)
                                        
                                        # Computing the survey means
                                        means <- svyby(formula = as.formula(paste("~", paste(input$participationDropdown1, collapse = "+"))),
                                                       na.rm = TRUE,
                                                       by = as.formula("~ year + region"),
                                                       design = des,
                                                       FUN = svymean)
                                        
                                } else {
                                        
                                        means <- filtered_data()
                                        
                                }
                                
                                return(means)
                                
                        })
                        
                        # Render the ggplot
                        output$longitudinalPlot <- renderPlot({
                                data <- as.data.frame(survey_means())
                                
                                # Convert the survey_means data to long format for ggplot2
                                long_data <- tidyr::pivot_longer(data,
                                                                 cols = input$participationDropdown1, names_to = "participation_type", values_to = "mean_value")
                                
                                plot <- ggplot(long_data, aes(x = year, y = mean_value, color = participation_type)) +
                                        geom_line(linewidth =3) +
                                        labs(title = "\n",
                                             x = "Year",
                                             y = "Average Value",
                                             color = "") +
                                        theme_bw() +
                                        theme(  legend.position = "bottom",
                                                strip.text = element_text(size = 20),
                                                legend.title = element_text(size = 20),
                                                legend.text = element_text(size = 20),
                                                axis.text = element_text(size = 20),
                                                axis.title = element_blank()) +
                                        guides(label.hjust = 0) +
                                        labs(x = "", y = "") +
                                        scale_x_continuous(limits = c(2000, 2020),
                                                           breaks = c(2002, 2010, 2018)) +
                                        scale_y_continuous(limits = c(0, 1),
                                                           breaks = c(0.25, 0.75),
                                                           labels = function(x) paste0(x*100, "%")) +
                                        scale_color_manual(values = c(
                                                "demo" = "#fde725",
                                                "bctprd" = "#5ec962",
                                                "contplt" = "#21918c",
                                                "badge" = "#3b528b",
                                                "sgnptit" = "#440154",
                                                "voted" = "black"
                                        ),
                                        labels = c(
                                                "demo" = "Attended a demonstration",
                                                "bctprd" = "Boycotted a product",
                                                "contplt" = "Contacted a politician",
                                                "badge" = "Displayed a campaign sticker",
                                                "sgnptit" = "Signed a petition",
                                                "voted" = "Voted in the last national election"
                                        ))
                                
                                if (input$levelOfAnalysis1 == "Regions") {
                                        plot <- plot + facet_wrap(~region)
                                } else if (input$levelOfAnalysis1 == "Countries") {
                                        plot <- plot + facet_wrap(~country, nrow = 10)
                                }
                                
                                # Check if the level of analysis is 'Countries' and set height accordingly
                                if (input$levelOfAnalysis1 == "Countries") {
                                        plot <- plot + facet_wrap(~country, nrow = 10)
                                        # Set a larger height for the plot when faceted by country
                                        plotHeight <- 1500 # Adjust the height value as needed
                                } else if (input$levelOfAnalysis1 == "Regions") {
                                        plot <- plot + facet_wrap(~region)
                                        # Use default height when faceted by region
                                        plotHeight <- 800 # Adjust the height value as needed
                                } else {
                                        # Use default height for other cases
                                        plotHeight <- 800 # Adjust the height value as needed
                                }
                                
                                # Return the plot with the specified height
                                return(plot)
                        }, height = function() { 
                                # Use reactive to return the height based on the input$levelOfAnalysis1 value
                                if (input$levelOfAnalysis1 == "Countries") {
                                        return(1500) # This should match the plotHeight for "Countries" above
                                } else {
                                        return(800) # This should match the default plotHeight above
                                }
                        })
                        
##################################################################################################
#####
##################################################################################################
                } else if (input$tabs == "Subgroup Analysis") {
                        
                        
                        observeEvent(input$yearsDropdown2, {
                                year_selected <- input$yearsDropdown2
                                
                                # Participation options by year with labels
                                participation_options <- list(
                                        "2002" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Bought a product" = "bghtprd",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Participated in illegal protest activities" = "ilglpst",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2004" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2006" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2008" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2010" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2012" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2014" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2016" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Posted about politics online" = "pstplonl",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2018" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Posted about politics online" = "pstplonl",
                                                "Worked in a political party or action group" = "wrkprty",
                                                "Worked in another organization or association" = "wrkorg"
                                        ),
                                        "2020" = c(
                                                "Voted in the last national election" = "voted",
                                                "Contacted politician" = "contplt",
                                                "Displayed campaign sticker" = "badge",
                                                "Attended a demonstration" = "demo",
                                                "Signed a petition" = "sgnptit",
                                                "Boycotted a product" = "bctprd",
                                                "Donated to a party" = "donprty",
                                                "Posted about politics online" = "pstplonl",
                                                "Volunteered for an organization" = "volunfp"
                                        )
                                        # Add options for other years here
                                )
                                
                                
                                ## Get the selected year's participation options including labels
                                updated_participation_options <- participation_options[[as.character(year_selected)]]
                                
                                # Update the select input with variable labels
                                updateSelectInput(session, "participationDropdown2", choices = updated_participation_options)
                                
                                # Define a list of countries for each year
                                country_options <- list(
                                        "2002" = c(
                                                "Austria", "Belgium", "Czechia", "Denmark", "Finland", "France",
                                                "Germany", "Greece", "Hungary", "Ireland", "Italy", "Luxembourg",
                                                "Netherlands", "Norway", "Poland", "Portugal", "Slovenia", "Spain",
                                                "Sweden", "Switzerland", "United Kingdom"
                                        ),
                                        "2004" = c(
                                                "Austria", "Belgium", "Czechia", "Denmark", "Estonia", "Finland",
                                                "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland",
                                                "Luxembourg", "Netherlands", "Norway", "Poland", "Portugal", "Slovakia",
                                                "Slovenia", "Spain", "Sweden", "Switzerland", "Turkey", "Ukraine",
                                                "United Kingdom"
                                        ),
                                        "2006" = c(
                                                "Austria", "Belgium", "Bulgaria", "Cyprus", "Denmark", "Estonia",
                                                "Finland", "France", "Germany", "Hungary", "Ireland", "Netherlands",
                                                "Norway", "Poland", "Portugal", "Russia", "Slovakia", "Slovenia", "Spain",
                                                "Sweden", "Switzerland", "Ukraine", "United Kingdom"
                                        ),
                                        "2008" = c(
                                                "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark",
                                                "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Ireland",
                                                "Latvia", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia",
                                                "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Turkey", "Ukraine",
                                                "United Kingdom"
                                        ),
                                        "2010" = c(
                                                "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark",
                                                "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Ireland",
                                                "Lithuania", "Netherlands", "Norway", "Poland", "Portugal", "Russia", "Slovakia",
                                                "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom"
                                        ),
                                        "2012" = c(
                                                "Albania", "Belgium", "Bulgaria", "Cyprus", "Czechia", "Denmark",
                                                "Estonia", "Finland", "France", "Germany", "Hungary", "Iceland", "Ireland",
                                                "Italy", "Kosovo", "Lithuania", "Netherlands", "Norway", "Poland", "Portugal",
                                                "Russia", "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine",
                                                "United Kingdom"
                                        ),
                                        "2014" = c(
                                                "Austria", "Belgium", "Czechia", "Denmark", "Estonia", "Finland",
                                                "France", "Germany", "Hungary", "Ireland", "Lithuania", "Netherlands",
                                                "Norway", "Poland", "Portugal", "Slovenia", "Spain", "Sweden", "Switzerland",
                                                "United Kingdom"
                                        ),
                                        "2016" = c(
                                                "Austria", "Belgium", "Czechia", "Estonia", "Finland", "France",
                                                "Germany", "Hungary", "Iceland", "Ireland", "Italy", "Lithuania",
                                                "Netherlands", "Norway", "Poland", "Portugal", "Russia", "Slovenia", "Spain",
                                                "Sweden", "Switzerland", "United Kingdom"
                                        ),
                                        "2018" = c(
                                                "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia",
                                                "Denmark", "Estonia", "Finland", "France", "Germany", "Hungary", "Iceland",
                                                "Ireland", "Italy", "Latvia", "Lithuania", "Montenegro", "Netherlands",
                                                "Norway", "Poland", "Portugal", "Serbia", "Slovakia", "Slovenia", "Spain",
                                                "Sweden", "Switzerland", "United Kingdom"
                                        ),
                                        "2020" = c(
                                                "Belgium", "Bulgaria", "Croatia", "Czechia", "Estonia", "Finland",
                                                "France", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Lithuania",
                                                "Montenegro", "Netherlands", "North Macedonia", "Norway", "Portugal", "Slovakia",
                                                "Slovenia", "Switzerland", "United Kingdom"
                                        )
                                        # Add options for other years here
                                )
                                
                                
                                ## Get the selected year's participation options including labels
                                updated_country_options <- country_options[[as.character(year_selected)]]
                                
                                # Update the select input with variable labels
                                updatePickerInput(session, "countriesDropdown2", choices = updated_country_options,
                                                  selected = updated_country_options)
                        })
                        
                        
                        # Reactive object that filters data based on regions and countries dropdowns
                        filtered_data <- reactive({
                                
                                if (input$levelOfAnalysis2 %in% c("Europe", "Regions")) {
                                        
                                        data <- ess_raw |>
                                                filter(year == input$yearsDropdown2,
                                                       region %in% input$regionsDropdown2,
                                                       country %in% input$countriesDropdown2)
                                        
                                } else if (input$levelOfAnalysis2 == "Countries") {
                                        
                                        data <- ess_means |>
                                                filter(subgroup == input$subgroupDropdown2) |>
                                                filter(year == input$yearsDropdown2) |>
                                                filter(country %in% input$countriesDropdown2)
                                        
                                }
                                
                                return(data)
                                
                        })
                        
                        # Reactive object that computes survey means based on participation types
                        survey_means <- reactive({
                                
                                # Constructing the by formula based on the levelOfAnalysis2 input
                                if (input$levelOfAnalysis2 == "Europe") {
                                        
                                        des <- svydesign(ids = ~1, data = filtered_data(), weights = ~pspwght * pweight)
                                        
                                        # Computing the survey means
                                         means <- svyby(formula = as.formula(paste("~", input$participationDropdown2)),
                                                        na.rm = TRUE,
                                                        by = as.formula(paste("~", input$subgroupDropdown2)),
                                                        design = des,
                                                        FUN = svymean)
                                        
                                } else if (input$levelOfAnalysis2 == "Regions") {
                                        
                                        des <- svydesign(ids = ~1, data = filtered_data(), weights = ~pspwght * pweight)
                                        
                                        # Computing the survey means
                                        means <- svyby(formula = as.formula(paste("~", input$participationDropdown2)),
                                                       na.rm = TRUE,
                                                       by = as.formula(paste("~ region + ", input$subgroupDropdown2)),
                                                       design = des,
                                                       FUN = svymean)
                                        
                                } else {
                                        
                                        means <- filtered_data()
                                                
                                }
                                
                                return(means)
                                
                        })
                        
                        # Render the ggplot
                        output$subgroupPlot <- renderPlot({
                                
                                data <- as.data.frame(survey_means())
                                
                                if (input$levelOfAnalysis2 %in% c("Europe", "Regions")) {
                                
                                plot <- ggplot(data, aes(x = !!sym(input$subgroupDropdown2), 
                                                         y = !!sym(input$participationDropdown2), 
                                                         fill = !!sym(input$subgroupDropdown2)))
                                } else {
                                        
                                plot <- ggplot(data, aes(x = subgroup_value, 
                                                         y = !!sym(input$participationDropdown2), 
                                                         fill = subgroup_value))
                                
                                }
                                
                                
                                plot <- plot +
                                        geom_bar(stat = "identity") +
                                        labs(title = "\n",
                                             x = paste("\n", subgroup_labels[input$subgroupDropdown2]),
                                             y = paste(participation_labels[input$participationDropdown2], "\n"),
                                             color = "") +
                                        theme_bw() +
                                        theme(legend.position = "none",
                                              strip.text = element_text(size = 20),
                                              legend.title = element_text(size = 20),
                                              legend.text = element_text(size = 20),
                                              axis.text = element_text(size = 20),
                                              axis.title = element_text(size = 20)) +
                                        guides(label.hjust = 0) +
                                        scale_y_continuous(limits = c(0, 1),
                                                           breaks = c(0.25, 0.75),
                                                           labels = function(x) paste0(x*100, "%"))
                                
                                # Check if the level of analysis is 'Countries' and set height accordingly
                                if (input$levelOfAnalysis2 == "Countries") {
                                        plot <- plot + facet_wrap(~country)
                                        # Set a larger height for the plot when faceted by country
                                        plotHeight <- 1500 # Adjust the height value as needed
                                } else if (input$levelOfAnalysis2 == "Regions") {
                                        plot <- plot + facet_wrap(~region)
                                        # Use default height when faceted by region
                                        plotHeight <- 800 # Adjust the height value as needed
                                } else {
                                        # Use default height for other cases
                                        plotHeight <- 800 # Adjust the height value as needed
                                }
                                
                                # Return the plot with the specified height
                                return(plot)
                        }, height = function() { 
                                # Use reactive to return the height based on the input$levelOfAnalysis1 value
                                if (input$levelOfAnalysis2 == "Countries") {
                                        return(1500) # This should match the plotHeight for "Countries" above
                                } else {
                                        return(800) # This should match the default plotHeight above
                                }
                             
                        })
                        
                }
        })
}

# Run the application 
shinyApp(ui = ui, server = server)