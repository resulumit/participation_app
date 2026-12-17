# load the required libraries ---------------------------------------------

# labels, dropdowns, plots, tables, messages, and downloads are in the R folder, which shiny loads by itself

library(rio)
library(tidyverse)
library(shiny)
library(shinyWidgets)
library(markdown)

# data --------------------------------------------------------------------

# created with data_cleaning.R
ess_means <- import("ess_means.Rdata")

ess_years <- rev(unique(sort(ess_means$year)))
ess_regions <- sort(unique(ess_means$region))
ess_countries <- sort(unique(ess_means$country))

# countries with data in every year
ess_countries_same <- ess_means |>
        filter(level == "country", is.na(subgroup)) |>
        count(country) |>
        filter(n == length(ess_years)) |>
        pull(country)

# ui ----------------------------------------------------------------------

# each analysis has a plot, and a table with the same data
panel_analysis <- function(title, id, description) {
        
        tabPanel(title, 
                 br(),
                 helpText(description),
                 tabsetPanel(type = "pills",
                             tabPanel("Plot", 
                                      div(align = "right", uiOutput(paste0(id, "Button"))),
                                      plotOutput(paste0(id, "Plot"))),
                             tabPanel("Table", 
                                      br(),
                                      helpText("Percentages are weighted.",
                                               "Respondents are the number of people with a valid answer."),
                                      tableOutput(paste0(id, "Table")))))
}

ui <- fluidPage(
        
        lang = "en",
        
        # larger messages when there are no data
        tags$head(tags$style(".shiny-output-error-validation {color: #333333; font-size: 18px; padding: 20px 0;}")),
        
        titlePanel("Political Participation in Europe"),
        
        helpText("An app that visualises data on political participation in Europe", HTML("&mdash;"),
                 "by", a("Resul Umit", href = "https://resulumit.com")),
        
        sidebarLayout(
                # hide the dropdowns in the notes, where there is nothing to select
                column(4,
                       conditionalPanel(
                               condition = "input.tabs != 'Notes'",
                               wellPanel(
                                        conditionalPanel(
                                                condition = "input.tabs == 'Longitudinal Analysis'",
                                
                                                dropdown_level(1, ess_regions, ess_countries, ess_countries_same),
                                
                                                dropdown_multiple("participationDropdown1", "Participation Forms",
                                                                  choices = label_choices(all_labels),
                                                                  selected = c("voted", "contplt"))
                                        ),
                        
                                        conditionalPanel(
                                                condition = "input.tabs == 'Subgroup Analysis'",
                                
                                                dropdown_level(2, ess_regions, ess_countries, ess_countries_same),
                                
                                                selectInput("subgroupDropdown2",
                                                            label = "Respondent Subgroup",
                                                            choices = label_choices(subgroup_labels),
                                                            selected = "uni"),
                                
                                                selectInput("participationDropdown2",
                                                            label = "Participation Form",
                                                            choices = label_choices(participation_labels),
                                                            selected = "voted"),
                                
                                                dropdown_multiple("yearsDropdown2", "Year(s)", 
                                                                  choices = ess_years,
                                                                  selected = max(ess_years))
                                        ),
                        
                                        conditionalPanel(
                                                condition = "input.tabs == 'Correlation Analysis'",
                                
                                                selectInput("pointsDropdown3",
                                                            label = "Each Point Is",
                                                            choices = c("A year" = "year", 
                                                                        "A country" = "country"),
                                                            selected = "year"),
                                
                                                conditionalPanel(
                                                        condition = "input.pointsDropdown3 == 'year'",
                                                        dropdown_level(3, ess_regions, ess_countries, ess_countries_same)
                                                ),
                                
                                                conditionalPanel(
                                                        condition = "input.pointsDropdown3 == 'country'",
                                                        dropdown_multiple("pointsCountries3", "Countries", ess_countries)
                                                ),
                                
                                                selectInput("yDropdown3",
                                                            label = "Y Axis",
                                                            choices = label_choices(all_labels),
                                                            selected = "voted"),
                                
                                                selectInput("xDropdown3",
                                                            label = "X Axis",
                                                            choices = label_choices(all_labels),
                                                            selected = "contplt"),
                                
                                                dropdown_multiple("yearsDropdown3", "Year(s)", 
                                                                  choices = ess_years)
                                        )
                               )
                       )
                ),
                
                mainPanel(
                        tabsetPanel(id = "tabs",
                                    panel_analysis("Longitudinal Analysis", "longitudinal",
                                                   "Percentage of people who participated, in each year."),
                                    panel_analysis("Subgroup Analysis", "subgroup",
                                                   "Percentage of people who participated, in each subgroup."),
                                    panel_analysis("Correlation Analysis", "correlation",
                                                   textOutput("correlationDescription", inline = TRUE)),
                                    tabPanel("Notes", includeMarkdown("notes.md"))
                        )
                )
        )
)

# server ------------------------------------------------------------------

# keep the rows for the selected level, and for the selected regions or countries
filter_level <- function(data, selected_level, regions, countries) {
        
        data <- data |>
                filter(level == selected_level)
        
        if (selected_level == "region") {
                
                need_selection(regions, "region")
                data <- data |>
                        filter(region %in% regions)
                
        } else if (selected_level == "country") {
                
                need_selection(countries, "country")
                data <- data |>
                        filter(country %in% countries)
        }
        
        return(data)
}

# participation forms with any data, as not every question is asked every year
available_forms <- function(data, labels) {
        
        available <- sapply(names(labels), function(x) any(!is.na(data[[x]])))
        
        return(label_choices(labels[available]))
}

# keep the current selection if it is still available
keep_selected <- function(selected, choices, default) {
        
        if (selected %in% choices) selected else default
}

# keep the selected countries as well, unless all of them are selected
keep_countries <- function(selected, before, after) {
        
        kept <- intersect(selected, after)
        
        if (length(kept) == 0 || setequal(selected, before)) after else kept
}

server <- function(input, output, session) {
        
        # longitudinal: server ----------------------------------------------------
        
        longitudinal_data <- reactive({
                
                need_selection(input$participationDropdown1, "form of participation")
                
                ess_means |>
                        filter(is.na(subgroup)) |>
                        filter_level(input$levelOfAnalysis1, 
                                     input$regionsDropdown1, input$countriesDropdown1) |>
                        filter(if_any(all_of(input$participationDropdown1), ~ !is.na(.)))
        })
        
        longitudinal_plot <- reactive({
                
                plot_longitudinal(longitudinal_data(),
                                  participation = input$participationDropdown1, 
                                  level = input$levelOfAnalysis1,
                                  years = ess_years)
        })
        
        longitudinal_height <- reactive({
                
                height_level(input$levelOfAnalysis1, input$regionsDropdown1, input$countriesDropdown1)
        })
        
        output$longitudinalPlot <- renderPlot(longitudinal_plot(), height = function() longitudinal_height())
        
        output$longitudinalButton <- button_download("longitudinalDownload", longitudinal_plot)
        
        output$longitudinalDownload <- download_plot("longitudinal", longitudinal_plot, longitudinal_height)
        
        output$longitudinalTable <- renderTable({
                
                table_means(longitudinal_data(),
                            participation = input$participationDropdown1, 
                            level = input$levelOfAnalysis1)
        })
        
        # subgroup: server --------------------------------------------------------
        
        subgroup_means <- reactive({
                
                need_selection(input$yearsDropdown2, "year")
                
                ess_means |>
                        filter(year %in% input$yearsDropdown2,
                               subgroup == input$subgroupDropdown2)
        })
        
        countries_before2 <- reactiveVal(ess_countries)
        
        observeEvent(subgroup_means(), {
                
                countries <- sort(unique(subgroup_means()$country))
                
                updatePickerInput(session, "countriesDropdown2",
                                  choices = countries,
                                  selected = keep_countries(input$countriesDropdown2, 
                                                            before = countries_before2(), 
                                                            after = countries))
                
                countries_before2(countries)
        })
        
        observeEvent(list(subgroup_means(), input$countriesDropdown2), {
                
                forms <- subgroup_means() |>
                        filter(country %in% input$countriesDropdown2) |>
                        available_forms(participation_labels)
                
                updateSelectInput(session, "participationDropdown2",
                                  choices = forms,
                                  selected = keep_selected(input$participationDropdown2, forms, "voted"))
        })
        
        subgroup_data <- reactive({
                
                subgroup_means() |>
                        filter_level(input$levelOfAnalysis2, 
                                     input$regionsDropdown2, input$countriesDropdown2) |>
                        need_data(input$participationDropdown2)
        })
        
        subgroup_plot <- reactive({
                
                plot_subgroup(subgroup_data(),
                              participation = input$participationDropdown2,
                              subgroup = input$subgroupDropdown2,
                              level = input$levelOfAnalysis2,
                              years = input$yearsDropdown2)
        })
        
        subgroup_height <- reactive({
                
                height_level(input$levelOfAnalysis2, input$regionsDropdown2, input$countriesDropdown2)
        })
        
        output$subgroupPlot <- renderPlot(subgroup_plot(), height = function() subgroup_height())
        
        output$subgroupButton <- button_download("subgroupDownload", subgroup_plot)
        
        output$subgroupDownload <- download_plot("subgroup", subgroup_plot, subgroup_height)
        
        output$subgroupTable <- renderTable({
                
                table_means(subgroup_data(),
                            participation = input$participationDropdown2,
                            level = input$levelOfAnalysis2,
                            subgroup = input$subgroupDropdown2)
        })
        
        # correlation: server -----------------------------------------------------
        
        correlation_means <- reactive({
                
                need_selection(input$yearsDropdown3, "year")
                
                ess_means |>
                        filter(year %in% input$yearsDropdown3,
                               is.na(subgroup))
        })
        
        # one year is enough if the points are countries
        observeEvent(input$pointsDropdown3, {
                
                updatePickerInput(session, "yearsDropdown3",
                                  selected = if (input$pointsDropdown3 == "country") max(ess_years) else ess_years)
        }, ignoreInit = TRUE)
        
        output$correlationDescription <- renderText({
                
                if (input$pointsDropdown3 == "country") {
                        "Each point is a country, and all countries count equally. The line shows the linear trend."
                } else {
                        "Each point is a year. The line shows the linear trend."
                }
        })
        
        # if the points are countries, the level is always country
        correlation_level <- reactive({
                
                if (input$pointsDropdown3 == "country") "country" else input$levelOfAnalysis3
        })
        
        correlation_countries <- reactive({
                
                if (input$pointsDropdown3 == "country") input$pointsCountries3 else input$countriesDropdown3
        })
        
        countries_before3 <- reactiveVal(ess_countries)
        
        observeEvent(correlation_means(), {
                
                countries <- sort(unique(correlation_means()$country))
                
                updatePickerInput(session, "countriesDropdown3",
                                  choices = countries,
                                  selected = keep_countries(input$countriesDropdown3, 
                                                            before = countries_before3(), 
                                                            after = countries))
                
                countries_before3(countries)
        })
        
        observeEvent(list(correlation_means(), correlation_countries()), {
                
                forms <- correlation_means() |>
                        filter(country %in% correlation_countries()) |>
                        available_forms(all_labels)
                
                updateSelectInput(session, "yDropdown3",
                                  choices = forms,
                                  selected = keep_selected(input$yDropdown3, forms, "voted"))
                
                updateSelectInput(session, "xDropdown3",
                                  choices = forms,
                                  selected = keep_selected(input$xDropdown3, forms, "contplt"))
        })
        
        correlation_data <- reactive({
                
                correlation_means() |>
                        filter_level(correlation_level(), 
                                     input$regionsDropdown3, correlation_countries()) |>
                        need_data(c(input$xDropdown3, input$yDropdown3))
        })
        
        correlation_plot <- reactive({
                
                correlation_data() |>
                        need_points(input$xDropdown3, input$yDropdown3, input$pointsDropdown3) |>
                        plot_correlation(x = input$xDropdown3, 
                                         y = input$yDropdown3,
                                         level = correlation_level(),
                                         years = input$yearsDropdown3,
                                         points = input$pointsDropdown3)
        })
        
        correlation_height <- reactive({
                
                if (input$pointsDropdown3 == "country") {
                        height_years(input$yearsDropdown3)
                } else {
                        height_level(input$levelOfAnalysis3, input$regionsDropdown3, input$countriesDropdown3)
                }
        })
        
        output$correlationPlot <- renderPlot(correlation_plot(), height = function() correlation_height())
        
        output$correlationButton <- button_download("correlationDownload", correlation_plot)
        
        output$correlationDownload <- download_plot("correlation", correlation_plot, correlation_height)
        
        output$correlationTable <- renderTable({
                
                table_correlation(correlation_data(),
                                  x = input$xDropdown3, 
                                  y = input$yDropdown3,
                                  level = correlation_level())
        })
}

# run the application -----------------------------------------------------

shinyApp(ui = ui, server = server)
