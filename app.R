library(rio)
library(tidyverse)
library(shiny)
library(shinyWidgets)
library(markdown)

# Load the dataset
ess_means <- import("ess_means.Rdata")

# Create a mapping between values and labels
subgroup_labels <- c(
        "uni" = "University student or graduate",
        "gender" = "Gender",
        "agea" = "Age",
        "electorate" = "Electorate",
        "hinctnta" = "Household income",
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
        "contplt" = "Contacted a politician",
        "badge" = "Displayed campaign sticker",
        "donprty" = "Donated to a party",
        "ilglpst" = "Participated in illegal protest activities",
        "pstplonl" = "Posted about politics online",
        "sgnptit" = "Signed a petition",
        "volunfp" = "Volunteered for an organisation",
        "voted" = "Voted in the last national election",
        "wrkprty" = "Worked in a political party or action group",
        "wrkorg" = "Worked in another organization or association",
        "voted_par" = "Turnout: parliamentary (electoral data)",
        "voted_pre" = "Turnout: presidential (electoral data)", 
        "voted_ep" = "Turnout: European (electoral data)"
)

# Define UI for the app
ui <- fluidPage(
        
        # Application title
        titlePanel("Political Participation in Europe"),
        
        # Help text ----
        helpText("An app that visualises data on political participation in Europe", HTML("&mdash;"),
                 "by", a("Resul Umit", href = "https://resulumit.com")),
        
        # Sidebar layout with input
        sidebarLayout(
                sidebarPanel(
                        # Remove deselect all from dropdowns
                        #tags$style(".bs-deselect-all {display: none;}"),
                        
                        conditionalPanel(
                                condition = "input.tabs == 'Longitudinal Analysis'",
                                
                                # Level of Analysis Dropdown
                                selectInput("levelOfAnalysis1", 
                                            label = "Level of Analysis", 
                                            choices = c("Europe" = "europe", 
                                                        "Regions" = "region", 
                                                        "Countries" = "country"),
                                            selected = "europe"),
                                
                                # Regions Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis1 == 'region'",
                                        
                                pickerInput("regionsDropdown1", 
                                            label = "Regions", 
                                            choices = sort(unique(ess_means$region)),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = sort(unique(ess_means$region)))
                                ),
                                
                                # Countries Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis1 == 'country'",
                                pickerInput("countriesDropdown1", 
                                            label = "Countries", 
                                            choices = sort(unique(ess_means$country)),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = sort(unique(ess_means$country)))
                                ),
                                
                                # Participation Types Dropdown
                                pickerInput("participationDropdown1",
                                            label = "Participation Forms",
                                            choices = setNames(names(participation_labels), participation_labels),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = c("voted", "contplt"))
                        ),
                        
                        conditionalPanel(
                                condition = "input.tabs == 'Subgroup Analysis'",
                                
                                # Level of Analysis Dropdown
                                selectInput("levelOfAnalysis2", 
                                            label = "Level of Analysis", 
                                            choices = c("Europe" = "europe", 
                                                        "Regions" = "region", 
                                                        "Countries" = "country"),
                                            selected = "europe"),
                                
                                # Regions Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis2 == 'region'",
                                        pickerInput("regionsDropdown2", 
                                                    label = "Regions", 
                                                    choices = sort(unique(ess_means$region)),
                                                    options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                                    multiple = TRUE,
                                                    selected = sort(unique(ess_means$region)))
                                ),
                                
                                # Countries Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis2 == 'country'",
                                        pickerInput("countriesDropdown2", 
                                                    label = "Countries", 
                                                    choices = sort(unique(ess_means$country)),
                                                    options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                                    multiple = TRUE,
                                                    selected = sort(unique(ess_means$country)))
                                ),
                                
                                # Subgroups
                                selectInput("subgroupDropdown2",
                                            label = "Respondent Subgroup",
                                            choices = c("University student or graduate" = "uni",
                                                        "Gender" = "gender",
                                                        "Age" = "agea",
                                                        "Electorate" = "electorate",
                                                        "Household income" = "hinctnta",
                                                        "Citizen of country" = "ctzcntr",
                                                        "Born in country" = "brncntr",
                                                        "Belongs to religion or denomination" = "rlgblg",
                                                        "Member of a group discriminated against in country" = "dscrgrp",
                                                        "Unemployed" = "uemp12m",
                                                        "Member of a trade union" = "mbtru"),
                                            selected = "uni"),
                                
                                # Participation Types Dropdown
                                selectInput("participationDropdown2",
                                            label = "Participation Form",
                                            choices = setNames(names(participation_labels), participation_labels),
                                            selected = "voted"),
                                
                                # Years
                                pickerInput("yearsDropdown2", 
                                            label = "Year(s)", 
                                            choices = rev(seq(2002, 2020, by = 2)),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = 2020),
                        ),
                        
                        conditionalPanel(
                                condition = "input.tabs == 'Correlation Analysis'",
                                
                                # Level of Analysis Dropdown
                                selectInput("levelOfAnalysis3", 
                                            label = "Level of Analysis", 
                                            choices = c("Europe" = "europe", 
                                                        "Regions" = "region", 
                                                        "Countries" = "country"),
                                            selected = "europe"),
                                
                                # Regions Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis3 == 'region'",
                                        pickerInput("regionsDropdown3", 
                                                    label = "Regions", 
                                                    choices = sort(unique(ess_means$region)),
                                                    options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                                    multiple = TRUE,
                                                    selected = sort(unique(ess_means$region)))
                                ),
                                
                                # Countries Dropdown
                                conditionalPanel(
                                        condition = "input.levelOfAnalysis3 == 'country'",
                                        pickerInput("countriesDropdown3", 
                                                    label = "Countries", 
                                                    choices = sort(unique(ess_means$country)),
                                                    options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                                    multiple = TRUE,
                                                    selected = sort(unique(ess_means$country)))
                                ),
                                
                                # Y axis
                                selectInput("yDropdown3",
                                            label = "Y Axis",
                                            choices = setNames(names(participation_labels), participation_labels),
                                            selected = "voted"),
                                
                                # X axis
                                selectInput("xDropdown3",
                                            label = "X Axis",
                                            choices = setNames(names(participation_labels), participation_labels),
                                            selected = "contplt"),
                               
                                # Years
                                pickerInput("yearsDropdown3", 
                                            label = "Year(s)", 
                                            choices = rev(seq(2002, 2020, by = 2)),
                                            options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                                            multiple = TRUE,
                                            selected = 2020)
                                
                        )
                ),
                
                # Main panel for displaying outputs
                mainPanel(
                        tabsetPanel(id = "tabs",
                                    tabPanel("Longitudinal Analysis", plotOutput("longitudinalPlot")),
                                    tabPanel("Subgroup Analysis", plotOutput("subgroupPlot")),
                                    tabPanel("Correlation Analysis", plotOutput("correlationPlot")),
                                    tabPanel("Notes", includeMarkdown("notes.md"))
                        )
                )
        )
)

# Define server logic
server <- function(input, output, session) {


# longitudinal: server ----------------------------------------------------

        observe({
                if (input$tabs == "Longitudinal Analysis") {
                        
                        # Reactive object that filters data based on regions and countries dropdowns
                        survey_means <- reactive({
                                        
                                        data <- ess_means |>
                                                filter(level == input$levelOfAnalysis1) |>
                                                filter(is.na(subgroup))
                                        
                                        if (input$levelOfAnalysis1 == "region") {
                                             
                                                data <- data |>
                                                        filter(region %in% input$regionsDropdown1)
                                                
                                        } else if (input$levelOfAnalysis1 == "country") {
                                                
                                                data <- data |>
                                                        filter(country %in% input$countriesDropdown1)
                                                
                                        }
                                        
                                return(data)
                        })
                        
                        
                        # Render the ggplot
                        output$longitudinalPlot <- renderPlot({
                                
                                req(input$regionsDropdown1)
                                req(input$countriesDropdown1)
                                req(input$participationDropdown1)
                                
                                
                                data <- as.data.frame(survey_means())
                                
                                # Convert the survey_means data to long format for ggplot2
                                long_data <- tidyr::pivot_longer(data,
                                                                 cols = input$participationDropdown1, 
                                                                 names_to = "participation_type", values_to = "mean_value") |>
                                        filter(!is.na(mean_value))
                                
                                plot <- ggplot(long_data, aes(x = year, y = mean_value, color = participation_type)) +
                                        geom_line(linewidth = 3) +
                                        geom_point(size = 4) +
                                        labs(title = "\n",
                                             x = "Year",
                                             y = "Average Value",
                                             color = "") +
                                        theme_bw() +
                                        theme(  legend.position = "top",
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
                                        scale_color_discrete(labels = participation_labels)
                                
                                
                                if (input$levelOfAnalysis1 == "europe") {
                                        
                                        plotHeight <- 600
                                        
                                } else if (input$levelOfAnalysis1 == "region") {
                                      
                                        plot <- plot + facet_wrap(~region, ncol = 2)
                                        plotHeight <- max(400, ceiling(length(input$regionsDropdown1) / 2) * 400)
                                        
                                } else if (input$levelOfAnalysis1 == "country") {
                                        
                                        plot <- plot + facet_wrap(~country, ncol = 4)
                                        plotHeight <- max(400, ceiling(length(input$countriesDropdown1) / 4) * 400)
                                }
                                
                                # Return the plot with the specified height
                                return(plot)
                                
                        }, height = function() { 
                                
                                # Use reactive to return the height based on the input$levelOfAnalysis1 value
                                if (input$levelOfAnalysis1 == "europe") {
                                        
                                        return(600) # This should match the plotHeight for "countries" above
                               
                                 } else if (input$levelOfAnalysis1 == "region")  {
                                         
                                        return(max(400, ceiling(length(input$regionsDropdown1) / 2) * 400))
                                         
                                 } else if (input$levelOfAnalysis1 == "country") {
                                         
                                         return(max(400, ceiling(length(input$countriesDropdown1) / 4) * 400))  
                                }
                        })
                        

# subgroup: server --------------------------------------------------------

                } else if (input$tabs == "Subgroup Analysis") {
                        
                        observeEvent(c(input$yearsDropdown2, input$subgroupDropdown2), {
                                
                                if (length(input$yearsDropdown2) > 0) {

                                filtered_data <- ess_means |>
                                        filter(year %in% input$yearsDropdown2,
                                               subgroup == input$subgroupDropdown2)

                                available_countries <- na.omit(unique(filtered_data$country))

                                updatePickerInput(session,
                                                  "countriesDropdown2",
                                                  choices = available_countries,
                                                  selected = available_countries)
                                }
                        })

                        observeEvent(c(input$yearsDropdown2, input$subgroupDropdown2, input$countriesDropdown2), {
                                
                                if (length(input$yearsDropdown2) > 0) {

                                filtered_data <- ess_means |>
                                        filter(year %in% input$yearsDropdown2,
                                               subgroup == input$subgroupDropdown2,
                                               country %in% input$countriesDropdown2)

                                # Extract the column names from the participation_labels
                                participation_form_cols <- names(participation_labels)[!names(participation_labels) %in% c("voted_par", "voted_pre", "voted_ep")]

                                # Identify which participation forms have non-missing data
                                available_participations <- participation_form_cols[sapply(participation_form_cols, function(col) {
                                        any(!is.na(filtered_data[[col]]))
                                })]

                                # Update the participation forms dropdown with available options
                                updateSelectInput(session,
                                                  "participationDropdown2",
                                                  choices = setNames(names(participation_labels)[names(participation_labels) %in% available_participations], 
                                                                     participation_labels[names(participation_labels) %in% available_participations]))
                                }
                        })

                        
                        # Reactive object that filters data based on regions and countries dropdowns
                        survey_means <- reactive({
                                
                                data <- ess_means |>
                                        filter(year %in% input$yearsDropdown2,
                                               level == input$levelOfAnalysis2,
                                               subgroup == input$subgroupDropdown2) |>
                                        filter(!is.na(subgroup))
                                
                                if (input$levelOfAnalysis2 == "region") {
                                        
                                        data <- data |>
                                                filter(level == "region") |>
                                                filter(region %in% input$regionsDropdown2)
                                        
                                } else if (input$levelOfAnalysis2 == "country") {
                                        
                                        data <- data |>
                                                filter(level == "country") |>
                                                filter(country %in% input$countriesDropdown2)
                                        
                                }
                                
                                return(data)
                        })
                        
                        
                        # Render the ggplot for the subgroup tab
                        output$subgroupPlot <- renderPlot({
                                
                                req(input$countriesDropdown2)
                                
                                data <- as.data.frame(survey_means())
                                
                                if (length(input$yearsDropdown2) == 1) {
                                        
                                        plot <- ggplot(data, aes(x = subgroup_value, 
                                                                 y = !!sym(input$participationDropdown2), 
                                                                 fill = subgroup_value)) +
                                                geom_bar(stat = "identity") +
                                                labs(title = "\n",
                                                     x = paste("\n", subgroup_labels[input$subgroupDropdown2]),
                                                         color = "",
                                                     y = paste(participation_labels[input$participationDropdown2], "\n")) +
                                                theme_bw() +
                                                theme(legend.position = "none",
                                                      legend.title = element_text(size = 20),
                                                      strip.text = element_text(size = 20),
                                                      legend.text = element_text(size = 20),
                                                      axis.title = element_text(size = 20),
                                                      axis.text = element_text(size = 20)) +
                                                scale_y_continuous(limits = c(0, 1),
                                                                   breaks = c(0.25, 0.75),
                                                                   labels = function(x) paste0(x*100, "%"))
                                        
                                } else if (length(input$yearsDropdown2) > 1) {
                                        
                                        # Define a named vector that maps variable names to legend titles
                                        legend_titles <- c(
                                                "uni" = "University student or graduate",
                                                "gender" = "Gender",
                                                "agea" = "Age",
                                                "electorate" = "Electorate",
                                                "hinctnta" = "Household income",
                                                "ctzcntr" = "Citizen of country",
                                                "brncntr" = "Born in country",
                                                "rlgblg" = "Belongs to religion or denomination",
                                                "dscrgrp" = "Member of a group discriminated against in country",
                                                "uemp12m" = "Unemployed",
                                                "mbtru" = "Member of a trade union"
                                        )
                                        
                                        # Get the unique years from the filtered data
                                        unique_years <- unique(data$year)
                                        
                                        # Create a dynamic legend title based on the selected variable
                                        selected_legend_title <- legend_titles[input$subgroupDropdown2]
                                        
                                        plot <- ggplot(data, aes(x = year, y = !!sym(input$participationDropdown2), 
                                                                 color = subgroup_value)) +
                                                geom_line(linewidth = 3) +
                                                geom_point(size = 4) +
                                                labs(title = "\n",
                                                     x = "",
                                                     y = paste(participation_labels[input$participationDropdown2], "\n")) +
                                                theme_bw() +
                                                theme(  legend.position = "top",
                                                        legend.title = element_text(size = 20),
                                                        strip.text = element_text(size = 20),
                                                        legend.text = element_text(size = 20),
                                                        axis.title = element_text(size = 20),
                                                        axis.text = element_text(size = 20)) +
                                                scale_y_continuous(limits = c(0, 1),
                                                                   breaks = c(0.25, 0.75),
                                                                   labels = function(x) paste0(x*100, "%")) +
                                                scale_x_continuous(breaks = unique_years,
                                                                   labels = as.character(unique_years)) +
                                                guides(color = guide_legend(title = selected_legend_title))
                                        
                                }
                                
                                
                                if (input$levelOfAnalysis2 == "europe") {
                                        
                                        plotHeight <- 600
                                        
                                } else if (input$levelOfAnalysis2 == "region") {
                                        
                                        plot <- plot + facet_wrap(~region, ncol = 2)
                                        plotHeight <- max(400, ceiling(length(input$regionsDropdown2) / 2) * 400)
                                        
                                } else if (input$levelOfAnalysis2 == "country") {
                                        
                                        plot <- plot + facet_wrap(~country, ncol = 4)
                                        plotHeight <- max(400, ceiling(length(input$countriesDropdown2) / 4) * 400)
                                }
                                
                                # Return the plot with the specified height
                                return(plot)
                                
                        }, height = function() { 
                                
                                # Use reactive to return the height based on the input$levelOfAnalysis1 value
                                if (input$levelOfAnalysis2 == "europe") {
                                        
                                        return(600) # This should match the plotHeight for "countries" above
                                        
                                } else if (input$levelOfAnalysis2 == "region")  {
                                        
                                        return(max(400, ceiling(length(input$regionsDropdown2) / 2) * 400))
                                        
                                } else if (input$levelOfAnalysis2 == "country") {
                                        
                                        return(max(400, ceiling(length(input$countriesDropdown2) / 4) * 400))  
                                }
                        })

# correlation: server -----------------------------------------------------

                } else if (input$tabs == "Correlation Analysis") {
                        
                        observeEvent(input$yearsDropdown3, {
                                
                                if (length(input$yearsDropdown3) > 0) {
                                
                                filtered_data <- ess_means |>
                                        filter(year %in% input$yearsDropdown3)
                                
                                available_countries <- na.omit(unique(filtered_data$country))
                                
                                updatePickerInput(session,
                                                  "countriesDropdown3",
                                                  choices = available_countries,
                                                  selected = available_countries)
                        }
                        
                        })
                        
                        observeEvent(c(input$yearsDropdown3, input$countriesDropdown3), {
                                
                                filtered_data <- ess_means |>
                                        filter(year %in% input$yearsDropdown2,
                                               country %in% input$countriesDropdown2)
                                
                                # Extract the column names from the participation_labels
                                participation_form_cols <- names(participation_labels)[!names(participation_labels) %in% c("voted_par", "voted_pre", "voted_ep")]
                                
                                # Identify which participation forms have non-missing data
                                available_participations <- participation_form_cols[sapply(participation_form_cols, function(col) {
                                        any(!is.na(filtered_data[[col]]))
                                })]
                                
                                # Update the participation forms dropdowns with available options
                                updateSelectInput(session,
                                                  "yDropdown3",
                                                  choices = setNames(names(participation_labels)[names(participation_labels) %in% available_participations], 
                                                                     participation_labels[names(participation_labels) %in% available_participations]),
                                                  selected = "voted")
                                
                                updateSelectInput(session,
                                                  "xDropdown3",
                                                  choices = setNames(names(participation_labels)[names(participation_labels) %in% available_participations], 
                                                                     participation_labels[names(participation_labels) %in% available_participations]),
                                                  selected = "demo")
                        })
                        
                        
                        survey_means <- reactive({
                                
                                data <- ess_means |>
                                        filter(year %in% input$yearsDropdown3)
                                
                                if (input$levelOfAnalysis3 == "europe") {
                                        
                                        data <- data |>
                                                filter(level == "europe")
                                        
                                } else if (input$levelOfAnalysis3 == "region") {
                                        
                                        data <- data |>
                                                filter(level == "region") |>
                                                filter(region %in% input$regionsDropdown3)
                                        
                                } else if (input$levelOfAnalysis3 == "country") {
                                        
                                        data <- data |>
                                                filter(level == "country") |>
                                                filter(country %in% input$countriesDropdown3)
                                        
                                }
                                
                                return(data)
                                
                        })
                        
                        # Render the ggplot for the subgroup tab
                        output$correlationPlot <- renderPlot({
                        
                                req(input$countriesDropdown3)
                                
                                if (length(input$yearsDropdown3) == 1) {
                                        
                                plot <- ggplot(survey_means(), 
                                               aes(x = !!sym(input$xDropdown3), y = !!sym(input$yDropdown3))) +
                                        geom_point(size = 4) +
                                        geom_smooth(method = "lm", formula = "y ~ x",
                                                    se = FALSE, color = "gray20") +
                                        labs(title = "\n",
                                             x = paste("\n", participation_labels[input$xDropdown3]),
                                             y = paste(participation_labels[input$yDropdown3], "\n")) +
                                        theme_bw() +
                                        theme(  legend.position = "top",
                                                legend.title = element_text(size = 20),
                                                strip.text = element_text(size = 20),
                                                legend.text = element_text(size = 20),
                                                axis.title = element_text(size = 20),
                                                axis.text.x = element_text(angle = 90, hjust = 1),
                                                axis.text = element_text(size = 20)) +
                                        scale_x_continuous(labels = function(x) paste0(x*100, "%")) +
                                        scale_y_continuous(labels = function(x) paste0(x*100, "%"))
                                
                                } else if (length(input$yearsDropdown3) > 1) {
                                        
                                        # Create a custom color palette with a unique color for each year
                                        custom_palette <- scales::hue_pal()(length(unique(input$yearsDropdown3)))
                                        
                                        plot <- ggplot(survey_means(), 
                                                       aes(x = !!sym(input$xDropdown3), 
                                                           y = !!sym(input$yDropdown3),
                                                           colour = factor(year))) +
                                                geom_point(size = 4) +
                                                geom_smooth(method = "lm", formula = "y ~ x",
                                                            se = FALSE, color = "gray20") +
                                                labs(title = "\n",
                                                     x = paste("\n", participation_labels[input$xDropdown3]),
                                                     y = paste(participation_labels[input$yDropdown3], "\n")) +
                                                theme_bw() +
                                                theme(  legend.position = "top",
                                                        legend.title = element_text(size = 20),
                                                        strip.text = element_text(size = 20),
                                                        legend.text = element_text(size = 20),
                                                        axis.title = element_text(size = 20),
                                                        axis.text.x = element_text(angle = 90, hjust = 1),
                                                        axis.text = element_text(size = 20)) +
                                                scale_x_continuous(labels = function(x) paste0(x*100, "%")) +
                                                scale_y_continuous(labels = function(x) paste0(x*100, "%")) +
                                                scale_colour_grey(name = "")
                                        
                                }
                                
                                
                                if (input$levelOfAnalysis3 == "europe") {
                                        
                                        plotHeight <- 600
                                        
                                } else if (input$levelOfAnalysis3 == "region") {
                                        
                                        plot <- plot + facet_wrap(~region, ncol = 2)
                                        plotHeight <- max(400, ceiling(length(input$regionsDropdown3) / 2) * 400)
                                        
                                } else if (input$levelOfAnalysis3 == "country") {
                                        
                                        plot <- plot + facet_wrap(~country, ncol = 4)
                                        plotHeight <- max(400, ceiling(length(input$countriesDropdown3) / 4) * 400)
                                }
                                
                                # Return the plot with the specified height
                                return(plot)
                                
                        }, height = function() { 
                                
                                # Use reactive to return the height based on the input$levelOfAnalysis1 value
                                if (input$levelOfAnalysis3 == "europe") {
                                        
                                        return(600) # This should match the plotHeight for "countries" above
                                        
                                } else if (input$levelOfAnalysis3 == "region")  {
                                        
                                        return(max(400, ceiling(length(input$regionsDropdown3) / 2) * 400))
                                        
                                } else if (input$levelOfAnalysis3 == "country") {
                                        
                                        return(max(400, ceiling(length(input$countriesDropdown3) / 4) * 400))  
                                }
                        })
                        
                }
        })
}

# Run the application 
shinyApp(ui = ui, server = server)