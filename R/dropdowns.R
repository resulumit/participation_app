# dropdowns ---------------------------------------------------------------

# each tab has its own dropdowns, numbered from 1 to 3

dropdown_multiple <- function(id, label, choices, selected = choices) {
        
        pickerInput(id, 
                    label = label, 
                    choices = choices,
                    options = list(`actions-box` = TRUE, `selected-text-format` = "count"),
                    multiple = TRUE,
                    selected = selected)
}

# level of analysis, followed by regions or countries if needed
dropdown_level <- function(tab, regions, countries, countries_same) {
        
        level <- paste0("levelOfAnalysis", tab)
        
        tagList(
                selectInput(level, 
                            label = "Level of Analysis", 
                            choices = setNames(c("europe", "europe_same", "region", "country"),
                                               c("Europe", 
                                                 paste0("Europe (same ", length(countries_same), " countries)"),
                                                 "Regions", 
                                                 "Countries")),
                            selected = "europe"),
                
                conditionalPanel(
                        condition = paste0("input.", level, " == 'europe_same'"),
                        helpText("Only the countries with data in every year:", 
                                 paste0(paste(countries_same, collapse = ", "), "."))
                ),
                
                conditionalPanel(
                        condition = paste0("input.", level, " == 'region'"),
                        dropdown_multiple(paste0("regionsDropdown", tab), "Regions", regions)
                ),
                
                conditionalPanel(
                        condition = paste0("input.", level, " == 'country'"),
                        dropdown_multiple(paste0("countriesDropdown", tab), "Countries", countries)
                )
        )
}
