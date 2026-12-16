# common elements ---------------------------------------------------------

# the columns that identify the rows, depending on the level of analysis
columns_level <- function(level) {
        
        switch(level,
               europe = ,
               europe_same = c("Year" = "year"),
               region = c("Region" = "region", "Year" = "year"),
               country = c("Country" = "country", "Year" = "year"))
}

# one decimal point, as a percentage
format_percent <- function(x) {
        
        if_else(is.na(x), "", sprintf("%.1f%%", x * 100))
}

# turnout is from electoral data, without any respondents
format_respondents <- function(data, participation) {
        
        if (participation %in% names(turnout_labels)) {
                return(rep("", nrow(data)))
        }
        
        n <- data[[paste0(participation, "_n")]]
        
        if_else(is.na(n), "", format(n, big.mark = ",", trim = TRUE))
}

# longitudinal and subgroup -----------------------------------------------

table_means <- function(data, participation, level, subgroup = NULL) {
        
        columns <- columns_level(level)
        
        if (!is.null(subgroup)) {
                columns <- c(columns, setNames("subgroup_value", subgroup_labels[subgroup]))
        }
        
        lapply(participation, function(x) {
                
                data |>
                        filter(!is.na(.data[[x]])) |>
                        mutate(year = as.character(year),
                               across(any_of("subgroup_value"), ~ gsub("\n", " ", .))) |>
                        mutate("Participation Form" = all_labels[x],
                               "Percentage" = format_percent(.data[[x]]),
                               "Respondents" = format_respondents(pick(everything()), x)) |>
                        select(all_of(columns), "Participation Form", "Percentage", "Respondents")
        }) |>
                bind_rows()
}

# correlation -------------------------------------------------------------

table_correlation <- function(data, x, y, level) {
        
        data <- data |>
                filter(!is.na(.data[[x]]), !is.na(.data[[y]]))
        
        table <- data |>
                mutate(year = as.character(year)) |>
                select(all_of(columns_level(level)))
        
        for (i in unique(c(y, x))) {
                
                table[[all_labels[i]]] <- format_percent(data[[i]])
                
                if (i %in% names(participation_labels)) {
                        table[[paste0(all_labels[i], " (respondents)")]] <- format_respondents(data, i)
                }
        }
        
        return(table)
}
