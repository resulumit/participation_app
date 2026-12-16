# messages ----------------------------------------------------------------

# these are shown in place of a plot or table

need_selection <- function(selected, what) {
        
        validate(need(selected, paste0("Please select at least one ", what, ".")))
}

need_data <- function(data, participation) {
        
        available <- data |>
                filter(if_all(all_of(unique(participation)), ~ !is.na(.)))
        
        validate(need(nrow(available) > 0,
                      paste("There are no data for this selection.",
                            "Not every country took part in every year, and not every question was asked every year.",
                            "Please try other years, countries, or forms of participation.")))
        
        return(data)
}

# in correlations, the points are either years or countries
need_points <- function(data, x, y, points) {
        
        panels <- if (points == "country") "year" else c("region", "country")
        others <- if (points == "country") "countries" else "years"
        
        n_points <- data |>
                filter(!is.na(.data[[x]]), !is.na(.data[[y]])) |>
                count(across(all_of(panels)))
        
        validate(need(max(n_points$n) > 1,
                      paste0("There is only one point to plot, because each point is a ", points, ". ",
                             "Please select more ", others, " to see a correlation. ",
                             "The values for this ", points, " are in the table.")))
        
        return(data)
}
