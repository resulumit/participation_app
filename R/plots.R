# common elements ---------------------------------------------------------

label_percent <- function(x) {
        
        paste0(x * 100, "%")
}

# okabe-ito colours, which are safe for colour-blind users
# there are eight of them, so use viridis if there are more lines
colors_app <- function(n) {
        
        colors <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", 
                    "#E69F00", "#56B4E9", "#000000", "#F0E442")
        
        if (n <= length(colors)) colors[1:n] else scales::viridis_pal(end = 0.9)(n)
}

theme_app <- function() {
        
        theme_bw() +
                theme(legend.position = "top",
                      legend.title = element_text(size = 20),
                      legend.text = element_text(size = 20),
                      strip.text = element_text(size = 20),
                      axis.title = element_text(size = 20),
                      axis.text = element_text(size = 20),
                      panel.spacing.x = unit(1.5, "lines"),
                      plot.margin = margin(5, 25, 5, 5))
}

# one panel for each region or country
facet_level <- function(level) {
        
        switch(level,
               europe = ,
               europe_same = NULL,
               region = facet_wrap(~region, ncol = 2),
               country = facet_wrap(~country, ncol = 4))
}

height_level <- function(level, regions, countries) {
        
        switch(level,
               europe = ,
               europe_same = 600,
               region = max(400, ceiling(length(regions) / 2) * 400),
               country = max(400, ceiling(length(countries) / 4) * 400))
}

# two panels in a row, if there is more than one year
height_years <- function(years) {
        
        max(600, ceiling(length(years) / 2) * 400)
}

# longitudinal ------------------------------------------------------------

plot_longitudinal <- function(data, participation, level, years) {
        
        data |>
                pivot_longer(cols = all_of(participation), 
                             names_to = "participation_type", values_to = "mean_value") |>
                filter(!is.na(mean_value)) |>
                ggplot(aes(x = year, y = mean_value, color = participation_type)) +
                geom_line(linewidth = 3) +
                geom_point(size = 4) +
                facet_level(level) +
                labs(title = "\n", x = "", y = "", color = "",
                     alt = paste("Line plot of participation over the years:",
                                 paste(all_labels[participation], collapse = ", "))) +
                theme_app() +
                theme(legend.text = element_text(size = 16),
                      axis.title = element_blank()) +
                guides(color = guide_legend(ncol = 2)) +
                scale_x_continuous(limits = c(min(years) - 2, max(years) + 2),
                                   breaks = c(min(years), median(years), max(years))) +
                scale_y_continuous(limits = c(0, 1),
                                   breaks = c(0.25, 0.75),
                                   labels = label_percent) +
                scale_color_manual(labels = all_labels, 
                                   values = colors_app(length(participation)))
}

# subgroup ----------------------------------------------------------------

# bars for one year, lines for more
plot_subgroup <- function(data, participation, subgroup, level, years) {
        
        data <- data |>
                filter(!is.na(.data[[participation]]))
        
        if (length(years) == 1) {
                
                plot <- ggplot(data, aes(x = subgroup_value, 
                                         y = .data[[participation]], 
                                         fill = subgroup_value)) +
                        geom_bar(stat = "identity") +
                        labs(x = paste("\n", subgroup_labels[subgroup])) +
                        theme_app() +
                        theme(legend.position = "none")
                
        } else {
                
                plot <- ggplot(data, aes(x = year, 
                                         y = .data[[participation]], 
                                         color = subgroup_value)) +
                        geom_line(linewidth = 3) +
                        geom_point(size = 4) +
                        labs(x = "", color = subgroup_labels[subgroup]) +
                        theme_app() +
                        scale_x_continuous(breaks = unique(data$year),
                                           expand = expansion(mult = 0.15),
                                           guide = guide_axis(check.overlap = TRUE))
        }
        
        plot +
                facet_level(level) +
                labs(title = "\n", 
                     y = paste(participation_labels[participation], "\n"),
                     alt = paste("Plot of", participation_labels[participation], 
                                 "by", subgroup_labels[subgroup])) +
                scale_color_manual(values = colors_app(3)) +
                scale_fill_manual(values = colors_app(3)) +
                scale_y_continuous(limits = c(0, 1),
                                   breaks = c(0.25, 0.75),
                                   labels = label_percent)
}

# correlation -------------------------------------------------------------

plot_correlation <- function(data, x, y, level, years, points) {
        
        data <- data |>
                filter(!is.na(.data[[x]]), !is.na(.data[[y]]))
        
        plot <- ggplot(data, aes(x = .data[[x]], y = .data[[y]]))
        
        if (points == "country") {
                
                # one panel for each year, skipping the names that would overlap
                plot <- plot +
                        geom_point(size = 4, color = colors_app(1)) +
                        geom_text(aes(label = country), size = 5, vjust = -0.8, check_overlap = TRUE) +
                        facet_wrap(~year, ncol = if (length(years) == 1) 1 else 2)
                
        } else {
                
                # darker colours for more recent years
                plot <- plot +
                        geom_point(aes(color = factor(year)), size = 4) +
                        facet_level(level) +
                        scale_color_viridis_d(name = "", end = 0.9, direction = -1)
        }
        
        plot +
                geom_smooth(method = "lm", formula = "y ~ x",
                            se = FALSE, color = "gray20") +
                labs(title = "\n",
                     x = paste("\n", all_labels[x]),
                     y = paste(all_labels[y], "\n"),
                     alt = paste("Scatter plot of", all_labels[y], "by", all_labels[x])) +
                theme_app() +
                scale_x_continuous(labels = label_percent, 
                                   expand = expansion(mult = 0.1),
                                   guide = guide_axis(check.overlap = TRUE)) +
                scale_y_continuous(labels = label_percent, expand = expansion(mult = 0.1))
}
