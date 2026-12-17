# downloads ---------------------------------------------------------------

# the source goes with the plot, as it can be used outside the app
caption_download <- paste("\nData: European Social Survey and International IDEA.",
                          "App: https://resulumit-participation.share.connect.posit.cloud")

# show the button only if there is a plot to download
button_download <- function(id, plot) {
        
        renderUI({
                
                req(!inherits(try(plot(), silent = TRUE), "try-error"))
                
                downloadButton(id, "Download Plot")
        })
}

# the height is in pixels, as on the screen, with 72 pixels per inch
download_plot <- function(name, plot, height) {
        
        downloadHandler(
                filename = paste0("participation_", name, ".png"),
                content = function(file) {
                        ggsave(file, 
                               plot = plot() + 
                                       labs(caption = caption_download) +
                                       theme(plot.caption = element_text(size = 12)), 
                               device = "png", width = 12.5, height = height() / 72, 
                               dpi = 150, limitsize = FALSE)
                }
        )
}
