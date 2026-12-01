#' Create plot download settings for a panel
#'
#' @param filename Name of the downloaded plot file, including its extension.
#' @param type Plot backend: `ggplot2` (default) or `plotly`.
#' @return A list containing the download label, filters, rendering code, and filename.
#' @export
#' @examples
#' downloadPlot("plot_sample.png")
downloadPlot <- function(filename, type = "ggplot2") {
  if (type == "ggplot2") {
    fun <- "ggplot2::ggsave"
  } else if (type == "plotly") {
    fun <- "plotly::save_image"
  }
  list(
    label = "Download plot",
    filters = list(
      width = list(
        button_type = "numericInput",
        label = "Width",
        value = 15
      ),
      height = list(
        button_type = "numericInput",
        label = "Height",
        value = 15
      ),
      units = list(
        button_type = "pickerInput",
        label = "Units",
        selected = "cm",
        choices = c("px", "cm", "inch"),
        multiple = FALSE
      ),
      dpi = list(
        button_type = "numericInput",
        label = "DPI",
        value = 300
      )
    ),
    render = paste0(fun, "(
      filename = file,
      plot = <reactive_data>,
      width = as.numeric(input$width),
      height = as.numeric(input$height),
      units = input$units,
      dpi = as.numeric(input$dpi)
    )"),
    filename = filename
  )
}
