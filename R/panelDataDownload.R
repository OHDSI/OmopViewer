panelDataDownloadUi <- function(nm) {
  'shiny::uiOutput("{nm}_data_controls")' |>
    glue::glue() |>
    as.character()
}

panelDataDownloadServer <- function(nm, result, updateButtons = FALSE) {
  ready <- if (updateButtons) {
    glue::glue('input$update_{nm} > 0 && renderState${nm} != "stale"')
  } else "TRUE"
  control <- 'bslib::popover(
    shiny::actionButton("{nm}_data_options", "Download panel data", icon = shiny::icon("download")),
    shiny::selectInput("{nm}_data_format", "Format", choices = c("csv", "xlsx")),
    shiny::downloadButton("{nm}_data_download", "Download")
  )'
  control <- glue::glue(control)
  'get{nm}DownloadData <- shiny::reactive({{
    result <- {result}
    shiny::req({ready})
    shiny::req(nrow(result) > 0)
    result
  }})
  output${nm}_data_controls <- shiny::renderUI({{
    available <- tryCatch(nrow(get{nm}DownloadData()) > 0,
                          shiny.silent.error = function(e) FALSE)
    if (available) {{ {control} }} else {{
      shiny::actionButton("{nm}_data_unavailable", "No data available", disabled = TRUE)
    }}
  }})
  output${nm}_data_download <- shiny::downloadHandler(
    filename = function() paste0("{nm}.", input${nm}_data_format),
    content = function(file) {{
      result <- get{nm}DownloadData() |> omopgenerics::tidy()
      if (identical(input${nm}_data_format, "xlsx")) {{
        writexl::write_xlsx(as.data.frame(result), path = file)
      }} else {{
        utils::write.csv(result, file = file, row.names = FALSE, na = "")
      }}
    }}
  )
  shiny::outputOptions(output, "{nm}_data_download", suspendWhenHidden = FALSE)' |>
    glue::glue() |>
    as.character()
}
