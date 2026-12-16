test_that("panel downloads use the applied filters in CSV and Excel", {
  skip_if_not_installed("readxl")
  result <- omopViewerResults |>
    omopgenerics::filterSettings(.data$result_type == "summarise_characteristics")
  selected <- unique(result$cdm_name)[1]
  panel <- list(
    filter_function = "getTestData",
    content = list(),
    filters = list(cdm_name = list(
      column_type = "main", column = "cdm_name", inputId = "test_cdm_name"
    ))
  )
  code <- paste(createServer(list(test = panel), data = "data", updateButtons = TRUE),
                collapse = "\n")
  server <- function(input, output, session) {
    data <- list(test = result)
    eval(parse(text = code))
  }
  shiny::testServer(server, {
    session$setInputs(test_cdm_name = selected, test_data_format = "csv")
    expect_match(output$test_data_controls$html, "No data available")
    expect_match(output$test_data_controls$html, "disabled")
    session$setInputs(update_test = 1)
    expected <- result |>
      dplyr::filter(.data$cdm_name == selected) |>
      omopgenerics::tidy()
    csv <- utils::read.csv(output$test_data_download, check.names = FALSE, na.strings = "")
    expect_equal(as.data.frame(csv), as.data.frame(expected), ignore_attr = TRUE)
    session$setInputs(test_data_format = "xlsx")
    xlsx <- readxl::read_xlsx(output$test_data_download)
    expect_equal(as.data.frame(xlsx), as.data.frame(expected), ignore_attr = TRUE)
    # Block stale downloads and empty results after Update.
    session$setInputs(test_cdm_name = "missing")
    expect_error(output$test_data_download, class = "shiny.silent.error")
    session$setInputs(update_test = 2)
    expect_error(output$test_data_download, class = "shiny.silent.error")
  })
})
