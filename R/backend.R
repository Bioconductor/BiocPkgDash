backendServer <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            reactive(input$backend)
        }
    )
}

backendUI <- function(id, selected = "bbs", label = "backend") {
    ns <- NS(id)
    choices <- c("Build System (BBS)" = "bbs")
    if (requireNamespace("BiocRegistry", quietly = TRUE))
        choices <- c(choices, "Registry (experimental)" = "registry")
    tagList(
        radioButtons(
            inputId = ns("backend"),
            label = "Data source:",
            choices = choices,
            selected = selected
        )
    )
}
