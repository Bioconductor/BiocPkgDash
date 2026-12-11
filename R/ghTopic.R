ghTopicServer <- function(id, biocver, backend) {
    moduleServer(
        id,
        function(input, output, session) {
            found_packages <- reactiveVal()
            observe({
                query <- parseQueryString(session$clientData$url_search)
                if (!is.null(query[["topic"]])) {
                    updateTextInput(
                        session = session,
                        inputId = "topic",
                        value = query[["topic"]]
                    )
                    packages <- .getBiocPackages(
                        topic = query[["topic"]],
                        version = biocver(),
                        backend = backend()
                    )
                    found_packages(packages)
                    pkgsval <- paste(packages, collapse = ", ")
                    updateTextAreaInput(
                        session = session,
                        inputId = "packages",
                        value = pkgsval
                    )
                }
            })
            observeEvent(input$submit_topic, {
                showModal(
                    modalDialog(
                        title = "GitHub Personal Access Token (optional)",
                        passwordInput(
                            session$ns("token_input"), "GitHub PAT:"
                        ),
                        footer = tagList(
                            modalButton("Cancel"),
                            actionButton(
                                session$ns("submit_modal"),
                                "Submit",
                                class = "btn-primary"
                            )
                        )
                    )
                )
            })
            observeEvent(input$submit_modal, {
                removeModal()
                req(input$topic)
                packages <- .getBiocPackages(
                    topic = input$topic,
                    version = biocver(),
                    token = input$token_input,
                    backend = backend()
                )
                found_packages(packages)
            })
            return(found_packages)
        }
    )
}

#' @importFrom BiocBaseUtils checkInstalled
.getBiocPackages <- function(
    topic, version, token = NULL, backend = .dash_backend()
) {
    tryCatch(
        checkInstalled("gh"),
        error = function(e) {
            msg <- conditionMessage(e)
            showNotification(
                paste(
                    "Missing dependencies are not installed; ",
                    msg
                ),
                type = "error",
                duration = 15
            )
        }
    )
    showNotification(
        paste("Searching for topic:", topic),
        type = "message",
        duration = 6
    )
    results <- gh::gh(
        "GET /search/repositories",
        q = paste0("topic:", topic),
        per_page = 100,
        token = token
    )
    repos <- vapply(results[["items"]], `[[`, character(1L), "name")
    repos[repos %in% .bioc_package_names(version, backend)]
}

ghTopicUI <- function(id, label = "topic") {
    ns <- NS(id)
    tagList(
        textInput(
            inputId = ns("topic"),
            label = "Search packages by GitHub topic:",
            value = "",
            placeholder = "e.g., u24ca289073"
        ),
        actionButton(
            inputId = ns("submit_topic"),
            label = "Search",
            class = "btn-primary"
        )
    )
}
