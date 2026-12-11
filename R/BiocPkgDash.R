#' @title The Bioconductor Package Dashboard
#'
#' @description A dashboard for Bioconductor package maintainers to monitor the
#'   status of their packages. The key input to the dashboard is the email the
#'   maintainer uses in their package's `DESCRIPTION` file. The dashboard
#'   displays the badge statuses of the package in both the `release` or `devel`
#'   branches of Bioconductor. The status is determined by the results of the
#'   Bioconductor nightly builds. The dashboard also provides a visualization of
#'   the status of the package checks on either the `release` or `devel`
#'   branches of Bioconductor.
#'
#' @param email `character(1)` vector providing the email of the maintainer. By
#'   default, the package will look for the email in the URL query.
#'
#' @param backend `character(1)` The source of package data, `"bbs"` or
#'   `"registry"`; the default is the `BiocPkgDash.backend` option, or `"bbs"`
#'   when it is not set. It can be changed in the dashboard's sidebar.
#'
#'   * `"bbs"`: the Bioconductor Build System (BBS), read with
#'     \pkg{BiocPkgTools}. Badges and links go to bioconductor.org's build
#'     shields and `checkResults` pages.
#'   * `"registry"` (experimental): the Bioconductor registry of the new
#'     Bioconductor infrastructure, read with the \pkg{BiocRegistry} package,
#'     which must be installed (`BiocManager::install("LiNk-NY/BiocRegistry")`).
#'     Package metadata and reverse dependencies come from the registry's
#'     package index, build results from r-universe's checks, and the
#'     propagation decisions from the registry's gate. Badges and links go to
#'     r-universe. The registry is a shadow deployment: set its URL with the
#'     `BiocRegistry.url` option.
#'
#'   Download statistics come from \pkg{BiocPkgTools} with either source.
#'
#' @param ... Additional parameters to pass to the [shiny::shinyApp()] function.
#'
#' @importFrom BiocPkgTools biocMaintained
#' @import shiny
#'
#' @return called for the side effect of initializing a shiny app
#'
#' @examplesIf interactive()
#' BiocPkgDash()
#'
#' ## data from the Bioconductor registry
#' BiocPkgDash(backend = "registry")
#' @export
BiocPkgDash <- function(
    email = NULL, backend = getOption("BiocPkgDash.backend", "bbs"), ...
) {
    backend <- .dash_backend(backend)
    ui <- fluidPage(
        shinyjs::useShinyjs(),
        theme = bslib::bs_theme(bootswatch = "minty"),
        tags$head(
            tags$script(
                HTML(
                    "$(document).keyup(function(event) {
                        if (
                            $('#email1-email').is(':focus') &&
                                (event.key === 'Enter')
                        ) {
                            $('#email1-submit_email').click();
                        }
                    });"
                )
            )
        ),
        titlePanel(
            windowTitle = "BiocPkgDash",
            title = div(
                style = paste(
                    "display: flex;",
                    "align-items: center;",
                    "justify-content: space-between;"
                ),
                h1(id = "big-heading", "Bioconductor Package Dashboard"),
                img(
                    src = "images/bioconductor_logo_rgb_small.png"
                )
            )
        ),
        sidebarLayout(
            sidebarPanel(
                backendUI("backend1", selected = backend),
                biocverUI("biocver1"),
                bioctypeUI("bioctype1"),
                emailUI("email1"),
                hr(),
                codecovUI("codecov1"),
                hr(),
                ghTopicUI("topic1"),
                hr(),
                pkgsUI("pkgs1"),
                hr(),
                HTML("Download badge wall:"),
                br(),
                downloadUI("download1"),
                width = 2
            ),
            mainPanel(
                uiOutput("email_prompt_ui"),
                div(
                    id = "dashboard_content",
                    style = "display: none;",
                    tabsetPanel(
                        tabPanel(
                            "Badges",
                            fluidRow(
                                column(width = 9, badgesUI("badges1")),
                                column(width = 3, cardsUI("cards1"))
                            )
                        ),
                        tabPanel("Status", statusUI("status1")),
                        tabPanel("Dependencies", depReportUI("report1")),
                        tabPanel("Metadata", metadataUI("data1")),
                        tabPanel("About", aboutPanel(), value = "about")
                    )
                ),
                width = 10
            )
        )
    )

    server <- function(input, output, session) {
        observe({
            query <- parseQueryString(session$clientData$url_search)
            if (!is.null(query[["email"]])) {
                updateTextInput(
                    session = session,
                    inputId = "email1-email",
                    value = query[["email"]]
                )
            } else if (!is.null(email)) {
                updateTextInput(
                    session = session,
                    inputId = "email1-email",
                    value = email
                )
            }
        })
        email_data <- emailServer("email1", email = email)
        backend <- backendServer("backend1")
        biocver <- biocverServer("biocver1")
        codecov <- codecovServer("codecov1")
        topic_packages <- ghTopicServer(
            "topic1", biocver = biocver, backend = backend
        )
        bioctype <- bioctypeServer("bioctype1")
        pkgs <- pkgsServer(
            "pkgs1",
            reset_signal = email_data$submit_email,
            populate_signal = topic_packages
        )

        is_email_provided <- reactive({
            !is.null(email_data$email()) && nzchar(email_data$email())
        })

        output$email_prompt_ui <- renderUI({
            if (!is_email_provided()) {
                div(
                    style = "text-align: center; margin-top: 50px;",
                    icon("envelope", "fa-5x", style = "color: #CCCCCC;"),
                    h3(
                        paste(
                            "Please enter a maintainer email in",
                            "the sidebar to see package information."
                        )
                    )
                )
            } else {
                NULL
            }
        })

        observe({
            if (is_email_provided())
                shinyjs::show("dashboard_content")
            else
                shinyjs::hide("dashboard_content")
        })

        maintainedData <- reactive({
            ## waiting for email input
            req(is_email_provided())
            ## Ensure biocver and bioctype are available
            req(biocver(), bioctype(), backend())

            p <- shiny::Progress$new()
            p$set(
                message = "Fetching package data...",
                detail = "This may take a moment",
                value = 0.5
            )
            on.exit({
                p$close()
            })
            result <- tryCatch(
                {
                    if (length(pkgs()) || length(topic_packages())) {
                        packages <- c(pkgs(), topic_packages())
                        BiocPkgList(
                            packages = packages,
                            version = biocver(),
                            backend = backend()
                        )
                    } else {
                        .maintained(
                            email = email_data[["email"]](),
                            version = biocver(),
                            pkgType = bioctype(),
                            backend = backend()
                        )
                    }
                },
                error = function(e) {
                    showNotification(
                        paste(
                            "An error occurred while fetching ",
                            "package data:",
                            conditionMessage(e)
                        ),
                        type = "error",
                        duration = 15
                    )
                    return(NULL)
                }
            )
            validate(
                need(
                    !is.null(result) && nrow(result),
                    paste(
                        "No packages found for that email or ",
                        "packages provided are not in Bioconductor.",
                        "\nPlease verify the email address is correct",
                        " and is associated with\npackages for the",
                        " selected Bioconductor version and",
                        " package type(s)."
                    )
                )
            )
            result
        })

        clicked_package <- badgesServer(
            "badges1",
            data = maintainedData,
            codecov = codecov
        )
        cardsServer(
            "cards1",
            data = maintainedData
        )

        downloadServer(
            "download1",
            email = email_data$email,
            data = maintainedData
        )
        depReportServer(
            "report1",
            package_name = clicked_package$selected_package,
            biocver = biocver,
            bioctype = bioctype,
            backend = backend
        )
        statusServer(
            "status1",
            data = maintainedData
        )
        metadataServer(
            "data1",
            data = maintainedData
        )

        output$sessioninfo <- renderPrint({
            if (requireNamespace("sessioninfo", quietly = TRUE))
                utils::capture.output(sessioninfo::session_info())
            else
                utils::capture.output(utils::sessionInfo())
        })
    }

    shinyApp(ui, server, ...)
}
