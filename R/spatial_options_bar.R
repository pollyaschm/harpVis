#' @inheritParams colour_choicesUI
#' @rdname spatial_options_bar
#'
#' @export
spatial_options_barUI <- function(id) {

  ns <- shiny::NS(id)

  app_start_dir <- shiny::getShinyOption("app_start_dir", default = NULL)
  full_nav      <- shiny::getShinyOption("full_dir_navigation", default = TRUE)

  if (is.null(app_start_dir)) {
    return(
      shiny::fluidRow(id = "options_bar",
        shiny::div(class = "col-sm-6",
          shiny::fileInput(
            ns("filein"),
            "Choose file (sqlite)",
            multiple = FALSE,
            accept   = ".sqlite",
            width    = "100%"
          )
        )
      )
    )
  }

  if (full_nav) {
    return(
      shiny::fluidRow(id = "options_bar",
        shiny::div(class = "col-sm-6",
          shinyFiles::shinyFilesButton(
            ns("filein"),
            "Select Verification File",
            title      = "Select a harpSpatial sqlite file",
            multiple   = FALSE,
            buttonType = "harp",
            style      = "width: 100%;",
            icon       = shiny::icon("folder-open"),
            viewtype   = "detail"
          )
        )
      )
    )
  }

  shiny::fluidRow(id = "options_bar",
    shiny::div(class = "col-lg-6",
      shiny::fluidRow(
        shiny::div(class = "col-sm-4",
          shiny::selectInput(
            ns("type"),
            "Type",
            "Waiting for valid directory",
            width = "100%"
          )
        ),
        shiny::div(class = "col-sm-4",
          shiny::selectInput(
            ns("domain"),
            "Domain",
            "Waiting for valid directory",
            width = "100%"
          )
        ),
        shiny::div(class = "col-sm-4",
          shiny::selectInput(
            ns("range"),
            "Lead range",
            "Waiting for valid directory",
            width = "100%"
          )
        )
      )
    ),
    shiny::div(class = "col-lg-6",
      shiny::fluidRow(
        shiny::div(class = "col-sm-2",
          shiny::selectInput(
            ns("run"),
            "Run",
            "Waiting for valid directory",
            width = "100%"
          )
        ),
        shiny::div(class = "col-sm-3",
          shiny::selectInput(
            ns("param"),
            "Parameter",
            "Waiting for valid directory",
            width = "100%"
          )
        ),
        shiny::div(class = "col-sm-4",
          shiny::selectInput(
            ns("month"),
            "Months",
            "Waiting for valid directory",
            multiple = TRUE,
            width    = "100%"
          )
        ),
        shiny::div(class = "col-sm-2",
          shiny::actionButton(
            ns("load_data"),
            "Load",
            icon  = shiny::icon("upload"),
            width = "100%"
          )
        ),
        shiny::div(class = "col-sm-1",
          shiny::actionButton(
            ns("rescan"),
            NULL,
            icon  = shiny::icon("rotate"),
            width = "100%",
            title = "Rescan folders"
          )
        )
      )
    )
  )
}

#' Module for selecting harp spatial verification files in a Shiny app
#'
#' @description
#' This module is used to generate UI for options to select harpSpatial
#' verification files (sqlite) for display in a shiny app. It requires the
#' following shinyOptions:
#'
#' * "app_start_dir" - the directory start the app in. If not set, a file
#'   upload is shown.
#' * "full_dir_navigation" - TRUE/FALSE - whether to select a single file via
#'   a navigation modal (TRUE), or to select one or more files via dropdowns
#'   based on the folder structure
#'   `<type>/<YYYYMM>/<domain>/<range>/<run>/<file>.sqlite` (FALSE).
#'
#' @inheritParams colour_choices
#' @return A reactive data frame of the selected files with columns `name`
#'   and `datapath`.
#' @export
spatial_options_bar <- function(input, output, session) {

  app_start_dir <- shiny::getShinyOption("app_start_dir", default = NULL)
  full_nav      <- shiny::getShinyOption("full_dir_navigation", default = TRUE)

  verif_files <- shiny::reactiveVal()

  # File upload
  if (is.null(app_start_dir)) {
    shiny::observeEvent(input$filein, {
      verif_files(input$filein)
    })
    return(verif_files)
  }

  # Single file via navigation modal
  if (full_nav) {
    volumes <- unclass(fs::path(app_start_dir))
    names(volumes)[1] <- app_start_dir
    shinyFiles::shinyFileChoose(
      input,
      "filein",
      roots     = volumes,
      session   = session,
      filetypes = "sqlite"
    )
    shiny::observeEvent(input$filein, {
      files <- shinyFiles::parseFilePaths(volumes, input$filein)
      if (nrow(files) == 1) {
        verif_files(files)
      }
    })
    return(verif_files)
  }

  # Dropdowns based on the folder structure
  file_index <- shiny::reactiveVal(index_spatial_sqlite(app_start_dir))

  shiny::observeEvent(input$rescan, {
    file_index(index_spatial_sqlite(app_start_dir))
  })

  # Rows of the index that match the selected menus
  select_files <- function(menus) {
    files <- file_index()
    for (menu in menus) {
      if (length(input[[menu]]) < 1) return(files[0, , drop = FALSE])
      files <- files[files[[menu]] %in% input[[menu]], , drop = FALSE]
    }
    files
  }

  # Update the choices of a menu, keeping the selection if it is still valid
  update_menu <- function(menu, upstream_menus, multiple = FALSE) {
    choices  <- sort(unique(select_files(upstream_menus)[[menu]]))
    selected <- intersect(shiny::isolate(input[[menu]]), choices)
    if (length(selected) < 1 && length(choices) > 0) {
      selected <- if (multiple) utils::tail(choices, 1) else choices[1]
    }
    shiny::updateSelectInput(
      session,
      menu,
      choices  = choices,
      selected = selected
    )
  }

  shiny::observe(update_menu("type",   character(0)))
  shiny::observe(update_menu("domain", "type"))
  shiny::observe(update_menu("range",  c("type", "domain")))
  shiny::observe(update_menu("run",    c("type", "domain", "range")))
  shiny::observe(update_menu("param",  c("type", "domain", "range", "run")))
  shiny::observe(
    update_menu(
      "month", c("type", "domain", "range", "run", "param"), multiple = TRUE
    )
  )

  shiny::observeEvent(input$load_data, {
    files <- select_files(c("type", "domain", "range", "run", "param", "month"))
    if (nrow(files) < 1) {
      shiny::showModal(
        shiny::modalDialog(
          title = "ERROR", "No sqlite files match the selection", size = "s",
          easyClose = TRUE
        )
      )
      return()
    }
    verif_files(data.frame(name = basename(files$path), datapath = files$path))
  })

  return(verif_files)

}
