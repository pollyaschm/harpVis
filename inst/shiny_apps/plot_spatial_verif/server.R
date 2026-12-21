# server for shiny_plot_spatial_verif
library("harpIO")
library("tidyverse")
library("dplyr")
library("RSQLite")
library("DT")
library("DBI")
options(shiny.maxRequestSize=20*1024^2)
Sys.setenv(TZ='UTC')

read_sql <- function(filepath){
    #TODO: this function might need a more appropriate name
    sql_object <- harpIO:::dbopen(gsub("\\\\","/",filepath))
    scores <- dbListTables(sql_object)
    verif_all <- NULL
    for (score in scores){
    verif_data <- as.data.frame(harpIO:::dbquery(sql_object, paste("SELECT * FROM ",score)))
    verif_data <- verif_data %>% dplyr::mutate(
      dates = lubridate::as_datetime(fcdate,
                                     origin = lubridate::origin,
                                     tz = "UTC"),
      ccs   = paste(prm,fcdate,leadtime,sep="_")
    )
    if (!("fcst_cycle" %in% names(verif_data))) {
      verif_data <- verif_data %>% dplyr::mutate(
        fcst_cycle = substr(harpCore::as_YMDh(dates),9,10)
      )
    }
    verif_all[[score]] <- verif_data
    }
    harpIO:::dbclose(sql_object)
    items <- list("verif_data" = verif_all, "scores" = scores)
    return(items) #returns a list of dataframe and list of scores
}


# Read several sqlite files (e.g. several months) and bind the tables per score
read_sql_multi <- function(filepaths){
    items  <- lapply(filepaths, read_sql)
    scores <- unique(unlist(lapply(items, `[[`, "scores")))
    verif_all <- lapply(scores, function(score) {
      dplyr::bind_rows(lapply(items, function(x) x$verif_data[[score]]))
    })
    names(verif_all) <- scores
    list("verif_data" = verif_all, "scores" = scores)
}


update_options <- function(input,scores,session,st_only=F) {
    #TODO: this function might need a more appropriate name
    if (!st_only) {
    dates  <- unique(input$dates) %>% sort()
    cycles <- sort(unique(input$fcst_cycle))
    models <- sort(unique(input$model))
    ref_models <- c("NA",models)
    params <- unique(input$prm)
    params_pcp <- params[grepl("AccPcp",params,fixed=T)]
    params_oth <- params[!grepl("AccPcp",params,fixed=T)]
    if (length(params_pcp) > 0){
      params_ord <- order(as.numeric(gsub("h","",gsub("AccPcp","",params_pcp))))
      params_pcp <- params_pcp[params_ord]
    }
    params    <- c(params_pcp,params_oth)
    leadtimes <- sort(unique(input$leadtime)/3600)
    updateSelectInput(session,'score',      choices=c(scores),
                                                selected=c(scores)[1])
    updateDateRangeInput(session,'dates',   start=dates[1],
                                            end=tail(dates,n=1),
                                            min=min(dates),
                                            max=max(dates))
    updateSelectInput(session,'model',      choices=c(models),
                                                selected=c(models)[1])
    updateSelectInput(session,'ref_model',
                      choices=c(ref_models),
                      selected=c(ref_models)[1])
    updateSelectInput(session,'cycle',
                      choices = c(cycles),
                      selected = c(cycles))
    updateSelectInput(session,'leadtime',   choices=c(leadtimes),
                                                selected = c(leadtimes))
    updateSelectInput(session,'param',      choices=c(params),
                                                selected=c(params)[1])
    }
    if ("scale" %in% names(input)) {
      scales <- sort(unique(input$scale))
      updateSelectInput(session,'scales',
                        choices=c(scales),
                        selected=c(scales))
    }
    if ("threshold" %in% names(input)) {
      thresholds <- sort(unique(input$threshold))
      updateSelectInput(session,'thresholds',
                        choices=c(thresholds),
                        selected=c(thresholds))
    }
}

server <- function(input, output, session) {


  ############################################################
  # LOAD DATA                                                #
  ############################################################
  app_start_dir <- shiny::getShinyOption("app_start_dir")

  # dropdown selection based on the folder structure
  # <type>/<YYYYMM>/<domain>/<range>/<run>/<file>.sqlite
  use_tree <- !is.null(app_start_dir) &&
    isFALSE(shiny::getShinyOption("full_dir_navigation"))
  default_type <- c("continuous", "continous")

  if (use_tree) {

      file_index <- shiny::reactiveVal(harpVis::index_spatial_sqlite(app_start_dir))
      shiny::observeEvent(input$rescan, {
        file_index(harpVis::index_spatial_sqlite(app_start_dir))
      })

      # rows of the index matching the selections for the given columns
      sel_index <- function(cols) {
        idx <- file_index()
        for (col in cols) {
          val <- input[[paste0("file_", col)]]
          if (length(val) == 0) return(idx[0, , drop = FALSE])
          idx <- idx[idx[[col]] %in% val, , drop = FALSE]
        }
        idx
      }
      choices_for <- function(target, upstream) {
        sort(unique(sel_index(upstream)[[target]]))
      }
      # update choices, keeping the current selection where still valid;
      # otherwise use `default` if available, else the first (or latest) choice
      keep_selected <- function(id, choices, multiple = FALSE, default = NULL) {
        sel <- intersect(shiny::isolate(input[[id]]), choices)
        if (length(sel) == 0) sel <- intersect(default, choices)
        if (length(sel) == 0 && length(choices) > 0) {
          sel <- if (multiple) tail(choices, 1) else choices[1]
        }
        updateSelectInput(session, id, choices = choices, selected = sel)
      }

      shiny::observe(keep_selected("file_type",   choices_for("type", character(0)),
                                   default = default_type))
      shiny::observe(keep_selected("file_domain", choices_for("domain", "type")))
      shiny::observe(keep_selected("file_range",  choices_for("range",  c("type", "domain"))))
      shiny::observe(keep_selected("file_run",    choices_for("run",    c("type", "domain", "range"))))
      shiny::observe(keep_selected("file_param",  choices_for("param",  c("type", "domain", "range", "run"))))
      shiny::observe(keep_selected("file_month",  choices_for("month",  c("type", "domain", "range", "run", "param")),
                                   multiple = TRUE))

      filein  <- shiny::reactiveVal()
      getData <- shiny::reactiveVal()
      shiny::observeEvent(input$loadfiles, {
        idx <- sel_index(c("type", "domain", "range", "run", "param", "month"))
        if (nrow(idx) == 0) {
          shiny::showNotification("No sqlite files match the selection.", type = "warning")
          return()
        }
        dat <- shiny::withProgress(
          message = paste("Reading", nrow(idx), "file(s)"),
          read_sql_multi(idx$path)
        )
        filein(data.frame(name = basename(idx$path), datapath = idx$path))
        getData(dat)
      })

  } else if (!is.null(app_start_dir)) {
 
      if (dir.exists(app_start_dir)) {
        volumes <- unclass(fs::path(app_start_dir))
        names(volumes)[1] <- app_start_dir
      } else {
        stop("app_start_dir not found on the system")
      }
      shinyFiles::shinyFileChoose(input,
                                  'filein',
                                  roots = volumes,
                                  filetypes = c('sqlite'))
      filein <- shiny::reactiveVal()
      shiny::observeEvent(input$filein, {
        filein(shinyFiles::parseFilePaths(volumes, input$filein))
      })
      
      getData <- shiny::reactiveVal()
      shiny::observeEvent(filein(),{
        shiny::req(filein())
	 if (nrow(filein()) == 1) {
          getData(read_sql((filein()$datapath)))
        } else {
          return()
        }
      })
      
  } else {
    
    getData <- reactive({
      if(is.null(input$filein)) return(NULL)
      read_sql(input$filein$datapath)
    })
    filein <- shiny::reactiveVal()
    shiny::observeEvent(input$filein, {
      filein(input$filein)
    })
  
  }
  
  output$inputfile <- shiny::renderText({
    if (isTRUE(nrow(filein()) > 1)) {
      paste0("Selected: ", nrow(filein()), " files")
    } else {
      paste0("Selected file: ",as.character(filein()$name))
    }
  })

  output$frt <- shiny::renderUI({
    if (use_tree) {
      # initial choices are set here, later updates come from the observers
      types <- sort(unique(shiny::isolate(file_index())$type))
      type0 <- intersect(default_type, types)
      shiny::tagList(
        selectInput("file_type", "Verification type", choices = types,
                    selected = if (length(type0) > 0) type0[1]),
        fluidRow(
          column(6, selectInput("file_domain", "Domain",     choices = NULL)),
          column(6, selectInput("file_range",  "Lead range", choices = NULL))
        ),
        fluidRow(
          column(6, selectInput("file_run",   "Run",       choices = NULL)),
          column(6, selectInput("file_param", "Parameter", choices = NULL))
        ),
        selectInput("file_month", "Months", choices = NULL, multiple = TRUE),
        actionButton("loadfiles", "Load data"),
        actionButton("rescan", "Rescan folders")
      )
    } else if (!is.null(app_start_dir)){
      shinyFiles::shinyFilesButton("filein",
                                   "Select a file",
                                   title = "Select a harpSpatial sqlite file",
                                   multiple = FALSE,
                                   buttonType = "default",
                                   viewtype = "detail")
    } else {
      shiny::fileInput("filein", "Choose file (sqlite)",
                multiple = FALSE, accept = c(".sqlite"))
    }
  })

  # getData is a list! getData()$verif_data is a tibble and getData()$scores is a vector
  output$fileUploaded <- reactive({
    return(!is.null(getData()))
  })

  outputOptions(output, 'fileUploaded', suspendWhenHidden=FALSE)

  observe({
    shiny::req(getData())
    verif_data <- getData()$verif_data[[1]]
    scores <- getData()$scores
    update_options(verif_data,scores,session)
  })
  
  # Options could change based on the input$score. For now just allow for 
  # changes in scales/thresholds
  shiny::observe({
    shiny::req(getData())
    score <- input$score
    if (isTRUE(nrow(filein()) >= 1)){
      update_options(getData()$verif_data[[score]],
                     getData()$scores,
                     session,
                     st_only = T)
    }
  })
    
  ############################################################
  # SHOW DATA                                                #
  ############################################################

  ## needs to check selection on the form and pass them as plotting options to plot_spatial_verif!
  ## if score name changes with selection then read_sql needs to be called again to get the correct dataframe!
  
  figsize <- reactive({
    
    req(input$showdata)
    if (isTRUE(nrow(filein()) >= 1)) { 
      fw <- 1000
      fh <- 600
      if (isolate(input$score) == "NACT") {
        fw <- 1200
        fh <- 800
        if (length(isolate(input$model)) > 1) {
          fw <- 1600
        }
      } else if (isolate(input$score) == "SAL") {
        sal_facet <- input$sal_facet
        n_mod <- length(isolate(input$model))
	n_ldt <- length(isolate(input$leadtime))
        n_col <- switch(sal_facet,
                        "model"    = n_mod,
                        "leadtime" = n_ldt,
                        "both"     = n_ldt,
                        1)
        n_row <- if (sal_facet == "both") n_mod else 1
        # facet_wrap wraps long rows; keep panels roughly 400 px wide
        if (sal_facet %in% c("model", "leadtime") && n_col > 4) {
          n_row <- ceiling(n_col / 4)
          n_col <- 4
        }
        fw <- max(1000, 400 * n_col + 250)
        fh <- max(600, 380 * n_row + 150)
      } 
      list("fw" = fw,
           "fh" = fh)
    } else {
      list("fw" = 1000,
           "fh" = 600)
    }
  })

  output$plot <- renderPlot({

    req(input$showdata)
    # This if avoids error when changing selected file
    if (isTRUE(nrow(filein()) >= 1)) {
      score        <- isolate(input$score)
      nact_score   <- isolate(input$nact_score)
      scales       <- isolate(input$scales)
      thresholds   <- isolate(input$thresholds)
      models       <- isolate(input$model)
      ref_model    <- isolate(input$ref_model)
      fss_average  <- isolate(input$fss_average)
      leadtimes    <- isolate(input$leadtime)
      cycles       <- isolate(input$cycle)
      fcdate_range <- isolate(input$dates)
  #    thresholds <- isolate(input$threshold) #TODO, coming with plotting options
  #    scales     <- isolate(input$scale)         #TODO, coming with plotting options
      params       <- isolate(input$param)
      
      fcbdate <- fcdate_range[1]
      fcedate <- fcdate_range[2]
  
      verif_data <- getData()$verif_data[[score]]
      filter_by <- vars(
        model    %in% models, 
        leadtime %in% leadtimes,
        fcst_cycle %in% cycles,
        as_date(fcdate) >= as_date(fcbdate) & as_date(fcdate) <= as_date(fcedate),
  #      threshold   %in% thresholds,         #TODO, dependent on score 
  #      scale   %in% scales,                 #TODO, dependent on score 
        prm      %in% params,
      )
      #plot_opts = ...                        # TODO, include plotting options to interface
      if ("scale" %in% names(verif_data)) {
        filter_by <- c(filter_by,
                       vars(scale %in% scales))
      }
      if ("threshold" %in% names(verif_data)) {
        filter_by <- c(filter_by,
                       vars(threshold %in% thresholds))
      }

      plot_opts <- list(ref_model   = ref_model,
                        nact_scores = nact_score,
                        fss_average = fss_average)
      if (score == "SAL") {
        sal_facet <- input$sal_facet
        plot_opts$facet_by <- switch(sal_facet,
                                     "model"    = "model",
                                     "leadtime" = "leadtime",
                                     "both"     = c("model", "leadtime"),
                                     NULL)
        plot_opts$show_stats <- input$sal_show_stats
        if (isTRUE(input$sal_fixed_axes)) {
		plot_opts$xylim <- 2         # S and L: -2 to 2
		plot_opts$L_limits <- c(0,2) # L: 0 to 2
	}
      }

      harpVis:::plot_spatial_verif(verif_data, {{score}}, filter_by = filter_by,
                                   plot_num_cases = isolate(input$showcases),
                                   plot_opts = plot_opts)
    } else {
      return()
    }
    
  })
  
  output$plot.ui <- renderUI({
    shinycssloaders::withSpinner(plotOutput("plot",width=figsize()$fw,height=figsize()$fh))
  })
  
  output$table <- renderDataTable({

    req(input$showdata)
    if (isTRUE(nrow(filein()) >= 1)) {
      score <- input$score
      verif_data <- getData()$verif_data[[score]]
      return(verif_data)
    } else {
      return()
    }
  })

}
