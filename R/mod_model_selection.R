#' model_selection UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
#'


mod_model_selection_ui <- function(id){
  ns <- NS(id)

  if(FALSE){
    ### call bookdown and markdown to pass CRAN check
    bookdown::render_book()
    markdown::markdown_options()
  }
  if (!requireNamespace("bookdown", quietly = TRUE)) {
    stop("Package 'bookdown' is required for this function. Please install it with install.packages('bookdown').")
  }

  if (!requireNamespace("markdown", quietly = TRUE)) {
    stop("Package 'markdown' is required for this function. Please install it with install.packages('markdown').")
  }

  fluidPage(
    tags$head(
      tags$script('Shiny.addCustomMessageHandler("unbinding_table_elements", function(x) {
                        Shiny.unbindAll($(document.getElementById(x)).find(".dataTable"));
                        });'
      ),
      tags$style(HTML("
        /* General Styles for the checkboxTable within the model-checkbox-table class */
        .shiny-input-container:not(.shiny-input-container-inline) {
         width: 700px;
         max-width: 100%;
        }

        .model-checkbox-table {
          width: 100%; /* Full width to contain the DataTable */
          max-width: 800px;
          margin: 0 auto; /* Center the table horizontally */
          float: left;
        }

        .model-checkbox-table .dataTable {
          font-size: 16px; /* Larger text for readability */
          width: 100% !important; /* Force the table to expand to the container width */
          table-layout: fixed; /* Equal column widths */
          border-collapse: collapse; /* For border styling */
        }

        /* Header and cells styling */
        .model-checkbox-table .dataTable th,
        .model-checkbox-table .dataTable td {
          border: 1px solid #ddd; /* Light grey border */
          text-align: center; /* Center alignment for text */
  max-width: 300px !important; /* Ensure cells are less than 300px in width */

        }

        /* Zebra striping for rows */
        .model-checkbox-table .dataTable tr:nth-child(even){background-color: #f2f2f2;}

        /* Column and row headers styling */
        .model-checkbox-table .dataTable thead th {
          background-color: #ADD8E6; /* Green background for column headers */
          color: white; /* White text for contrast */
        }

         .model-checkbox-table .dataTable tbody tr td:first-child,
        .model-checkbox-table .dataTable thead th:first-child {
          width: 20%; /* Increase the width of the row names */
        }

        .model-checkbox-table .dataTable td input[type='checkbox'],
        .model-checkbox-table .dataTable td input[type='radio'] {
          display: block;
          margin-top: 10px;
          padding-left:3px;
          display: flex !important; justify-content: center !important; align-items: center !important;
          /* Additional custom styles for checkboxes and radio buttons can go here */
        }
        .navbar { background-color: #ADD8E6; }
      .navbar .navbar-nav .nav-item .nav-link { color: #FFFFFF; }
        .pretty-button {
      background-color: #509cb5; /* Green */
      border: none;
      color: white;
      padding: 15px 32px;
      text-align: center;
      text-decoration: none;
      display: block;
      font-size: 20px;
      margin: 4px 2px;
      cursor: pointer;
      border-radius: 12px; /* Rounded corners */
        }
      .panel-title {
        font-size: 20px;
        background-color: #f7f7f7;
        border-bottom: 1px solid #e1e1e1;
        padding: 8px;
        border-radius: 5px;
        margin-top: 10px;
        margin-bottom: 10px;
      }

      hr.gradient-hr {
        border: none; /* Removes the default border */
        height: 1px; /* Sets a specific thickness for the HR */
        background: linear-gradient(to right, rgba(0,0,0,0.1), rgba(0,0,0,0.55), rgba(0,0,0,0.1));
        margin: 20px 10px; /* Adds some vertical spacing around the HR */
      }


      "))
    ),
    div(class = "module-title",
        h4("Statistical Analysis")),
    fluidRow(
      column(10,
             div(style = " margin: auto;float: left;",
                 uiOutput(ns("model_text_display"))
             )
      ),
      column(2,
             div(style = "display: flex; flex-wrap: wrap;",
                 uiOutput(ns("checklist"))
             )
      )
    ),
    navbarPage(title = "",
               tabPanel("Model Implementation",
                        fluidRow(
                          div(style = "width: 100%; max-width: 800px;margin-top:10px;",
                              h4("Model Selection", class = "panel-title"),
                              column(12,
                                     div(style = "display: flex; justify-content: flex-start; margin-bottom: 10px;",
                                         actionButton(ns("select_all_models"), "Select all", class = "btn btn-sm btn-primary"))
                              ),
                              column(12,
                                     div(DT::DTOutput(ns('checkboxTable')), class = "model-checkbox-table"),
                              )
                          )),

                        fluidRow(

                          div(style = "width: 100%; max-width: 800px;",
                              tags$hr(class="gradient-hr"),
                              h4("Model Screening", class = "panel-title"),
                              column(12,
                                     div(style = "display: flex; justify-content: center; padding: 20px 0;margin-top: -10px;",
                                         actionButton(ns("screen_check"), "Data Sparsity Check", class = "pretty-button"))
                              ),
                              column(12,
                                     div(DT::DTOutput(ns('screen_res')),class = "model-checkbox-table")
                              ),
                              column(12,
                                     div(style = " margin: auto;float: left;",
                                         uiOutput(ns("screen_text_display"))
                                     )
                              ),
                              column(12,
                                     tags$hr(class="gradient-hr"))
                          )),

                        shinyjs::hidden(
                          div(id = ns("after_check"),
                              fluidRow(div(style = "width: 100%; max-width: 800px;",
                                           h4("Model Fitting", class = "panel-title"))),
                              ### advance options
                              fluidRow(
                                div(
                                  style = "width: 100%; max-width: 800px; display: flex; align-items: center; justify-content:  flex-start; margin-bottom: 0px;margin-left:-5px;",
                                  actionButton(
                                    inputId = ns("open_ad_options"),
                                    label = span(icon("cog", style = "margin-right: 5px;"), " Advanced Options"),
                                    style = "background-color: transparent; border: none; color: #007bff; font-weight: 500; font-size: 17px;"
                                  )
                                )
                              ),
                              fluidRow(
                                div(style = "display: flex; justify-content: center; width: 100%; max-width: 800px;",
                                    uiOutput(ns("dynamic_buttons"))  # This will receive dynamic content from server
                                )
                              ),
                              fluidRow(
                                #DT::DTOutput(ns('valuesTable')),
                                #DT::DTOutput(ns('Res_Tracker_Table')),
                                #div(DT::DTOutput(ns('Selected_Res_Tracker_Table')),class = "model-checkbox-table"),
                                column(12,
                                       div(DT::DTOutput(ns('Res_Status')),class = "model-checkbox-table",
                                           style = "margin-bottom:30px;")
                                )

                              ),
                              fluidRow(
                                div(style = "width: 100%; max-width: 800px;",
                                    tags$hr(class="gradient-hr"),
                                    h4("Examine Fitted Model Object", class = "panel-title"),
                                    ### key fitted model parameters
                                    column(12,
                                           uiOutput(ns("examine_model_object_ui"))
                                    ),
                                    ### optional download of the full fitted model object
                                    column(12,
                                           uiOutput(ns("download_model_object_ui"))
                                    )
                                )
                              )
                          ))

               ),
               navbarMenu(
                 title = "Model Details",

                 # First sub-tab for "Direct Estimates"
                 tabPanel(title = "Direct Estimates Method",
                          div(
                            style = "font-size: 16px;max-width: 1200px;",

                            withMathJax(),
                            tags$div(HTML("<script type='text/x-mathjax-config'>
                MathJax.Hub.Config({
                'HTML-CSS': {
                      fonts: ['TeX'],
                      styles: {
                        scale: 110,
                        '.MathJax': { padding: '1em 0.1em', color: 'royalblue ! important' }
                      }
                    }
                });
                </script>
                ")), {
                  md_path <- system.file("app", "www", "method_direct.rmd", package = "sae4health")
                  if (file.exists(md_path)) {
                    withMathJax(includeMarkdown(md_path))
                  } else {
                    div(HTML(
                      'Documentation for this method is available at our <a href="https://sae4health.stat.uw.edu/method/method_direct/" target="_blank">website</a>.'
                    ))
                  }
                }
                            # withMathJax(includeMarkdown("inst/app/www/method_direct.rmd"))
                          )),

                 # Second sub-tab for "Area-level Model"
                 tabPanel(title = "Area-level Model Method",
                          div(
                            style = "font-size: 16px;max-width: 1200px;",
                            withMathJax(),
                            tags$div(HTML("<script type='text/x-mathjax-config'>
                MathJax.Hub.Config({
                'HTML-CSS': {
                      fonts: ['TeX'],
                      styles: {
                        scale: 110,
                        '.MathJax': { padding: '1em 0.1em', color: 'royalblue ! important' }
                      }
                    }
                });
                </script>
                ")),{
                  md_path <- system.file("app", "www", "method_FH.rmd", package = "sae4health")
                  if (file.exists(md_path)) {
                    withMathJax(includeMarkdown(md_path))
                  } else {
                    div(HTML(
                      'Documentation for this method is available at our <a href="https://sae4health.stat.uw.edu/method/method_area/" target="_blank">website</a>.'
                    ))
                  }
                }
                )),

                 # Third sub-tab for "Method 3"
                 tabPanel(title = "Unit-level Model Method",
                          div(
                            style = "font-size: 16px;max-width: 1200px;",
                            withMathJax(),
                            tags$div(HTML("<script type='text/x-mathjax-config'>
                MathJax.Hub.Config({
                'HTML-CSS': {
                      fonts: ['TeX'],
                      styles: {
                        scale: 110,
                        '.MathJax': { padding: '1em 0.1em', color: 'royalblue ! important' }
                      }
                    }
                });
                </script>
                ")),
                            {
                              md_path <- system.file("app", "www", "method_unit.rmd", package = "sae4health")
                              if (file.exists(md_path)) {
                                withMathJax(includeMarkdown(md_path))
                              } else {
                                div(HTML(
                                  'Documentation for this method is available at our <a href="https://sae4health.stat.uw.edu/method/method_unit/" target="_blank">website</a>.'
                                ))
                              }
                            }
                  )),
               ###############################################################
               ### Model Log tab: shows the equivalent R code and console
               ### output produced during data sparsity checks and model
               ### fitting. Acts as a reproducible record of the analysis.
               ###############################################################
               tabPanel(
                 title = "Model Log",
                 div(
                   style = "max-width: 1200px; margin-top: 10px;",
                   h4("Reproducible R code and console output", class = "panel-title"),
                   div(
                     style = "font-size: 15px; margin-bottom: 10px;",
                     HTML(paste0(
                       "<p>This panel shows a transcript of what would appear in the R console ",
                       "if you ran the equivalent <code>surveyPrev</code> workflow yourself, ",
                       "including the function calls dispatched by the app (prefixed with ",
                       "<code>&gt;</code>) and any messages, warnings or errors produced ",
                       "while running the <strong>Data Sparsity Check</strong> and ",
                       "<strong>Model Fitting</strong> steps in the ",
                       "<em>Model Implementation</em> tab.</p>",
                       "<p>The log is appended to as you use the app; use the buttons below ",
                       "to copy, download, or clear it. The log resets when you change ",
                       "country, survey year, or indicator.</p>"
                     ))
                   ),
                   div(
                     style = "display: flex; gap: 10px; margin-bottom: 10px; flex-wrap: wrap;",
                     actionButton(ns("model_log_clear"),
                                  label = span(icon("trash"), " Clear Log"),
                                  class = "btn btn-sm btn-warning"),
                     actionButton(ns("model_log_copy"),
                                  label = span(icon("copy"), " Copy to Clipboard"),
                                  class = "btn btn-sm btn-primary"),
                     downloadButton(ns("model_log_download"),
                                    label = "Download Log",
                                    icon = icon("download"),
                                    class = "btn btn-sm btn-primary")
                   ),
                   tags$head(tags$style(HTML("
                     .model-log-console {
                       background-color: #1e1e1e;
                       color: #e6e6e6;
                       font-family: 'Courier New', Consolas, Monaco, monospace;
                       font-size: 13px;
                       line-height: 1.45;
                       padding: 14px;
                       border-radius: 6px;
                       border: 1px solid #444;
                       max-height: 600px;
                       overflow: auto;
                       white-space: pre-wrap;
                       word-wrap: break-word;
                     }
                     .model-log-console .log-prompt   { color: #4ec9b0; font-weight: bold; }
                     .model-log-console .log-code     { color: #dcdcaa; }
                     .model-log-console .log-output   { color: #d4d4d4; }
                     .model-log-console .log-message  { color: #9cdcfe; font-style: italic; }
                     .model-log-console .log-warning  { color: #ffcc66; }
                     .model-log-console .log-error    { color: #f48771; }
                     .model-log-console .log-section  { color: #c586c0; font-weight: bold; }
                     .model-log-console .log-time     { color: #808080; }
                   "))),
                   tags$script(HTML(sprintf("
                     Shiny.addCustomMessageHandler('%s', function(text) {
                       var ta = document.createElement('textarea');
                       ta.value = text;
                       ta.style.position = 'fixed';
                       ta.style.opacity = '0';
                       document.body.appendChild(ta);
                       ta.select();
                       try { document.execCommand('copy'); } catch (e) {}
                       document.body.removeChild(ta);
                     });
                   ", ns("model_log_copy_msg")))),
                   div(id = ns("model_log_console_wrap"),
                       class = "model-log-console",
                       htmlOutput(ns("model_log_console"))
                   )
                 )
               )
               )
    )


    #div(DT::DTOutput(ns('checkboxTable')), class = "model-checkbox-table"),
    #DT::DTOutput(ns('valuesTable'))

    #tags$hr(style="border-top-color: #E0E0E0;"), # (style="border-top: 2px solid #707070;")
  )

}

#' model_selection Server Functions
#'
#' @noRd
#'

mod_model_selection_server <-  function(id,CountryInfo,AnalysisInfo,MetaInfo,parent_session){
  moduleServer( id, function(input, output, session){
    library(sn) ## for INLA to run, just declare here with other packages
    library(INLA)
    library(labelled)
    library(naniar)
    library(sjlabelled)
    library(dplyr)
    library(data.table)
    library(haven)
    ns <- session$ns
    ref_tab_all <- surveyPrev::indicatorList
    DHS_api_est      <- isolate(MetaInfo$DHS_api_est())
    DHS.country.meta <- isolate(MetaInfo$DHS.country.meta())
    DHS.survey.meta  <- isolate(MetaInfo$DHS.survey.meta())
    DHS.dataset.meta <- isolate(MetaInfo$DHS.dataset.meta())

    if (!isTRUE(requireNamespace("INLA", quietly = TRUE))) {
      stop("You need to install the packages 'INLA'. Please run in your R terminal:\n  install.packages('INLA', repos=c(getOption('repos'), INLA='https://inla.r-inla-download.org/R/stable'), dep=TRUE)")
    }

    if(FALSE){
      sn::coef()
    }

    if (!isTRUE(requireNamespace("sn", quietly = TRUE))) {
      stop("You need to install the packages 'sn'. Please run in your R terminal:\n  install.packages('sn')")
    }

    adm.05.strata.country <- c('DOM','COD','TZA','KEN')
    method_names <- c('Direct Estimates','Area-level Model','Unit-level Model')

    ###############################################################
    ### Model Log infrastructure
    ###
    ### Stores a running transcript of "what the user would see in the
    ### R console" if they ran the equivalent surveyPrev workflow by
    ### hand. Each entry is a list(class, text) so the UI can colour it
    ### (code lines vs output vs warning vs error).
    ###############################################################

    model_log <- reactiveVal(list())

    ## helper: escape HTML for safe display inside <pre>
    .escape_html <- function(x) {
      if (length(x) == 0) return("")
      x <- as.character(x)
      x <- gsub("&", "&amp;",  x, fixed = TRUE)
      x <- gsub("<", "&lt;",   x, fixed = TRUE)
      x <- gsub(">", "&gt;",   x, fixed = TRUE)
      x
    }

    ## append one or more lines to the log under a given class.
    ## class is one of: "section", "code", "output", "message",
    ## "warning", "error".
    append_log <- function(text, class = "output") {
      if (length(text) == 0) return(invisible())
      lines <- unlist(strsplit(as.character(text), "\n", fixed = TRUE),
                      use.names = FALSE)
      lines <- lines[nzchar(lines) | class %in% c("output", "code")]
      if (length(lines) == 0) return(invisible())
      cur <- model_log()
      stamp <- format(Sys.time(), "%H:%M:%S")
      new_entries <- lapply(lines, function(ln) {
        list(class = class, time = stamp, text = ln)
      })
      model_log(c(cur, new_entries))
      invisible()
    }

    ## helper: log a block of R code (one or many lines), prefixing the
    ## first line with "> " and continuation lines with "+ " just like
    ## the R REPL.
    append_code <- function(code) {
      code_str <- paste(code, collapse = "\n")
      lines <- unlist(strsplit(code_str, "\n", fixed = TRUE),
                      use.names = FALSE)
      if (length(lines) == 0) return(invisible())
      prefixed <- character(length(lines))
      prefixed[1] <- paste0("> ", lines[1])
      if (length(lines) > 1) {
        prefixed[-1] <- paste0("+ ", lines[-1])
      }
      append_log(prefixed, class = "code")
    }

    ## helper: log a section header (e.g. "==== Data Sparsity Check ====")
    append_section <- function(title) {
      bar <- paste(rep("=", max(8, 60 - nchar(title))), collapse = "")
      append_log("", class = "output")
      append_log(paste0("# ", bar, " ", title, " ", bar),
                 class = "section")
    }

    ## helper: run an expression while capturing any message()/warning()
    ## output produced and teeing it into the log. The expression still
    ## runs normally (messages still propagate to the R console / shiny
    ## log) so existing behaviour is preserved.
    with_log_capture <- function(expr) {
      env <- parent.frame()
      withCallingHandlers(
        eval(substitute(expr), envir = env),
        message = function(m) {
          msg <- conditionMessage(m)
          msg <- sub("\n$", "", msg)
          append_log(msg, class = "message")
        },
        warning = function(w) {
          append_log(paste0("Warning message:\n  ", conditionMessage(w)),
                     class = "warning")
        }
      )
    }

    ## helper: build the R code string that mirrors a fit_svy_model() /
    ## directEST / fhModel / clusterModel call for a given method + admin
    ## level. The strings are illustrative (variable names match those
    ## used in the surveyPrev workflow) and serve as a reproducible
    ## recipe the user can paste into their own R session.
    build_model_code <- function(method, adm_level, adm_num,
                                 strat_level, country_iso3,
                                 indicator_var, svy_year) {
      strat_arg <- if (!is.null(strat_level) && length(strat_level) > 0 &&
                       !is.na(strat_level)) {
        paste0(", strat.gadm.level = ", strat_level)
      } else ""

      preamble <- c(
        paste0("# --- ", method_names[match(method, c('Direct','FH','Unit'))],
               " at ", adm_level,
               " (", country_iso3,
               if (!is.null(svy_year)) paste0(", ", svy_year) else "",
               ", indicator: ", indicator_var, ") ---")
      )

      common <- c(
        "cluster.info <- surveyPrev::clusterInfo(",
        "  geo              = cluster.geo,",
        "  poly.adm1        = gadm.list[['Admin-1']],",
        paste0("  poly.adm2        = gadm.list[['Admin-", max(adm_num, 1), "']])")
      )

      ## U5MR / IMR (and other mortality indicators): the app forces the
      ## surveyPrev variance fix OFF for these indicators, so the
      ## reproducible recipe must carry var.fix = FALSE as well.
      mort_ids <- c("CM_ECMR_C_U5M", "CM_ECMR_C_IMR",
                    "CM_ECMR_C_U5F", "CM_ECMR_C_IMF",
                    "CM_ECMR_C_NNR", "CM_ECMR_C_NNF",
                    "u5mr", "imr", "nmr")
      varfix_arg <- if (!is.null(indicator_var) && indicator_var %in% mort_ids) {
        "  var.fix           = FALSE,  # variance fix disabled for U5MR / IMR"
      } else NULL

      ## IMR: only 4 age bands, so the unit-level model needs an
      ## age.space.group of matching length (surveyPrev's default is for
      ## the 8 U5MR bands).
      imr_ids <- c("CM_ECMR_C_IMR", "CM_ECMR_C_IMF", "imr")
      agegroup_arg <- if (!is.null(indicator_var) && indicator_var %in% imr_ids) {
        "  age.space.group   = c(1, 2, 2, 2),  # one entry per IMR age band"
      } else NULL

      body <- switch(
        method,
        "Direct" = c(
          "res <- surveyPrev::directEST(",
          "  data              = analysis.dat,",
          "  cluster.info      = cluster.info,",
          paste0("  admin             = ", adm_num, strat_arg, ",  # 0 = National"),
          varfix_arg,
          "  aggregation       = TRUE)",
          "summary(res$res.admin)"
        ),
        "FH" = c(
          "admin.info <- surveyPrev::adminInfo(",
          paste0("  poly.adm        = gadm.list[['Admin-", adm_num, "']],"),
          paste0("  admin           = ", adm_num, ",  # admin level"),
          "  by.adm          = paste0('NAME_', ", adm_num, "))",
          "res <- surveyPrev::fhModel(",
          "  data              = analysis.dat,",
          "  cluster.info      = cluster.info,",
          "  admin.info        = admin.info,",
          paste0("  admin             = ", adm_num, strat_arg, ","),
          varfix_arg,
          "  aggregation       = TRUE,",
          "  CI                = 0.95)",
          "summary(res$res.admin)"
        ),
        "Unit" = c(
          "admin.info <- surveyPrev::adminInfo(",
          paste0("  poly.adm        = gadm.list[['Admin-", adm_num, "']],"),
          paste0("  admin           = ", adm_num, ","),
          "  by.adm          = paste0('NAME_', ", adm_num, "))",
          "res <- surveyPrev::clusterModel(",
          "  data              = analysis.dat,",
          "  cluster.info      = cluster.info,",
          "  admin.info        = admin.info,",
          paste0("  admin             = ", adm_num, strat_arg, ","),
          agegroup_arg,
          "  aggregation       = TRUE,",
          "  CI                = 0.95)",
          "summary(res$res.admin)"
        ),
        ## fallback for unknown method
        c(paste0("# unsupported method: ", method))
      )

      c(preamble, common, body)
    }

    ## NOTE: the log is also reset when the user changes country / year
    ## / indicator -- that observer is registered further below, right
    ## after `meta_snapshot` itself is defined.

    ###############################################################
    ### text instructions on model selection
    ###############################################################

    output$model_text_display <- renderUI({

      req(CountryInfo$country())
      req(CountryInfo$svy_indicator_var())
      req(CountryInfo$svy_analysis_dat())

      country <- CountryInfo$country()
      svy_year <- CountryInfo$svyYear_selected()
      admin_level <- CountryInfo$GADM_display_selected_level()
      #indicator_description <- surveyPrev_ind_list[surveyPrev_ind_list$ID==input$Svy_indicator,]$Description

      if(FALSE){
        # report odds ratio later when incorporating stratified model
        OR_vec <- get_natl_UR_OR(CountryInfo$svy_analysis_dat())

        hi_or_lo <- 'higher'
        if(OR_vec[1]<1){hi_or_lo ='lower'}
      }


      HTML(paste0(
        "<p style='font-size: large;'>",
        "Selected Country: <span style='font-weight:bold;'>", country, "</span>.",
        " Survey Year: <span style='font-weight:bold;'>", svy_year, "</span>.",
        "<br>",
        "Indicator: <span style='font-weight:bold;'>", CountryInfo$svy_indicator_des(),"</span>.",
        #" at <span style='font-weight:bold;'>", concatenate_vector_with_and(CountryInfo$GADM_analysis_levels()), "</span> level(s).",
        "<br><span style='font-weight:bold;background-color:#F2DF8D'>",
        "Before starting the analysis, please check the app's national estimates for consistency with the DHS final report in the ",
        actionButton(
          ns("switch_verification"),
          "verification panel",
          style = "border: none; background: none; color: blue; padding: 0; margin-bottom: 3px; font-weight:bold;font-size: large;"
        ),
        ".</span><br>",
        "</p>",
        "<div style='background-color: #D0E4F7; padding: 10px; font-size: large;'>",
        "Recommended Modelling Approaches: (Methodology under 'Model Details')",
        "<ul style='font-size: large;'>",
        "<li><strong>National Level:</strong> Use <span style='font-weight:bold;'>Survey-weighted Direct Estimates</span>.</li>",
        "<li><strong>Admin-1 Level:</strong> Apply <span style='font-weight:bold;'> Area-level (Fay-Herriot) models</span>.</li>",
        "<li><strong>Finer Levels:</strong> Implement <span style='font-weight:bold;'>Unit-level models</span>.</li>",
        "</ul>",
        "</div>",

        "<hr style='border-top-color: #E0E0E0;'>"
      ))



    })

    observeEvent(input$switch_verification, {

      shinydashboard::updateTabItems(parent_session, "Overall_tabs", selected = "DHS_API_est")
      shinyjs::js$activateTab("tool_kit")

    })

    ###############################################################
    ### reset analysis related data for new country/survey/indicator
    ###############################################################

    ### When changes in the following variables are detected,
    ### reset all analysis parameters
    ### including model selection, fitted models and results tracker

    ## setup indicator for changes
    meta_snapshot <- reactive({
      list(
        country_selected = CountryInfo$country(),
        year_selected = CountryInfo$svyYear_selected(),
        indicator_selected = CountryInfo$svy_indicator_var()
      )
    })


    # reset tracker matrix on all models when new country/indicator/survey is selected
    observeEvent(meta_snapshot(),{

      AnalysisInfo$model_res_list(NULL)
      AnalysisInfo$model_res_tracker_list(NULL)

      #AnalysisInfo$model_selection_mat(NULL)

      AnalysisInfo$cluster_admin_info_list(NULL)
      AnalysisInfo$model_screen_list(NULL)

    })

    ### reset the Model Log too when the user changes country / year / indicator
    observeEvent(meta_snapshot(), {
      model_log(list())
    }, ignoreInit = TRUE, ignoreNULL = TRUE)





    ###############################################################
    ### model selection checkbox table
    ###############################################################

    row_names <- c("Direct", "FH", "Unit")
    nrows <- length(row_names)

    col_names <- reactive({ CountryInfo$GADM_analysis_levels()    })
    ncols <- reactive({ length(col_names()) })



    ### detach checkboxes to table if the table is modified
    observeEvent(CountryInfo$GADM_analysis_levels(),{
      session$sendCustomMessage('unbinding_table_elements', ns('checkboxTable'))
    })

    observeEvent(meta_snapshot(),{
      session$sendCustomMessage('unbinding_table_elements', ns('checkboxTable'))
    })


    # Render the DataTable
    output$checkboxTable <- DT::renderDataTable({
      tmp.meta <- meta_snapshot()
      # Convert the reactive matrix to a regular matrix to create the dataframe
      df <- as.data.frame(matrix(vector('list', nrows * ncols()), nrow = nrows, dimnames = list(row_names, col_names())))

      # Populate the dataframe with checkbox inputs
      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {


          df[i, j] <- as.character(shiny::checkboxInput(inputId = ns(paste0("cb_", i, "_", j)),
                                                        label = NULL))

        }
      }


      if( 'National' %in%  col_names()){
        df[2, which( col_names()=='National')] <- as.character(HTML('<div style="display: flex; justify-content: center; align-items: center; height: 100%;"><input type="checkbox" disabled="disabled" style="margin-top: 10px;margin-bottom:10px;margin-left: -7px"></div>'))
        df[3, which( col_names()=='National')] <- as.character(HTML('<div style="display: flex; justify-content: center; align-items: center; height: 100%;"><input type="checkbox" disabled="disabled" style="margin-top: 10px;margin-bottom:10px;margin-left: -7px"></div>'))
      }


      rownames(df) <- method_names
      colnames(df) <- admin_display_labels(col_names(), CountryInfo$country())
      # Return the DataTable
      DT::datatable(df, escape = FALSE, selection = 'none',
                    options = list(dom = 't', paging = FALSE, ordering = FALSE,
                                   #autoWidth = TRUE,
                                   #columnDefs = list(list(width = '150px', targets = "_all")),
                                   preDrawCallback = DT::JS('function() { Shiny.unbindAll(this.api().table().node()); }'),
                                   drawCallback = DT::JS('function() { Shiny.bindAll(this.api().table().node()); }')))
    }, server = FALSE)


    ### make sure national is always selected
    observe({
      selected <- input$cb_1_1
      if (is.null(selected) || !selected) {
        #message('reselect national')
        updateCheckboxInput(session, "cb_1_1", value = T)
      }
    })

    ### select all choosable model/admin combinations
    observeEvent(input$select_all_models, {
      req(col_names())

      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {
          tmp.method <- row_names[i]
          tmp.adm <- col_names()[j]

          ### FH and Unit-level models are not choosable at the National level
          if (tmp.adm == "National" && tmp.method %in% c("FH", "Unit")) {
            next
          }

          updateCheckboxInput(session, paste0("cb_", i, "_", j), value = TRUE)
        }
      }
    })

    ### track user's selection on models

    observe({

      matrix_status <- matrix(FALSE, nrow = nrows, ncol = ncols(), dimnames = list(row_names, col_names()))
      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {
          inputId <- paste0("cb_", i, "_", j)
          matrix_status[i, j] <- input[[inputId]] %||% FALSE
        }
      }
      AnalysisInfo$model_selection_mat(matrix_status)

    })


    ###############################################################
    ### run initial screening
    ###############################################################

    ### Only when the screen_check button is hit, screening will be processed and results will be displayed

    observeEvent(input$screen_check, {
      ### If server version, load data first
        if(CountryInfo$server_version()) {
          message("Server mode detected - loading data before sparsity check")
          
          new_data_count <- load_server_data(
            CountryInfo = CountryInfo,
            session = session
          )
          
          if(new_data_count > 0) {
            message("Successfully loaded ", new_data_count, " dataset(s)")
          }

          # Prepare analysis dataset
          prepare_analysis_data(CountryInfo, AnalysisInfo, session, ref_tab_all)
        }

   
      ### pop-up window if no model is selected
      selected_matrix <- AnalysisInfo$model_selection_mat()

      if(sum(selected_matrix == T, na.rm = TRUE)==0){
        showNoModelModal()
        return()
      }

      ### pop-up window if data upload is incomplete
      if(is.null(CountryInfo$svy_analysis_dat())){
        showNoDataModal()
        return()
      }

      req(CountryInfo$svy_analysis_dat())
      
      ### pop-up window if indicator is unavailable
      analysis.dat <- CountryInfo$svy_analysis_dat()
      if(length(which(!is.na(analysis.dat$value)))==0){
        showNoIndicatorModal()
        return()
      }

      ### Model log: open a Data Sparsity Check section
      append_section("Data Sparsity Check")
      append_log(paste0("# Country: ", CountryInfo$country(),
                        " | Survey year: ", CountryInfo$svyYear_selected(),
                        " | Indicator: ", CountryInfo$svy_indicator_var()),
                 class = "output")
      append_code(c(
        "# Build a cluster + admin info object for the selected admin levels",
        "cluster.info <- surveyPrev::clusterInfo(",
        "  geo       = cluster.geo,",
        "  poly.adm1 = gadm.list[['Admin-1']],",
        "  poly.adm2 = gadm.list[['Admin-2']])"
      ))


      ###############################################
      ### assigning cluster and admin information
      ###############################################

      if(FALSE){
        gadm.names <- names(CountryInfo$GADM_list())

        geo_info_list <- AnalysisInfo$cluster_admin_info_list()

        if(is.null(geo_info_list)){

          tryCatch({
            for(adm.level in gadm.names){
              message(adm.level)

              tmp.cluster.adm.info <- cluster_admin_info(cluster.geo= CountryInfo$svy_GPS_dat(),  #mdg.ex.GPS
                                                         gadm.list = CountryInfo$GADM_list(),  #mdg.ex.GADM.list
                                                         model.gadm.level = admin_to_num(adm.level),
                                                         strat.gadm.level = CountryInfo$GADM_strata_level())


              AnalysisInfo$set_info_list(adm.level,tmp.cluster.adm.info)

            }
          },error = function(e) {
            message(e$message)
          })
        }

      }


      ###############################################
      ### run checks through all admin x methods
      ###############################################

      col_names_tmp <- col_names()
      screen_check_list <- AnalysisInfo$model_screen_list()
      strat.gadm.level <- CountryInfo$GADM_strata_level()

      ### set alternative survey strata
      svy.strata = NULL
      country_iso3 <- DHS.country.meta[DHS.country.meta$CountryName== CountryInfo$country(),'ISO3_CountryCode']
      if(country_iso3 %in% adm.05.strata.country){
        svy.strata = 'v024'
      }

      for (j in seq_len(ncols())) {


        tmp.adm <- col_names_tmp[j]
        tmp.adm.num <- admin_to_num(tmp.adm)

        session$sendCustomMessage('controlSpinner', list(action = "show",
                                                         message = paste0("Running data sparsity check for ",admin_level_label(tmp.adm, CountryInfo$country())," level model(s). Please wait...")))


        for (i in seq_len(nrows)) {

          if(selected_matrix[i,j]==T){
            #message(paste0(i),':',paste0(j))

            tmp.method <- row_names[i]
            tmp.method.display <- method_names[i]

            message('Checking at ',tmp.adm,' using ',tmp.method,' model.')

            tmp.check.model <- screen_check_list[[tmp.method]][[tmp.adm]]


            ### skip model if already tried
            if(!is.null(tmp.check.model$screen.flag)){
              next
            }


            ### prepare admin level GPS info if not stored
            geo_info_list <- AnalysisInfo$cluster_admin_info_list()
            tmp.geo.info <- geo_info_list[[tmp.adm]]
            
            cluster.geo1 = CountryInfo$svy_GPS_dat()
            gadm.list1 = CountryInfo$GADM_list()
            save(cluster.geo1, gadm.list1, file = "clusterInfo.RData")

            if(is.null(tmp.geo.info)){

              tryCatch({

                message(tmp.adm)

                tmp.cluster.adm.info <- cluster_admin_info(cluster.geo= CountryInfo$svy_GPS_dat(),  #mdg.ex.GPS
                                                           gadm.list = CountryInfo$GADM_list(),  #mdg.ex.GADM.list
                                                           model.gadm.level = admin_to_num(tmp.adm),
                                                           strat.gadm.level = CountryInfo$GADM_strata_level())


                AnalysisInfo$set_info_list(tmp.adm,tmp.cluster.adm.info)

                geo_info_list <- AnalysisInfo$cluster_admin_info_list()
                tmp.geo.info <- geo_info_list[[tmp.adm]]

              },error = function(e) {
                message(e$message)
              })
            }

            ### set model fitting status to Successful, assuming no error occurs
            tmp.check.model$screen.flag <- 'Error'
            tmp.check.model$screen.message <- 'Unable to process cluster and admin information.'

            ### process check results

            tryCatch(
              {
                #R.utils::withTimeout({
                tmp.check.model <- suppressWarnings(
                  screen_svy_model(cluster.admin.info=tmp.geo.info,
                                   analysis.dat= CountryInfo$svy_analysis_dat(),
                                   model.gadm.level= tmp.adm.num,
                                   strat.gadm.level = strat.gadm.level,
                                   method=tmp.method,
                                   svy.strata=svy.strata)
                )
                #}, timeout = 300) ### 5 minutes for timeout
              },error = function(e) {
                tmp.check.model$screen.flag  <<- 'Error'
                tmp.check.model$screen.message <<- e$message
                message(e$message)

              }
            )


            if(tmp.check.model$screen.flag == 'Warning' & tmp.method=='FH'){
              tmp.check.model$screen.flag  <- 'Error'
            }


            message(tmp.check.model$screen.flag)

            ### store model results
            AnalysisInfo$set_screen_Check(tmp.method,tmp.adm,tmp.check.model)

            ### Model log: record screening outcome for this cell
            append_code(paste0(
              "screen_svy_model(method = '", tmp.method,
              "', model.gadm.level = ", tmp.adm.num, ")"
            ))
            .screen_flag <- tmp.check.model$screen.flag
            .screen_msg  <- tmp.check.model$screen.message
            if (is.null(.screen_msg)) .screen_msg <- ""
            if (identical(.screen_flag, "Pass")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Passed sparsity check."), class = "output")
            } else if (identical(.screen_flag, "Warning")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Warning: ", .screen_msg),
                         class = "warning")
            } else if (identical(.screen_flag, "Error")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Error: ", .screen_msg),
                         class = "error")
            } else {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Flag: ", as.character(.screen_flag),
                                if (nzchar(.screen_msg)) paste0(" -- ", .screen_msg) else ""),
                         class = "output")
            }


          }

        }
        session$sendCustomMessage('controlSpinner', list(action = "hide"))

      }



    })




    ###############################################################
    ### UI updates for model fitting
    ###############################################################

    ### only show model fitting module once all selected models had gone through data sparsity check

    observe({

      tmp.ind.list <- AnalysisInfo$model_screen_ind_list()

      #message('number of unchecked: ',sum((1-tmp.ind.list),na.rm=T))
      #message('number of checked: ',sum((tmp.ind.list),na.rm=T))

      if(sum((1-tmp.ind.list),na.rm=T)==0 &sum((tmp.ind.list),na.rm=T)>0){
        shinyjs::show("after_check")
      }else{        shinyjs::hide("after_check")}


    })

    ### check whether this is model that is of concern (run with caution)

    warning_count_track <- reactiveVal(0)

    observe({

      screen_res_list <- AnalysisInfo$model_screen_list()
      selected_matrix <- AnalysisInfo$model_selection_mat()
      tmp.ind.list <- AnalysisInfo$model_screen_ind_list()

      if(is.null(selected_matrix)||is.null(screen_res_list)||is.null(tmp.ind.list)){
        return(NULL)
      }

      tmp.ind.list <- AnalysisInfo$model_screen_ind_list()

      if(!(sum((1-tmp.ind.list),na.rm=T)==0 &sum((tmp.ind.list),na.rm=T)>0)){
        return(NULL)
      }



      col_names_tmp <- col_names()
      warning_count <- 0

      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {

          if(selected_matrix[i,j]==T){

            tmp.method <- row_names[i]
            tmp.adm <- col_names_tmp[j]
            tmp.screen <- screen_res_list[[tmp.method]][[tmp.adm]]
            tmp.flag <- tmp.screen$screen.flag

            if(tmp.flag=='Warning'){
              warning_count <- warning_count+1
            }

          }
        }
      }
      warning_count_track(as.numeric(warning_count))
      message(paste0('number of models need to be run with caution: ',warning_count))

    })


    output$dynamic_buttons <- renderUI({

      req(warning_count_track())

      no_warning_model <- warning_count_track() == 0

      message(no_warning_model)

      if (!no_warning_model) {
        # Condition to display both buttons
        fluidRow(
          column(6,
                 div(style = "display: flex; justify-content: center; padding: 20px 0; width: 100%; max-width: 400px;",
                     actionButton(ns("run_analysis_clear"), HTML("Run models that passed check"), class = "pretty-button"))
          ),
          column(6,
                 div(style = "display: flex; justify-content: center; padding: 20px 0; width: 100%; max-width: 400px;",
                     actionButton(ns("run_analysis_all"), "Run all selected models", class = "pretty-button"))
          )
        )
      } else {
        # Condition to display only one button, centered
        fluidRow(
          column(12,
                 div(style = "display: flex; justify-content: center; padding: 20px 0; width: 100%; max-width: 800px;",
                     actionButton(ns("run_analysis_clear"), HTML("Run models that passed check"), class = "pretty-button"))
          )
        )
      }
    })



    ### detailed explanation about the data check
    observeEvent(input$triggerModal, {
      showModal(
        modalDialog(
          title = "Data Sparsity Check Explained",

          HTML(paste0(
            "<p style='font-size: medium; margin-bottom: 20px; line-height: 2;'>",
            "The data sparsity check assesses whether a model is appropriate and feasible for your selected method at given administrative level. Review the table above for results. Here are the possible indicators:",
            "</p>",
            "<ol style='font-size: medium; margin-top: 0; margin-bottom: 20px; line-height: 2;'>",
            "<li><span style='color:green;'>&#10004;</span>: Model passed the check and is ready for implementation.</li>",
            "<li><span style='color:orange;'>&#9888;</span>: Concerns about data sparsity exist. Model fitting is not recommended, but you may proceed (by clicking 'Run all selected models' in the model fitting section). Interpret results with caution.</li>",
            "<li><span style='color:red;'>&#10008;</span>: High risk of failure or biased results. Fitting this model is not permitted.</li>",
            "</ol>"
          )),

          footer = tagList(
            actionButton(ns("closeModal"), "Close")  # Button to close the modal
          )
        )
      )
    })

    # Observer to close the modal when "Close" button is clicked
    observeEvent(input$closeModal, {
      removeModal()
    })


    ### display the data sparsity check instruction text
    output$screen_text_display <- renderUI({

      #req(CountryInfo$country())
      ##req(CountryInfo$svy_indicator_var())
      #req(CountryInfo$svy_analysis_dat())

      HTML(paste0(
        "<p style='font-size: large;margin-top: 15px;'>",
        "Please make sure all selected models have gone through data sparsity check, before proceeding to model fitting. ",
        "Click ",
        actionButton(
          ns("triggerModal"),  # Button ID to trigger the modal
          "here",
          style = "border: none; background: none; color: blue; padding: 0; margin-top: -3px; font-size: large;"  # Larger font
        ),
        " for detailed explainations about this check."
      ))

    })





    ###############################################################
    ### advanced options
    ###############################################################


    # Open the modal and prefill inputs with saved values
    observeEvent(input$open_ad_options, {
      adm.choice <- CountryInfo$GADM_analysis_levels()
      adm.choice <- adm.choice[adm.choice!='National']

      showModal(
        modalDialog(
          title = "Advanced Options",
          size = "l",
          easyClose = TRUE,
          footer = tagList(
            modalButton("Close"),
            actionButton(ns("apply_ad_options"), "Apply")
          ),

          tags$div(
            style = "background-color:#fff3cd; border-left: 5px solid #ffeeba; padding:10px; margin-bottom:15px;",
            strong("Note:"),
            " Click ", strong("Apply"), " to confirm your changes. This will reset any affected models, which will need to be re-fitted based on the updated settings. ",
            HTML("For more information about these options, see <a href='https://sae4health.stat.uw.edu/method/model_extensions/' target='_blank'><strong>our website</strong></a>.")
          ),


          # Empty inputs to be updated right after modal is shown
          tags$div(
            style = "background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px; padding: 15px; margin-left: 0px; margin-bottom: 15px;",

            #tags$label("Enable Nested Model:", style = "font-weight: 500; display: block; margin-bottom: 5px;"),
            shiny::radioButtons(
              inputId = ns("nested_model_selection"),
              label = 'Enable Nested Model: ',
              choices = c("Yes" = TRUE, "No" = FALSE),
              inline = TRUE,
              width = "100%"
            )),

          tags$div(
            style = "background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px; padding: 15px; margin-left: 0px; margin-bottom: 15px;",

            tags$div("Area-level Covariates:", style = "font-weight: bold; font-size: 14.5px; margin-top: 3px;margin-bottom:3px;"),

            if(length(adm.choice)>0){
              uiOutput(ns("covariate_status_ui"))
            },

            "To incorporate covariates into the area-level and unit-level model, first select the desired admin level (applies to subnational models only).",
            " Download the template .csv file, add column(s) and fill in the covariate values for each admin region, and upload the completed file.",

            if(length(adm.choice)>0){
              tags$hr(style="border-top-color: #E0E0E0;margin-top:8px;margin-bottom:5px")},

            if(length(adm.choice)>0){

              selectInput(
                inputId = ns("cov_adm_selected"),
                label = "Select Admin Level:",
                choices = labeled_admin_choices(adm.choice, CountryInfo$country()),
                selected = character(0),
                width = "100%"
              )},


            if(length(adm.choice)>0){

              tags$div(
                style = "display: flex; gap: 20px; align-items: stretch;",

                # Download box
                tags$div(
                  style = paste(
                    "flex: 1;",
                    "border: 1px solid #0d6efd;",
                    "border-radius: 10px;",
                    "padding: 20px;",
                    "background-color: #f9fbff;",
                    "display: flex;",
                    "flex-direction: column;",
                    "justify-content: space-between;"
                  ),
                  tags$div(
                    style = "flex-grow: 1;",
                    tags$p("Step 1: Download the template with area names based on the selected admin level.",
                           style = "font-weight: 500; font-size: 14px; margin-bottom: 12px;")
                  ),
                  tags$div(
                    style = "display: flex; align-items: center; height: 38px;",  # aligns with fileInput height
                    downloadButton(ns("download_cov_template"), "Download Covariate Template", icon = icon("download"),
                                   class = "btn-primary")
                  )
                ),

                # Upload box
                tags$div(
                  style = paste(
                    "flex: 1;",
                    "border: 1px solid #198754;",
                    "border-radius: 10px;",
                    "padding: 20px;",
                    "background-color: #f6fef9;",
                    "display: flex;",
                    "flex-direction: column;",
                    "justify-content: space-between;"
                  ),
                  tags$div(
                    style = "flex-grow: 1;",
                    tags$p("Step 2: Upload your prepared covariate file in CSV format.",
                           style = "font-weight: 500; font-size: 14px; margin-bottom: 12px;")
                  ),
                  tags$div(
                    style = "height: 38px; max-width: 400px; width: 100%;",
                    fileInput(
                      inputId = ns("upload_cov_file"),
                      label = NULL,
                      accept = ".csv",
                      width = "100%"
                    )
                  )
                )
              )},
          ),

        )
      )


      ### update selection bar after setting new options
      current_ad_option_status <- AnalysisInfo$ad_options_list()

      updateSelectInput(session, "nested_model_selection", selected = current_ad_option_status[['nested']])

    })


    ### keep track of covariate file loading status

    cov_file_status <- reactiveVal('already_loaded')

    observeEvent(input$upload_cov_file, {

      cov_file_status('newly_uploaded')
    })




    ### apply user-set advanced options

    observeEvent(input$apply_ad_options, {

      prev_ad_option_status <- AnalysisInfo$ad_options_list()

      ### Nested Model
      if(as.logical(input$nested_model_selection) != prev_ad_option_status[['nested']]){

        # update selection on nested model
        AnalysisInfo$set_ad_options('nested',as.logical(input$nested_model_selection))

        # reset all fitted unit-level model >= Admin-2
        for(tmp.adm in col_names()){
          message(tmp.adm)
          if(CountryInfo$GADM_strata_level() < admin_to_num(tmp.adm)){
            AnalysisInfo$set_track_res('Unit',tmp.adm,NULL)
            AnalysisInfo$set_fitted_res('Unit',tmp.adm,NULL)
            message(paste0('Reset Unit-level Model at ',tmp.adm))
          }
        }

        message(paste0("Modifying setting for nested model to: ",
                       AnalysisInfo$get_ad_options('nested')))

        showNotification(paste0("Modified setting for nested model to: ",
                                AnalysisInfo$get_ad_options('nested')), type = "message")

      }

      #showNotification(paste("Nested model selected:", input$nested_model_selection), type = "message")

      ### Covariates
      if(!is.null(input$upload_cov_file)&cov_file_status()=='newly_uploaded'){
        ### read data
        #tmp_cov_data <- read.csv(input$upload_cov_file$datapath, stringsAsFactors = FALSE)

        ### guess the file encoding before reading: templates edited in Excel
        ### are frequently saved back as windows-1252 / latin1 / mac-roman
        ### rather than UTF-8, which corrupts accented region names (e.g.
        ### 'Bélier', 'Gôh-Djiboua') and silently breaks name matching
        guessed_enc <- tryCatch({
          enc <- readr::guess_encoding(input$upload_cov_file$datapath)
          if(nrow(enc) > 0){enc$encoding[1]}else{'UTF-8'}
        }, error = function(e){'UTF-8'})

        tmp_cov_data <- readr::read_csv(input$upload_cov_file$datapath,
                                        name_repair = "minimal",
                                        show_col_types = FALSE,
                                        locale = readr::locale(encoding = guessed_enc))
        tmp_cov_data <- as.data.frame(tmp_cov_data)

        ### check consistency of dimension
        gadm_list <- CountryInfo$GADM_list()

        ### if consistent, save the data, if not, alert the user
        if(dim(tmp_cov_data)[1]==dim(gadm_list[[input$cov_adm_selected]])[1]){

          all_tmp_col <- colnames(tmp_cov_data)
          show_cov_upload_success = T

          ### no additional columns provided
          if(length(all_tmp_col[!all_tmp_col %in% c('admin1.name','admin2.name.full')])==0){
            show_cov_upload_success = F
            showNotification("No additional columns for covariates provided. Please follows the instructions and check the uploaded file.", type = "message")
          }

          ### admin name column modified error
          if( (!'admin1.name'%in% all_tmp_col)& (!'admin2.name.full'%in% all_tmp_col)){
            show_cov_upload_success = F
            showNotification("The column identifying admin levels is missing or renamed. Please avoid modifying or removing it.", type = "message")

          }


          ### check whether non-numeric provided
          tryCatch({
            tmp_cov_data[!names(tmp_cov_data) %in% c("admin1.name", "admin2.name.full")] <-
              lapply(tmp_cov_data[!names(tmp_cov_data) %in% c("admin1.name", "admin2.name.full")], as.numeric)
          }, warning = function(w) {
            show_cov_upload_success <<- F
            showNotification(paste0("Some columns provided are not numeric: ", conditionMessage(w)), type = "message")
          }, error = function(e) {
            show_cov_upload_success <<- F
            showNotification(paste0("Error caught: ", conditionMessage(e)), type = "message")
          })


          ### check region names against the shapefile and report the exact
          ### mismatches (previously a mismatch surfaced only as NA covariates
          ### or a failed join at model fitting time, with no feedback here)
          key_col <- intersect(c('admin2.name.full','admin1.name'), all_tmp_col)
          if(show_cov_upload_success==T && length(key_col) > 0){

            key_col <- key_col[1]
            gadm.poly <- gadm_list[[input$cov_adm_selected]]
            model.gadm.level <- admin_to_num(input$cov_adm_selected)

            if(key_col == 'admin2.name.full'){
              expected_names <- paste0(gadm.poly[[paste0('NAME_', model.gadm.level - 1)]],
                                       '_',
                                       gadm.poly[[paste0('NAME_', model.gadm.level)]])
            }else{
              expected_names <- gadm.poly[[paste0('NAME_', model.gadm.level)]]
            }

            unmatched <- setdiff(expected_names, tmp_cov_data[[key_col]])

            if(length(unmatched) > 0){
              show_cov_upload_success = F
              showNotification(paste0("Some region names in the uploaded file do not match this admin level. ",
                                      "Please download the template again and fill in values without editing the name column. ",
                                      "Regions with no match: ",
                                      paste(utils::head(unmatched, 8), collapse = '; '),
                                      ifelse(length(unmatched) > 8, ' ...', '')),
                               type = "message", duration = 15)
            }
          }


          if(show_cov_upload_success==T){

            ### set covariates
            current_cov_list <- AnalysisInfo$get_ad_options('adm_cov_list')
            current_cov_list[[input$cov_adm_selected]] <- tmp_cov_data
            AnalysisInfo$set_ad_options('adm_cov_list',current_cov_list)

            showNotification(paste0("Covariates uploaded for ",admin_level_label(input$cov_adm_selected, CountryInfo$country())), type = "message")

            ### reset fitted models
            AnalysisInfo$set_track_res('Unit',input$cov_adm_selected,NULL)
            AnalysisInfo$set_fitted_res('Unit',input$cov_adm_selected,NULL)
            message(paste0('Reset Unit-level Model at ',input$cov_adm_selected))

            AnalysisInfo$set_track_res('FH',input$cov_adm_selected,NULL)
            AnalysisInfo$set_fitted_res('FH',input$cov_adm_selected,NULL)
            message(paste0('Reset FH Model at ',input$cov_adm_selected))

          }

        }else{

          showNotification("Row count in the uploaded file does not match the number of regions for this Admin level. Please check the input.", type = "message")

        }

      }

      ### prevent repeatitively read in csv file
      cov_file_status('already_loaded')


      ### close pop-up window
      removeModal()


    })


    ### display current status

    output$covariate_status_ui <- renderTable({

      adm.choice <- CountryInfo$GADM_analysis_levels()
      adm.choice <- adm.choice[adm.choice!='National']

      tmp_cov_list <- AnalysisInfo$get_ad_options('adm_cov_list')

      # Build a named list of covariate summaries
      covariate_row <- lapply(adm.choice, function(adm) {
        #message(adm)
        df <- tmp_cov_list[[adm]]
        if (is.null(df) || ncol(df) == 0) {
          "None"
        } else {
          df_cols <- colnames(df)
          df_cols <- df_cols[!df_cols %in% c('admin1.name','admin2.name.full')]

          if(length(df_cols)>0){
            paste(df_cols, collapse = ", ")
          }else{
            "None"
          }
        }
      })

      # Assign names and convert to 1-row data frame
      df <- data.frame(Admin_Level=admin_display_labels(adm.choice, CountryInfo$country()),
                       Covariates=unlist(covariate_row))

      row.names(df) <- NULL
      colnames(df) <- c("Admin Level", "Current Selection")

      transposed_df <- as.data.frame(t(df))

      colnames(transposed_df) <- transposed_df[1, ]
      transposed_df <- transposed_df[-1, ]



    }, align = "l",rownames = TRUE,bordered = TRUE, striped = TRUE)



    ### download covariate template

    output$download_cov_template <- downloadHandler(
      filename = function() {
        file.prefix <- paste0(CountryInfo$country(),'_',
                              input$cov_adm_selected,'_')
        file.prefix <- gsub("[-.]", "_", file.prefix)

        return(paste0(file.prefix,'cov_template.csv'))
      },
      content = function(file) {

        selected_adm <- input$cov_adm_selected
        strat.gadm.level <- CountryInfo$GADM_strata_level()
        model.gadm.level <- admin_to_num(selected_adm)

        ### BUG FIX (covariate template download failed for levels finer than
        ### the stratification level, e.g. Admin-2 with Admin-1 stratified
        ### surveys):
        ### The template was previously pulled from
        ### AnalysisInfo$cluster_admin_info_list()[[...]]$admin.info$data.
        ### cluster_admin_info() currently builds admin.info with admin = 1 for
        ### every subnational level, so that data frame has no
        ### 'admin2.name.full' column; selecting it errored inside content()
        ### and the browser received no csv. It also ran a full GPS-cluster
        ### assignment just to list region names.
        ###
        ### Build the template directly from the loaded shapefile instead, with
        ### the admin name column exactly matching the join keys used at model
        ### fitting time (fit_svy_model() -> surveyPrev::fhModel/clusterModel):
        ###   - levels not finer than the stratification level are keyed by
        ###     'admin1.name' = NAME_<level>;
        ###   - finer levels are keyed by
        ###     'admin2.name.full' = paste0(NAME_<level-1>, '_', NAME_<level>)
        ###     (upper level = model level - 1, mirroring fit_svy_model()).
        gadm.poly <- CountryInfo$GADM_list()[[selected_adm]]

        if(model.gadm.level > strat.gadm.level){

          upper.level <- model.gadm.level - 1
          tmp_cov_adm_template <- data.frame(
            admin2.name.full = paste0(gadm.poly[[paste0('NAME_', upper.level)]],
                                      '_',
                                      gadm.poly[[paste0('NAME_', model.gadm.level)]]))
        }else{
          tmp_cov_adm_template <- data.frame(
            admin1.name = gadm.poly[[paste0('NAME_', model.gadm.level)]])
        }

        ### write with a UTF-8 BOM so Excel renders accented region names
        ### correctly and round-trips them as UTF-8 (a plain UTF-8 csv opened
        ### and re-saved in Excel often comes back in a legacy encoding, which
        ### silently corrupts names like 'Gbêkê' and breaks matching on upload)
        readr::write_excel_csv(tmp_cov_adm_template, file)
      }
    )


    ###############################################################
    ### examine (and optionally download) fitted model object
    ###############################################################

    ### look up a fitted model object by method / admin level
    get_fitted_model <- function(tmp.method, tmp.adm) {
      fitted_list <- AnalysisInfo$model_res_list()
      if (is.null(fitted_list) || is.null(tmp.method) || is.null(tmp.adm)) {
        return(NULL)
      }
      fitted_list[[tmp.method]][[tmp.adm]]
    }

    ###############################################################
    ### examine fitted model object: key parameter table
    ###############################################################

    examine_model_object <- reactive({
      req(input$examine_model_method)
      req(input$examine_model_admin)
      get_fitted_model(input$examine_model_method, input$examine_model_admin)
    })

    output$examine_model_object_ui <- renderUI({
      req(col_names())

      ### both dropdowns start empty (placeholder only), so nothing is
      ### displayed until the user picks a model type and an admin area
      empty_start <- list(
        onInitialize = I('function() { this.setValue(""); }')
      )

      tagList(
        tags$h5(
          "Optional - Key parameters of the fitted model (posterior summaries)",
          style = "font-size: large; font-weight: 600; margin-top: 10px; margin-bottom: 12px;"
        ),
        fluidRow(
          column(6,
                 selectizeInput(
                   inputId = ns("examine_model_method"),
                   label = "Model Type:",
                   choices = stats::setNames(row_names, method_names),
                   width = "100%",
                   options = c(list(placeholder = "Select a model type..."), empty_start)
                 )
          ),
          column(6,
                 selectizeInput(
                   inputId = ns("examine_model_admin"),
                   label = "Admin Area:",
                   choices = labeled_admin_choices(col_names(), CountryInfo$country()),
                   width = "100%",
                   options = c(list(placeholder = "Select an admin area..."), empty_start)
                 )
          )
        ),
        uiOutput(ns("examine_model_object_status"))
      )
    })

    output$examine_model_object_status <- renderUI({
      ### show nothing until both a model type and an admin area are chosen
      req(input$examine_model_method)
      req(input$examine_model_admin)

      tmp.method <- input$examine_model_method
      tmp.adm <- input$examine_model_admin
      tmp.method.display <- method_names[match(tmp.method, row_names)]
      tmp.adm.display <- admin_level_label(tmp.adm, CountryInfo$country())

      msg_div <- function(txt, col = "#666") {
        tags$div(style = paste0("font-size: large; color: ", col, "; margin-top: 10px; margin-bottom: 30px;"), txt)
      }

      ### FH and Unit-level models are not valid at the National level in the selection table.
      if (tmp.adm == "National" && tmp.method %in% c("FH", "Unit")) {
        return(msg_div(paste0(tmp.method.display, " is not available at the National level.")))
      }

      tmp.model <- examine_model_object()

      if (is.null(tmp.model)) {
        return(msg_div(paste0("No fitted model object is currently available for ", tmp.method.display,
                              " at ", tmp.adm.display, "."), col = "#b36b00"))
      }

      if (tmp.method == "Direct") {
        return(msg_div(paste0("Direct estimates are design-based (survey-weighted) estimates, ",
                              "so there are no fitted model parameters to display. ",
                              "The object can still be downloaded below.")))
      }

      param.tab <- tryCatch(get_model_param_table(tmp.model, tmp.method), error = function(e) NULL)

      if (is.null(param.tab) || nrow(param.tab) == 0) {
        return(msg_div(paste0("Model parameters could not be extracted from the fitted ", tmp.method.display,
                              " object at ", tmp.adm.display, "."), col = "#b36b00"))
      }

      info.lines <- tryCatch(get_model_info_lines(tmp.model, tmp.method), error = function(e) character(0))

      tagList(
        div(render_param_table_html(param.tab, digits = 3),
            style = "margin-top: 5px;"),
        tags$div(
          style = "font-size: 14px; color: #555; margin-top: 10px; margin-bottom: 25px; line-height: 1.5;",
          lapply(info.lines, function(x) tags$div(HTML(x))),
          tags$div(HTML(paste0("Fixed effects are on the logit scale. Precisions are reported as standard deviations (SD = 1/&radic;&tau;). ",
                               "2.5% / 97.5% columns give the 95% posterior credible interval.")))
        )
      )
    })

    ### keep the download dropdowns in step with the model being examined
    observeEvent(list(input$examine_model_method, input$examine_model_admin), {
      req(input$examine_model_method, input$examine_model_admin)
      updateSelectInput(session, "download_model_method", selected = input$examine_model_method)
      updateSelectInput(session, "download_model_admin", selected = input$examine_model_admin)
    }, ignoreInit = TRUE)

    ###############################################################
    ### optional: download fitted model object
    ###############################################################

    fitted_model_object <- reactive({
      req(input$download_model_method)
      req(input$download_model_admin)
      get_fitted_model(input$download_model_method, input$download_model_admin)
    })

    output$download_model_object_ui <- renderUI({
      req(col_names())

      ### start from the model currently being examined, if any
      init.method <- isolate(input$examine_model_method)
      init.adm <- isolate(input$examine_model_admin)
      if (is.null(init.method) || !init.method %in% row_names) init.method <- row_names[1]
      if (is.null(init.adm) || !init.adm %in% col_names()) init.adm <- col_names()[1]

      tagList(
        tags$h5(
          "Optional - Download Fitted Model Object",
          style = "font-size: large; font-weight: 600; margin-top: 10px; margin-bottom: 12px;"
        ),
        fluidRow(
          column(6,
                 selectInput(
                   inputId = ns("download_model_method"),
                   label = "Model Type:",
                   choices = stats::setNames(row_names, method_names),
                   selected = init.method,
                   width = "100%"
                 )
          ),
          column(6,
                 selectInput(
                   inputId = ns("download_model_admin"),
                   label = "Admin Area:",
                   choices = labeled_admin_choices(col_names(), CountryInfo$country()),
                   selected = init.adm,
                   width = "100%"
                 )
          )
        ),
        uiOutput(ns("download_model_object_status"))
      )
    })

    output$download_model_object_status <- renderUI({
      req(input$download_model_method)
      req(input$download_model_admin)

      tmp.method <- input$download_model_method
      tmp.adm <- input$download_model_admin
      tmp.method.display <- method_names[match(tmp.method, row_names)]

      ### FH and Unit-level models are not valid at the National level in the selection table.
      if (tmp.adm == "National" && tmp.method %in% c("FH", "Unit")) {
        return(tags$div(
          style = "font-size: large; color: #666; margin-top: 10px; margin-bottom: 30px;",
          paste0(tmp.method.display, " is not available at the National level.")
        ))
      }

      tmp.model <- fitted_model_object()

      if (is.null(tmp.model)) {
        return(tags$div(
          style = "font-size: large; color: #b36b00; margin-top: 10px; margin-bottom: 30px;",
          paste0("No fitted model object is currently available for ", tmp.method.display, " at ", admin_level_label(tmp.adm, CountryInfo$country()), ".")
        ))
      }

      tagList(
        tags$div(
          style = "font-size: large; color: green; margin-top: 10px; margin-bottom: 12px;",
          paste0("A fitted model object is available for ", tmp.method.display, " at ", admin_level_label(tmp.adm, CountryInfo$country()), ".")
        ),
        downloadButton(ns("download_model_object"), "Download Model Object", icon = icon("download"), class = "btn-primary"),
        tags$div(style = "margin-bottom: 30px;")
      )
    })

    output$download_model_object <- downloadHandler(
      filename = function() {
        tmp.method <- input$download_model_method
        tmp.adm <- input$download_model_admin
        tmp.country <- CountryInfo$country()
        tmp.year <- CountryInfo$svyYear_selected()
        tmp.indicator <- CountryInfo$svy_indicator_var()

        file.prefix <- paste(tmp.country, tmp.year, tmp.indicator, tmp.method, tmp.adm, "model_object", sep = "_")
        file.prefix <- gsub("[^A-Za-z0-9_]+", "_", file.prefix)

        paste0(file.prefix, ".rds")
      },
      content = function(file) {
        tmp.model <- fitted_model_object()
        validate(need(!is.null(tmp.model), "No fitted model object is available for download."))
        saveRDS(tmp.model, file = file)
      }
    )

    ###############################################################
    ### run analysis based on model selection
    ###############################################################

    ### Only when the run_anlaysis button is hit, models will be fitted and results will be tracked.

    ### run only models passed check

    observeEvent(input$run_analysis_clear, {



      if(CountryInfo$use_preloaded_Madagascar()){
        # AnalysisInfo$model_res_tracker_list(mdg.ex.res.tracker)
      }


      ### pop-up window if no model is selected
      selected_matrix <- AnalysisInfo$model_selection_mat()

      if(sum(selected_matrix == T, na.rm = TRUE)==0){
        showNoModelModal()
        return()
      }

      ### pop-up window if data upload is incomplete
      if(is.null(CountryInfo$svy_analysis_dat())){
        showNoDataModal()
        return()
      }

      req(CountryInfo$svy_analysis_dat())



      col_names_tmp <- col_names()
      res_tracker_list <- AnalysisInfo$model_res_tracker_list()
      strat.gadm.level <- CountryInfo$GADM_strata_level()

      ### set alternative survey strata
      svy.strata = NULL
      country_iso3 <- DHS.country.meta[DHS.country.meta$CountryName== CountryInfo$country(),'ISO3_CountryCode']
      if(country_iso3 %in% adm.05.strata.country){
        svy.strata = 'v024'
      }

      ### Model log: announce that we are running only the models that
      ### passed the data sparsity check.
      append_section("Model Fitting (models that passed check)")
      append_log(paste0("# Country: ", CountryInfo$country(),
                        " | Survey year: ", CountryInfo$svyYear_selected(),
                        " | Indicator: ", CountryInfo$svy_indicator_var()),
                 class = "output")

      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {

          if(selected_matrix[i,j]==T){
            #message(paste0(i),':',paste0(j))

            tmp.method <- row_names[i]
            tmp.method.display <- method_names[i]
            tmp.adm <- col_names_tmp[j]
            tmp.adm.num <- admin_to_num(tmp.adm)



            message('Modelling at ',tmp.adm,' using ',tmp.method,' model.')

            session$sendCustomMessage('controlSpinner', list(action = "show",
                                                             message = paste0('Modelling at ',admin_level_label(tmp.adm, CountryInfo$country()),' using ',tmp.method.display,' approach. This might take a few minutes. Please wait...')))


            tmp.tracker.list <- res_tracker_list[[tmp.method]][[tmp.adm]]

            geo_info_list <- AnalysisInfo$cluster_admin_info_list()
            tmp.geo.info <- geo_info_list[[tmp.adm]]

            ### skip model if already tried
            if(!is.null(tmp.tracker.list$status)){

              #message('Skip. Already tried modelling at ',tmp.adm,' using ',tmp.method.display,' approach.')
              session$sendCustomMessage('controlSpinner', list(action = "show",
                                                               message = paste0('Skip. Already tried modelling at ',admin_level_label(tmp.adm, CountryInfo$country()),' using ',tmp.method.display,' approach.')))
              Sys.sleep(0.5)
              session$sendCustomMessage('controlSpinner', list(action = "hide"))

              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Skipped (already attempted; status: ",
                                tmp.tracker.list$status, ")."),
                         class = "output")

              next
            }

            ### set model fitting status to Successful, assuming no error occurs
            tmp.tracker.list$status <- 'Successful'
            tmp.tracker.list$message <- 'Successful'


            screen_res_list <- AnalysisInfo$model_screen_list()

            tmp.screen <- screen_res_list[[tmp.method]][[tmp.adm]]

            tmp.flag <- tmp.screen$screen.flag
            tmp.message <- tmp.screen$screen.message

            if(tmp.flag=='Warning'){

              tmp.tracker.list$status <- 'Warning'
              tmp.tracker.list$message <- 'Model not fitted.'
              AnalysisInfo$set_track_res(tmp.method,tmp.adm,tmp.tracker.list)

              session$sendCustomMessage('controlSpinner', list(action = "hide"))

              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Skipped: data sparsity warning -- model not fitted ",
                                "(use 'Run all selected models' to force-fit)."),
                         class = "warning")

              next
            }

            if(tmp.flag=='Error'){

              tmp.tracker.list$status <- 'Unallowed'
              tmp.tracker.list$message <- 'Model will not be fitted.'
              AnalysisInfo$set_track_res(tmp.method,tmp.adm,tmp.tracker.list)

              session$sendCustomMessage('controlSpinner', list(action = "hide"))

              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Skipped: data sparsity error -- model will not be fitted."),
                         class = "error")

              next
            }


            ### Model log: emit the equivalent R code for this fit
            append_code(build_model_code(
              method        = tmp.method,
              adm_level     = tmp.adm,
              adm_num       = tmp.adm.num,
              strat_level   = CountryInfo$GADM_strata_level(),
              country_iso3  = country_iso3,
              indicator_var = CountryInfo$svy_indicator_var(),
              svy_year      = CountryInfo$svyYear_selected()
            ))

            ### Run model (wrapped with log capture so message() / warning()
            ### output emitted by the surveyPrev / SUMMER / INLA stack
            ### is teed into the Model Log).
            tmp.res <- tryCatch(
              {

                cov_mat_list <- AnalysisInfo$get_ad_options('adm_cov_list')

                #R.utils::withTimeout({
                tmp.res <- with_log_capture(suppressWarnings(fit_svy_model(cluster.geo= CountryInfo$svy_GPS_dat(),
                                                          #cluster.admin.info = tmp.geo.info,
                                                          gadm.list = CountryInfo$GADM_list(),
                                                          analysis.dat =   CountryInfo$svy_analysis_dat(),
                                                          model.gadm.level = tmp.adm.num,
                                                          #strat.gadm.level = strat.gadm.level,
                                                          strat.gadm.level = CountryInfo$GADM_strata_level(),
                                                          method = tmp.method,
                                                          aggregation =T,
                                                          #svy.strata = svy.strata,
                                                          #nested=AnalysisInfo$get_ad_options('nested'),
                                                          ### re-enabled: without this the covariates uploaded in the
                                                          ### UI were never passed to the model and were silently ignored
                                                          area_cov_frame = cov_mat_list[[tmp.adm]]
                                            )))
                #}, timeout = 300) ### 5 minutes for timeout
              },error = function(e) {
                tmp.tracker.list$status <<- 'Unsuccessful'

                if(inherits(e, "TimeoutException")) {
                  message("The operation timed out!")
                  tmp.tracker.list$message <<- 'Timed out. Took too long to fit the model.'

                } else {
                  tmp.tracker.list$message <<- e$message
                  message(e$message)
                }
                append_log(paste0("Error in fit_svy_model(): ", conditionMessage(e)),
                           class = "error")
                return(NULL)
              }
            )

            #if(!is.null(tmp.res$warning)){
            # tmp.tracker.list$status <- 'Warning'
            #  tmp.tracker.list$message <- tmp.res$warning}

            ### store model results
            AnalysisInfo$set_track_res(tmp.method,tmp.adm,tmp.tracker.list)

            AnalysisInfo$set_fitted_res(tmp.method,tmp.adm,tmp.res)

            ### set national estimates
            if(tmp.method=='Direct'&&tmp.adm=='National'){
              AnalysisInfo$Natl_res(tmp.res$res.natl)
              message(tmp.res$res.natl$direct.est)
            }

            ### Model log: final status for this cell
            if (identical(tmp.tracker.list$status, "Successful")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Model fitted successfully."),
                         class = "output")
              if (tmp.method == 'Direct' && tmp.adm == 'National' &&
                  !is.null(tmp.res$res.natl$direct.est)) {
                append_log(paste0("National direct estimate: ",
                                  signif(as.numeric(tmp.res$res.natl$direct.est), 4)),
                           class = "output")
              }
            } else {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] ", tmp.tracker.list$status, ": ",
                                tmp.tracker.list$message),
                         class = "error")
            }


            session$sendCustomMessage('controlSpinner', list(action = "hide"))

          }

        }
      }


    })


    ### run all models

    observeEvent(input$run_analysis_all, {



      if(CountryInfo$use_preloaded_Madagascar()){
        # AnalysisInfo$model_res_tracker_list(mdg.ex.res.tracker)
      }


      ### pop-up window if no model is selected
      selected_matrix <- AnalysisInfo$model_selection_mat()

      if(sum(selected_matrix == T, na.rm = TRUE)==0){
        showNoModelModal()
        return()
      }

      ### pop-up window if data upload is incomplete
      if(is.null(CountryInfo$svy_analysis_dat())){
        showNoDataModal()
        return()
      }

      req(CountryInfo$svy_analysis_dat())



      col_names_tmp <- col_names()
      res_tracker_list <- AnalysisInfo$model_res_tracker_list()
      strat.gadm.level <- CountryInfo$GADM_strata_level()

      ### set alternative survey strata
      svy.strata = NULL
      country_iso3 <- DHS.country.meta[DHS.country.meta$CountryName== CountryInfo$country(),'ISO3_CountryCode']
      if(country_iso3 %in% adm.05.strata.country){
        svy.strata = 'v024'
      }

      ### Model log: announce that we are running ALL selected models,
      ### including those that produced a sparsity warning.
      append_section("Model Fitting (all selected models)")
      append_log(paste0("# Country: ", CountryInfo$country(),
                        " | Survey year: ", CountryInfo$svyYear_selected(),
                        " | Indicator: ", CountryInfo$svy_indicator_var()),
                 class = "output")

      for (i in seq_len(nrows)) {
        for (j in seq_len(ncols())) {

          if(selected_matrix[i,j]==T){
            #message(paste0(i),':',paste0(j))

            tmp.method <- row_names[i]
            tmp.method.display <- method_names[i]
            tmp.adm <- col_names_tmp[j]
            tmp.adm.num <- admin_to_num(tmp.adm)



            message('Modelling at ',tmp.adm,' using ',tmp.method,' model.')

            session$sendCustomMessage('controlSpinner', list(action = "show",
                                                             message = paste0('Modelling at ',admin_level_label(tmp.adm, CountryInfo$country()),' using ',tmp.method.display,' approach. This might take a few minutes. Please wait...')))


            tmp.tracker.list <- res_tracker_list[[tmp.method]][[tmp.adm]]

            geo_info_list <- AnalysisInfo$cluster_admin_info_list()
            tmp.geo.info <- geo_info_list[[tmp.adm]]

            ### skip model if already tried
            if(!is.null(tmp.tracker.list$status)){

              if(tmp.tracker.list$status=='Warning'&tmp.tracker.list$message=='Model not fitted.'){
              }else{
                #message('Skip. Already tried modelling at ',tmp.adm,' using ',tmp.method.display,' approach.')
                session$sendCustomMessage('controlSpinner', list(action = "show",
                                                                 message = paste0('Skip. Already tried modelling at ',admin_level_label(tmp.adm, CountryInfo$country()),' using ',tmp.method.display,' approach.')))
                Sys.sleep(0.5)
                session$sendCustomMessage('controlSpinner', list(action = "hide"))

                append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                  "] Skipped (already attempted; status: ",
                                  tmp.tracker.list$status, ")."),
                           class = "output")

                next
              }
            }

            ### set model fitting status to Successful, assuming no error occurs
            tmp.tracker.list$status <- 'Successful'
            tmp.tracker.list$message <- 'Successful'


            screen_res_list <- AnalysisInfo$model_screen_list()

            tmp.screen <- screen_res_list[[tmp.method]][[tmp.adm]]

            tmp.flag <- tmp.screen$screen.flag
            tmp.message <- tmp.screen$screen.message


            if(tmp.flag=='Error'){

              tmp.tracker.list$status <- 'Unallowed'
              tmp.tracker.list$message <- 'Model will not be fitted.'
              AnalysisInfo$set_track_res(tmp.method,tmp.adm,tmp.tracker.list)

              session$sendCustomMessage('controlSpinner', list(action = "hide"))

              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Skipped: data sparsity error -- model will not be fitted."),
                         class = "error")

              next
            }

            if(tmp.flag=='Warning'){

              tmp.tracker.list$status <- 'Warning'
              tmp.tracker.list$message <- 'Model fitted, but interpret with caution due to data sparsity.'

              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Force-fitting despite sparsity warning. ",
                                "Interpret results with caution."),
                         class = "warning")

            }

            ### Model log: emit the equivalent R code for this fit
            append_code(build_model_code(
              method        = tmp.method,
              adm_level     = tmp.adm,
              adm_num       = tmp.adm.num,
              strat_level   = CountryInfo$GADM_strata_level(),
              country_iso3  = country_iso3,
              indicator_var = CountryInfo$svy_indicator_var(),
              svy_year      = CountryInfo$svyYear_selected()
            ))

            ### Run model (wrapped with log capture, see run_analysis_clear)
            tmp.res <- tryCatch(
              {

                #message(AnalysisInfo$get_ad_options('nested'))
                #message(typeof(AnalysisInfo$get_ad_options('nested')))
                cov_mat_list <- AnalysisInfo$get_ad_options('adm_cov_list')

                #R.utils::withTimeout({
                tmp.res <- with_log_capture(suppressWarnings(fit_svy_model(cluster.geo= CountryInfo$svy_GPS_dat(),
                                                          #cluster.admin.info = tmp.geo.info,
                                                          gadm.list = CountryInfo$GADM_list(),
                                                          analysis.dat =   CountryInfo$svy_analysis_dat(),
                                                          model.gadm.level = tmp.adm.num,
                                                          #strat.gadm.level = strat.gadm.level,
                                                          strat.gadm.level = CountryInfo$GADM_strata_level(),
                                                          method = tmp.method,
                                                          aggregation =T,
                                                          #svy.strata = svy.strata,
                                                          #nested=AnalysisInfo$get_ad_options('nested'),
                                                          ### re-enabled: without this the covariates uploaded in the
                                                          ### UI were never passed to the model and were silently ignored
                                                          area_cov_frame = cov_mat_list[[tmp.adm]]
                )))
                #}, timeout = 300) ### 5 minutes for timeout
              },error = function(e) {
                tmp.tracker.list$status <<- 'Unsuccessful'

                if(inherits(e, "TimeoutException")) {
                  message("The operation timed out!")
                  tmp.tracker.list$message <<- 'Timed out. Took too long to fit the model.'

                } else {
                  tmp.tracker.list$message <<- e$message
                  message(e$message)
                }
                append_log(paste0("Error in fit_svy_model(): ", conditionMessage(e)),
                           class = "error")
                return(NULL)
              }
            )

            #if(!is.null(tmp.res$warning)){
            # tmp.tracker.list$status <- 'Warning'
            #  tmp.tracker.list$message <- tmp.res$warning}

            ### store model results
            AnalysisInfo$set_track_res(tmp.method,tmp.adm,tmp.tracker.list)

            AnalysisInfo$set_fitted_res(tmp.method,tmp.adm,tmp.res)

            ### set national estimates
            if(tmp.method=='Direct'&&tmp.adm=='National'){
              AnalysisInfo$Natl_res(tmp.res$res.natl)
              message(tmp.res$res.natl$direct.est)
            }

            ### Model log: final status for this cell
            if (identical(tmp.tracker.list$status, "Successful")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] Model fitted successfully."),
                         class = "output")
              if (tmp.method == 'Direct' && tmp.adm == 'National' &&
                  !is.null(tmp.res$res.natl$direct.est)) {
                append_log(paste0("National direct estimate: ",
                                  signif(as.numeric(tmp.res$res.natl$direct.est), 4)),
                           class = "output")
              }
            } else if (identical(tmp.tracker.list$status, "Warning")) {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] ", tmp.tracker.list$message),
                         class = "warning")
            } else {
              append_log(paste0("[", admin_level_label(tmp.adm, CountryInfo$country()), " / ", tmp.method,
                                "] ", tmp.tracker.list$status, ": ",
                                tmp.tracker.list$message),
                         class = "error")
            }


            session$sendCustomMessage('controlSpinner', list(action = "hide"))

          }

        }
      }


    })






    ###############################################################
    ### Render a reactive table showing screening results
    ###############################################################

    output$screen_res <- DT::renderDT({


      screen_res_list <- AnalysisInfo$model_screen_list()
      model_selection_tracker <- AnalysisInfo$model_selection_mat()


      if(is.null(screen_res_list)|is.null(model_selection_tracker)){return()}
      ### initialize results storage
      screening_progress <- model_selection_tracker # whether a model has been checked
      screening_progress[,] <- T

      selected_res_tracker <- model_selection_tracker # check results
      rownames(selected_res_tracker) <- method_names

      selected_res_tracker[,] <- NA

      for (i in seq_len(dim(model_selection_tracker)[1])) {
        for (j in seq_len(dim(model_selection_tracker)[2])) {


          # do not display anything if not selected
          if(model_selection_tracker[i,j]==F){

            screening_progress[i,j] <- NA
            next

          }else{
            tmp.method <- rownames(model_selection_tracker)[i]
            tmp.adm <- colnames(model_selection_tracker)[j]


            tmp.screen <- screen_res_list[[tmp.method]][[tmp.adm]]

            tmp.flag <- tmp.screen$screen.flag
            tmp.message <- tmp.screen$screen.message

            #if(tmp.adm=='National'){tmp.status <- NULL}
            #message('Now at row ',tmp.method,' and column ',tmp.adm,' with model fitted',tmp.status, ' and message ',tmp.message)

            if(is.null(tmp.flag)){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML('<span style="color:orange;">&#9888; Model has not been checked. </span>'))
              screening_progress[i,j] <- F
              next
            }

            if(tmp.flag=='Clear'){
              selected_res_tracker[i,j] <- as.character(htmltools::HTML(paste0('<span style="color:green;">&#10004;',tmp.message, '</span>')))
              next
            }

            if(tmp.flag=='Error'){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML(paste('<span style="color:red;">&#10008;',tmp.message, '</span>')))
              next
            }

            if(tmp.flag=='Warning'){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML(paste('<span style="color:orange;">&#9888;',tmp.message, '</span>')))
              next
            }



          }


        }
      }

      AnalysisInfo$model_screen_ind_list(screening_progress)

      colnames(selected_res_tracker) <- admin_display_labels(colnames(selected_res_tracker),
                                                              CountryInfo$country())
      df <- DT::datatable(selected_res_tracker,
                          escape = FALSE, options = list(dom = 't',paging = FALSE, ordering = FALSE))
      return(df)

    })




    ###############################################################
    ### Render a reactive table showing the status of selected models
    ###############################################################

    output$Res_Status <- DT::renderDT({


      #res_status_list <- mdg.ex.res.tracker
      res_status_list <- AnalysisInfo$model_res_tracker_list()

      model_selection_tracker <- AnalysisInfo$model_selection_mat()

      selected_res_tracker <- model_selection_tracker
      rownames(selected_res_tracker) <- method_names

      selected_res_tracker[,] <- NA

      for (i in seq_len(dim(model_selection_tracker)[1])) {
        for (j in seq_len(dim(model_selection_tracker)[2])) {


          # do not display anything if not selected
          if(model_selection_tracker[i,j]==F){


            next

          }else{
            tmp.method <- rownames(model_selection_tracker)[i]
            tmp.adm <- colnames(model_selection_tracker)[j]

            tmp.status <- res_status_list[[tmp.method]][[tmp.adm]]$status
            tmp.message <- res_status_list[[tmp.method]][[tmp.adm]]$message

            #if(tmp.adm=='National'){tmp.status <- NULL}
            #message('Now at row ',tmp.method,' and column ',tmp.adm,' with model fitted',tmp.status, ' and message ',tmp.message)

            if(is.null(tmp.status)){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML('<span style="color:orange;">&#9888; Model not yet run. </span>'))
              next
            }

            if(tmp.status=='Successful'){
              selected_res_tracker[i,j] <- as.character(htmltools::HTML('<span style="color:green;">&#10004; Successful</span>'))
              next
            }

            if(tmp.status=='Unallowed'){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML(paste('<span style="color:gray;">&#10008;',tmp.message, '</span>')))
              next
            }

            if(tmp.status=='Unsuccessful'){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML(paste('<span style="color:red;">&#10008;', 'Unsuccessful: ',tmp.message, '</span>')))
              next
            }

            if(tmp.status=='Warning'){
              selected_res_tracker[i, j] <- as.character(htmltools::HTML(paste('<span style="color:orange;">&#9888;',tmp.message, '</span>')))
              next
            }



          }


        }
      }

      colnames(selected_res_tracker) <- admin_display_labels(colnames(selected_res_tracker),
                                                              CountryInfo$country())
      df <- DT::datatable(selected_res_tracker,
                          escape = FALSE, options = list(dom = 't',paging = FALSE, ordering = FALSE))
      return(df)

    })


    ###############################################################
    ### Model Log: render the running transcript
    ###############################################################

    ## Build the HTML view of the log. Each entry is rendered on its own
    ## line, coloured by class. We use a <pre>-like styled <div> so
    ## whitespace and indentation in code blocks are preserved.
    output$model_log_console <- renderUI({
      entries <- model_log()

      if (length(entries) == 0) {
        return(HTML(paste0(
          "<span class='log-message'># Model Log is empty.</span>\n",
          "<span class='log-output'>",
          "Run the Data Sparsity Check or Model Fitting in the ",
          "'Model Implementation' tab to populate this log.</span>"
        )))
      }

      lines <- vapply(entries, function(e) {
        cls <- switch(e$class,
                      "section" = "log-section",
                      "code"    = "log-code",
                      "output"  = "log-output",
                      "message" = "log-message",
                      "warning" = "log-warning",
                      "error"   = "log-error",
                      "log-output")
        prompt_html <- ""
        if (identical(e$class, "code")) {
          # First char of a code line is already '> ' or '+ ' (see
          # append_code). Split it off so we can paint the prompt
          # differently from the code itself.
          if (nchar(e$text) >= 2 &&
              substr(e$text, 1, 2) %in% c("> ", "+ ")) {
            prompt_html <- paste0(
              "<span class='log-prompt'>",
              .escape_html(substr(e$text, 1, 2)),
              "</span>"
            )
            body <- .escape_html(substr(e$text, 3, nchar(e$text)))
            return(paste0(prompt_html,
                          "<span class='", cls, "'>", body, "</span>"))
          }
        }
        paste0("<span class='log-time'>[", e$time, "] </span>",
               "<span class='", cls, "'>",
               .escape_html(e$text),
               "</span>")
      }, character(1))

      HTML(paste(lines, collapse = "\n"))
    })

    ## Clear button
    observeEvent(input$model_log_clear, {
      model_log(list())
    })

    ## Copy to clipboard: assemble a plain-text version of the log and
    ## ship it to the small JS handler registered in the UI. The handler
    ## uses document.execCommand('copy') so it works without extra deps.
    observeEvent(input$model_log_copy, {
      entries <- model_log()
      if (length(entries) == 0) {
        showNotification("Model Log is empty -- nothing to copy.",
                         type = "warning", duration = 3)
        return()
      }
      txt <- paste(vapply(entries, function(e) {
        if (identical(e$class, "code") || identical(e$class, "section")) {
          e$text
        } else {
          paste0("[", e$time, "] ", e$text)
        }
      }, character(1)), collapse = "\n")
      session$sendCustomMessage(session$ns("model_log_copy_msg"), txt)
      showNotification("Model Log copied to clipboard.",
                       type = "message", duration = 2)
    })

    ## Download handler: same plain-text rendering, saved as .txt
    output$model_log_download <- downloadHandler(
      filename = function() {
        country  <- tryCatch(CountryInfo$country(), error = function(e) "country")
        if (is.null(country) || !nzchar(country)) country <- "country"
        ind <- tryCatch(CountryInfo$svy_indicator_var(),
                        error = function(e) "indicator")
        if (is.null(ind) || !nzchar(ind)) ind <- "indicator"
        stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
        paste0("sae4health_model_log_",
               gsub("[^A-Za-z0-9]+", "_", country), "_",
               gsub("[^A-Za-z0-9]+", "_", ind), "_",
               stamp, ".txt")
      },
      content = function(file) {
        entries <- model_log()
        header <- c(
          "# sae4health Model Log",
          paste0("# Country:    ",
                 tryCatch(CountryInfo$country(),  error = function(e) "")),
          paste0("# Survey:     ",
                 tryCatch(CountryInfo$svyYear_selected(),
                          error = function(e) "")),
          paste0("# Indicator:  ",
                 tryCatch(CountryInfo$svy_indicator_var(),
                          error = function(e) "")),
          paste0("# Exported:   ", format(Sys.time(), usetz = TRUE)),
          "#",
          ""
        )
        body <- if (length(entries) == 0) {
          "# (log is empty)"
        } else {
          vapply(entries, function(e) {
            if (identical(e$class, "code") || identical(e$class, "section")) {
              e$text
            } else {
              paste0("[", e$time, "] ", e$text)
            }
          }, character(1))
        }
        writeLines(c(header, body), con = file)
      }
    )




  })
}

## To be copied in the UI
# mod_model_selection_ui("model_selection_1")

## To be copied in the server
# mod_model_selection_server("model_selection_1")

