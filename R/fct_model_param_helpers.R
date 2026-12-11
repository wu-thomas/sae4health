###############################################################
### Helpers to extract the key fitted model parameters
### (fixed effects + hyperparameters) from fitted model objects
### for display on the Model Fitting page
### ("Examine Fitted Model Object" section).
###
### Fitted objects come straight from surveyPrev:
###   - Direct : surveyPrev::directEST()    -> design-based, no model parameters
###   - FH     : surveyPrev::fhModel()      -> INLA fit at obj$model$fit
###                                            (SUMMER::smoothSurvey object)
###   - Unit   : surveyPrev::clusterModel() -> INLA fit at obj$inla
###              (U5MR / IMR: obj$inla is NULL and one clusterModel per
###               age band is stored in obj$hazards)
###############################################################


#' Locate the INLA fit(s) inside a fitted model object
#'
#' @param model.obj fitted model object stored in AnalysisInfo$model_res_list()
#' @param method one of 'Direct', 'FH', 'Unit'
#'
#' @return named list of INLA objects (names are age bands for mortality
#'   unit-level models, otherwise a single unnamed element), or NULL
#'
#' @noRd
get_inla_fits <- function(model.obj, method) {

  if (is.null(model.obj) || method == 'Direct') return(NULL)

  is_inla <- function(x) !is.null(x) && (inherits(x, 'inla') ||
                                           (is.list(x) && !is.null(x$summary.fixed)))

  if (method == 'FH') {
    fit <- tryCatch(model.obj$model$fit, error = function(e) NULL)
    if (is_inla(fit)) return(list(fit))
    return(NULL)
  }

  if (method == 'Unit') {
    if (is_inla(model.obj$inla)) return(list(model.obj$inla))

    ### mortality indicators: separate hazard model per age band
    if (!is.null(model.obj$hazards) && length(model.obj$hazards) > 0) {
      fits <- lapply(model.obj$hazards, function(h) h$inla)
      keep <- vapply(fits, is_inla, logical(1))
      if (any(keep)) return(fits[keep])
    }
  }

  NULL
}


#' Posterior summary of a transformed parameter from its INLA marginal
#'
#' @description Numerically integrates a marginal density (two-column matrix
#'   x / y as returned by INLA) to obtain the posterior mean and SD of g(x).
#'   Quantiles are obtained by applying the (monotone) transform to the
#'   quantiles reported by INLA, so no INLA functions are needed.
#'
#' @noRd
transformed_marginal_summary <- function(marginal, g) {

  out <- c(mean = NA_real_, sd = NA_real_)
  if (is.null(marginal)) return(out)

  marginal <- as.matrix(marginal)
  if (ncol(marginal) < 2) return(out)

  x <- marginal[, 1]
  y <- marginal[, 2]
  ok <- is.finite(x) & is.finite(y) & x > 0
  x <- x[ok]
  y <- y[ok]
  if (length(x) < 3) return(out)

  ord <- order(x)
  x <- x[ord]
  y <- y[ord]

  trap <- function(f) sum(diff(x) * (utils::head(f, -1) + utils::tail(f, -1)) / 2)

  norm.const <- trap(y)
  if (!is.finite(norm.const) || norm.const <= 0) return(out)

  gx <- g(x)
  m1 <- trap(gx * y) / norm.const
  m2 <- trap(gx^2 * y) / norm.const

  out['mean'] <- m1
  out['sd'] <- sqrt(max(m2 - m1^2, 0))
  out
}


#' Tidy the quantile columns of an INLA summary table
#'
#' @return data.frame with columns mean, sd, lower, median, upper
#'
#' @noRd
tidy_inla_summary <- function(tab) {

  if (is.null(tab) || nrow(tab) == 0) return(NULL)

  tab <- as.data.frame(tab)
  q.cols <- grep('quant$', colnames(tab), value = TRUE)
  q.vals <- suppressWarnings(as.numeric(sub('quant$', '', q.cols)))
  q.cols <- q.cols[order(q.vals)]
  q.vals <- sort(q.vals)

  med.col <- q.cols[which.min(abs(q.vals - 0.5))]

  data.frame(
    mean   = tab[['mean']],
    sd     = tab[['sd']],
    lower  = if (length(q.cols) >= 2) tab[[q.cols[1]]] else NA_real_,
    median = if (length(med.col) == 1) tab[[med.col]] else NA_real_,
    upper  = if (length(q.cols) >= 2) tab[[q.cols[length(q.cols)]]] else NA_real_,
    row.names = rownames(tab),
    stringsAsFactors = FALSE
  )
}


#' Readable labels for INLA fixed effect names
#'
#' @noRd
label_fixed_effect <- function(x) {
  out <- htmltools::htmlEscape(x)
  out[x == '(Intercept)'] <- 'Intercept'
  out <- sub('^strataurban$', 'Urban (vs. rural)', out)
  out <- sub('^stratarural$', 'Rural (vs. urban)', out)
  out
}


#' Extract the key parameters from one INLA fit
#'
#' @return data.frame (labels may contain HTML entities) with columns Group, Parameter, Mean, SD, Lower,
#'   Median, Upper (Lower / Upper are the 2.5% / 97.5% posterior quantiles
#'   for the default 95% interval)
#'
#' @noRd
extract_inla_key_params <- function(fit, group.prefix = NULL) {

  rows <- list()

  ### ---------- fixed effects (logit scale) ----------
  fixed <- tidy_inla_summary(fit$summary.fixed)
  if (!is.null(fixed) && nrow(fixed) > 0) {
    rows[[length(rows) + 1]] <- data.frame(
      Group = 'Fixed effects (logit scale)',
      Parameter = label_fixed_effect(rownames(fixed)),
      fixed,
      row.names = NULL, stringsAsFactors = FALSE
    )
  }

  ### ---------- hyperparameters ----------
  hyper <- tidy_inla_summary(fit$summary.hyperpar)
  if (!is.null(hyper) && nrow(hyper) > 0) {

    hyper.rows <- list()

    for (nm in rownames(hyper)) {

      h <- hyper[nm, , drop = FALSE]

      if (grepl('^Precision for ', nm)) {

        ### report precision tau as a standard deviation 1/sqrt(tau)
        effect <- sub('^Precision for ', '', nm)
        to_sd <- function(tau) 1 / sqrt(tau)
        marg <- fit$marginals.hyperpar[[nm]]
        ms <- transformed_marginal_summary(marg, to_sd)

        label <- if (effect %in% c('sID', 'region.struct')) {
          'Total spatial SD, &sigma; (BYM2)'
        } else if (grepl('cluster', effect, ignore.case = TRUE)) {
          'Cluster random effect SD'
        } else {
          paste0('SD of random effect: ', htmltools::htmlEscape(effect))
        }

        hyper.rows[[length(hyper.rows) + 1]] <- data.frame(
          Parameter = label,
          mean   = unname(ms['mean']),
          sd     = unname(ms['sd']),
          lower  = to_sd(h$upper),   # decreasing transform: quantiles swap
          median = to_sd(h$median),
          upper  = to_sd(h$lower),
          stringsAsFactors = FALSE
        )

      } else {

        label <- if (grepl('^Phi for ', nm)) {
          'Spatial proportion, &phi; (BYM2)'
        } else if (grepl('overdispersion', nm, ignore.case = TRUE)) {
          'Beta-binomial overdispersion, &rho;'
        } else {
          htmltools::htmlEscape(nm)
        }

        hyper.rows[[length(hyper.rows) + 1]] <- data.frame(
          Parameter = label,
          h,
          row.names = NULL, stringsAsFactors = FALSE
        )
      }
    }

    hyper.df <- do.call(rbind, hyper.rows)
    hyper.df <- data.frame(Group = 'Hyperparameters', hyper.df,
                           row.names = NULL, stringsAsFactors = FALSE)
    rows[[length(rows) + 1]] <- hyper.df
  }

  if (length(rows) == 0) return(NULL)

  out <- do.call(rbind, rows)
  if (!is.null(group.prefix)) out$Group <- paste0(group.prefix, ' &mdash; ', out$Group)

  colnames(out) <- c('Group', 'Parameter', 'Mean', 'SD', 'Lower', 'Median', 'Upper')
  rownames(out) <- NULL
  out
}


#' Key parameter table for a fitted model object
#'
#' @param model.obj fitted model object stored in AnalysisInfo$model_res_list()
#' @param method one of 'Direct', 'FH', 'Unit'
#'
#' @return data.frame (see extract_inla_key_params) or NULL when the object
#'   has no model parameters (e.g. Direct estimates)
#'
#' @noRd
get_model_param_table <- function(model.obj, method) {

  fits <- get_inla_fits(model.obj, method)
  if (is.null(fits)) return(NULL)

  multi <- length(fits) > 1 || !is.null(names(fits))

  tabs <- lapply(seq_along(fits), function(i) {
    prefix <- NULL
    if (multi) prefix <- paste0('Age ', htmltools::htmlEscape(names(fits)[i]), ' months')
    tryCatch(extract_inla_key_params(fits[[i]], group.prefix = prefix),
             error = function(e) NULL)
  })

  tabs <- tabs[!vapply(tabs, is.null, logical(1))]
  if (length(tabs) == 0) return(NULL)

  do.call(rbind, tabs)
}


#' Short model information lines shown under the parameter table
#'
#' @return character vector (may contain HTML entities; render with HTML())
#'
#' @noRd
get_model_info_lines <- function(model.obj, method) {

  info <- character(0)

  if (method == 'FH') {
    info <- c(info, paste0('Area-level (Fay&ndash;Herriot) model: Gaussian likelihood for the ',
                           'logit-transformed direct estimates, with a BYM2 spatial random effect.'))
  } else if (method == 'Unit') {
    info <- c(info, paste0('Unit-level model: beta-binomial likelihood for cluster-level counts, ',
                           'with a BYM2 spatial random effect.'))
    if (!is.null(model.obj$hazards)) {
      info <- c(info, paste0('For mortality indicators a separate hazard model is fitted for each ',
                             'age band (', htmltools::htmlEscape(paste(names(model.obj$hazards), collapse = ', ')),
                             ' months) and the hazards are combined into the final estimate.'))
    }
  }

  info
}


#' Render the key parameter table as a formatted HTML table
#'
#' @description Plain HTML (Bootstrap table classes) with a shaded header row
#'   for each parameter group; avoids any dependency on DT extensions.
#'
#' @param param.tab output of get_model_param_table()
#' @param digits number of decimal places
#'
#' @noRd
render_param_table_html <- function(param.tab, digits = 3) {

  num.cols <- c('Median', 'Lower', 'Upper')
  col.labels <- c('Posterior Median', '2.5%', '97.5%')

  fmt <- function(v) ifelse(is.na(v), '&ndash;', formatC(v, format = 'f', digits = digits))

  cell.style <- 'text-align: right; padding: 6px 12px; font-variant-numeric: tabular-nums;'
  name.style <- 'text-align: left; padding: 6px 12px 6px 22px;'
  group.style <- paste0('background-color: #eef3f9; font-weight: 600; color: #2c3e50; ',
                        'padding: 6px 12px; border-top: 2px solid #c9d6e6;')

  header <- htmltools::tags$thead(
    htmltools::tags$tr(
      style = 'background-color: #f7f7f7;',
      htmltools::tags$th('Parameter', style = 'text-align: left; padding: 8px 12px;'),
      lapply(col.labels, function(l) htmltools::tags$th(l, style = 'text-align: right; padding: 8px 12px;'))
    )
  )

  groups <- unique(param.tab$Group)

  body.rows <- lapply(groups, function(g) {
    sub <- param.tab[param.tab$Group == g, , drop = FALSE]
    c(
      list(htmltools::tags$tr(htmltools::tags$td(htmltools::HTML(g), colspan = length(num.cols) + 1, style = group.style))),
      lapply(seq_len(nrow(sub)), function(i) {
        htmltools::tags$tr(
          htmltools::tags$td(htmltools::HTML(sub$Parameter[i]), style = name.style),
          lapply(num.cols, function(cc) htmltools::tags$td(htmltools::HTML(fmt(sub[[cc]][i])), style = cell.style))
        )
      })
    )
  })

  htmltools::tags$div(
    style = 'overflow-x: auto;',
    htmltools::tags$table(
      class = 'table table-condensed table-hover',
      style = 'width: 100%; font-size: 15px; margin-bottom: 5px; border-bottom: 1px solid #ddd;',
      header,
      htmltools::tags$tbody(do.call(c, body.rows))
    )
  )
}
