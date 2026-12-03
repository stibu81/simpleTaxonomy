#' Run simpleTaxonomy Shiny App
#'
#' Run the simple shiny app that is included with simpleTaxonomy. The app
#' provides several features to interact with a `taxonomy_graph`.
#' A `taxonomy_graph` can be read from a file or an URL. By default, the
#' app loads the data from <https://github.com/stibu81/taxonomyData>.
#'
#' @param file Path to a file containing a `taxonomy_graph`. If omitted, the
#' data from <https://github.com/stibu81/taxonomyData> is used.
#' @param root character giving the common or scientific name of the taxon to
#' select as root. If omitted, the actual root of the taxonomy graph is used.
#' If the selected root does not exist in the graph, the app also falls
#' back on the actual root of the graph.
#' @param expand_ranks a list of ranks that should always be expanded. This
#' can be changed interactively in the app.
#' @param image_size numeric giving the default image width in pixels used in
#' the app. The user can change this interactively in the app.
#' @param link_length numeric giving the default length of links in pixels
#' used in the app. The user can change this interactively in the app.
#' @param local_country country code for the "local country". If the taxonomy
#' has taxa that are marked as local, the flag of this country will be
#' shown in the tooltip. If the columns "local" does not exist in the
#' data, this argument has no effect. If no country code is given, a
#' generic location marker will be used instead. To find available flag codes,
#' use [`get_flag_info()`].
#' @param launch_browser logical, if \code{TRUE}, the application
#' is opened in the system's default browser, if \code{FALSE},
#' no browser is started. If the argument is omitted, the value
#' according to the option \code{shiny.launch.browser} is used,
#' which in RStudio opens the internal shiny viewer.
#'
#' @export

run_taxonomy <- function(file = NULL,
                         root = NULL,
                         expand_ranks = c("Gattung", "Art", "Unterart"),
                         image_size = c("250", "60", "120", "330", "500"),
                         link_length = 200,
                         local_country = NULL,
                         launch_browser = NULL) {

  app_dir <- system.file("shinyApp", package = "simpleTaxonomy")
  if (app_dir == "") {
    # nocov start
    cli::cli_abort(
      "Could not find the shiny app. Try re-installing \"simpleTaxonomy\"."
    )
    # nocov end
  }

  # the available sizes are taken from here:
  # https://www.mediawiki.org/wiki/Common_thumbnail_sizes
  image_size <- match.arg(image_size)

  # prepare the file path: since the app will run in its own working directory,
  # relative paths do not work. => If file is not missing or an URL,
  # normalise the path.
  if (!is.null(file) && !is_url(file)) {
    file <- normalizePath(file)
  }

  # to avoid an error during runtime, check validity of the flag code here
  if (!is.null(local_country)) {
    available_flags <- get_flag_info()$code
    if (!local_country %in% available_flags) {
      cli::cli_abort(
        c(
          "!" = "Flag with code {.val {local_country}} was not found.",
          "i" = paste(
            "Use {.run [get_flag_info()](simpleTaxonomy::get_flag_info())}",
            "to find available flag codes."
          )
        )
      )
    }
  }

  # pass settings as options to the app
  options(
    simpleTaxonomy_file = file,
    simpleTaxonomy_root = root,
    simpleTaxonomy_expand_ranks = expand_ranks,
    simpleTaxonomy_image_size = image_size,
    simpleTaxonomy_link_length = link_length,
    simpleTaxonomy_local_country = local_country
  )

  if (is.null(launch_browser)) {
    launch_browser <- getOption("shiny.launch.browser", interactive())
  }

  rlang::check_installed(
    c("shiny", "shinyWidgets", "bslib", "DT", "logger"),
    "in order to run the app."
  )

  shiny::shinyAppDir(
    app_dir,
    options = list(display.mode = "normal",
                   launch.browser = launch_browser)
  )
}


create_counts_dt <- function(taxonomy,
                             root,
                             by_rank,
                             only_major_ranks,
                             show_all) {
  if (root != "") {
      by_rank <- if (!by_rank %in% c("", "ohne")) by_rank
      # catch error in count_ranks() and return empty tibble in case of error
      # not catching this error leads to an error message briefly flashing
      # in some situations.
      rank_counts <- tryCatch(
        count_ranks(
          taxonomy,
          subgraph = root,
          by_rank = by_rank,
          only_major_ranks = only_major_ranks
        ),
        error = function(e) dplyr::tibble()
      )

      # set the number of rows to show. Only show the pagination-controls
      # (dom = "p) if there are multiple pages.
      n_rows <- if (show_all) 1000 else 12
      dom <- if (nrow(rank_counts) > n_rows) "ftp" else "ft"

      # if there is no summary by rank, use better column names
      if (is.null(by_rank)) {
        names(rank_counts) <- c("Rangstufe", "Anzahl")
      }

      DT::datatable(
        rank_counts,
        rownames = FALSE,
        selection = "none",
        extensions = "FixedColumns",
        options = list(
          dom = dom,
          pageLength = n_rows,
          language  = list(
            search = "<b>Suche:</b>",
            emptyTable = "Es sind keine Daten verf\u00fcgbar.",
            paginate = list(previous = "Zur\u00fcck", `next` = "N\u00e4chste")
          ),
          scrollX = TRUE,
          fixedColumns = list(leftColumns = 1)
        )
      )
    }
}

# create a button with a wikipedia link for a taxon
# use id to use different shiny ids if multiple buttons are
# created in the same app.
create_wiki_button <- function(taxonomy, taxon, id = 1) {
  if (taxon == "") return(NULL)

  taxon <- get_taxon_names(taxonomy, taxon)
  i_taxon <- names(igraph::V(taxonomy)) == taxon
  sci <- igraph::vertex_attr(taxonomy, "scientific")[i_taxon]
  link <- paste0(
    "https://de.wikipedia.org/wiki/",
    stringr::str_replace_all(if (is.na(sci)) taxon else sci, " +", "_")
  )
  shiny::actionButton(
    inputId = paste0("wiki_button", id),
    class = "btn-primary btn-rounded",
    label = taxon,
    icon = shiny::icon("wikipedia-w"),
    onclick = paste0("window.open(\"", link, "\", \"_blank\")")
  )
}


# Put multiple UI elements on a row.
# I haven't found a more "shiny-native" way to do this, but using
# a div with class "d-flex" does the job well.
flex_row <- function(..., gap = 2) {
  if (!is.numeric(gap)) {
    cli::cli_abort("gap must be a numeric value.")
  }
  gap <- as.integer(gap)

  shiny::div(
    class = glue::glue("d-flex align-items-start gap-{gap}"),
    ...
  )
}


show_error <- function(error) {
  dialog <- shiny::modalDialog(
    "Fehlermeldung:", shiny::br(),
    error$message,
    title = "Fehler beim Lesen der Datei",
    footer = shiny::modalButton("OK") %>%
        shiny::tagAppendAttributes(class = "btn btn-primary"),
    easyClose = TRUE
  )

  shiny::showModal(dialog)
}