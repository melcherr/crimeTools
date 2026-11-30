#' Line-based progress handler for progressr
#'
#' Creates a [progressr::progression_handler()] that prints progress as text
#' lines instead of a live progress bar. Each update shows a bar, the percentage
#' completed, the current step message, the minutes elapsed and a rough
#' estimate of the time remaining. The estimate assumes that the remaining
#' steps take as long on average as the completed ones.
#'
#' The handler reports the number of steps in `config$max_steps` at the start
#' of the analysis, so it is most useful when progress is signalled with a
#' known total (e.g. via [progressr::progressor()] with `steps`).
#'
#' @param bar_width Integer. Total width of the text progress bar in characters.
#'   Default is `30`.
#' @param ... Further arguments passed on to
#'   [progressr::make_progression_handler()], e.g. `intrusiveness` or `target`.
#'
#' @return A progression handler object of class `progression_handler` as
#'   returned by [progressr::make_progression_handler()].
#'
#' @details
#' The handler is registered under the name `"lines"`. Headline and progress
#' messages are produced with the cli package. The estimated remaining time is
#' omitted until at least one step has been completed.
#'
#' @seealso [progressr::handlers()], [progressr::with_progress()]
#'
#' @keywords internal
#' @examples
#' \dontrun{
#' progressr::handlers(crimeTools:::handler_lines(bar_width = 20))
#'
#' progressr::with_progress({
#'   p <- progressr::progressor(steps = 5)
#'   for (i in seq_len(5)) {
#'     Sys.sleep(0.5)
#'     p(sprintf("Script %d", i))
#'   }
#' })
#' }
#' @export
handler_lines <- function(bar_width = 30, ...) {
  start <- NULL
  progressr::make_progression_handler(
    "lines",
    reporter = list(
      initiate = function(config, state, ...) {
        start <<- Sys.time()
        cli::cli_h1("Analyseprozess: {config$max_steps} Skripte")
      },
      update = function(config, state, progression, ...) {
        anteil <- state$step / config$max_steps
        gefuellt <- round(anteil * bar_width)
        balken <- paste0(
          cli::col_green(strrep("█", gefuellt)),
          cli::col_silver(strrep("░", bar_width - gefuellt))
        )
        minuten <- as.numeric(difftime(Sys.time(), start, units = "mins"))
        rest <- if (state$step > 0) minuten / state$step * (config$max_steps - state$step) else NA
        meldung <- paste(state$message, collapse = " ")
        cli::cli_text(
          "{balken} {sprintf('%3.0f%%', 100 * anteil)} | {meldung} | ",
          "{sprintf('%.1f', minuten)} min vergangen",
          "{if (is.na(rest)) '' else sprintf(', grob ca. %.0f min verbleibend', rest)}"
        )
      }
    ),
    enable = TRUE,
    ...
  )
}
