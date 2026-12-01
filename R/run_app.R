#' Run Flame
#'
#' Starts the Flame server: the REST API and, when built (`npm run build` in
#' `web/`), the web application on the same port.
#'
#' The server runs from a Flame source folder (the one that holds `api/run.R`).
#' Run it from inside that folder, or set the `FLAME_ROOT` environment variable to it.
#'
#' @param port Port number. Default 8000.
#' @param host Interface to listen on. Default "127.0.0.1"; use "0.0.0.0" in
#'   containers (put an HTTPS reverse proxy in front for public deployments).
#' @param workers Number of background enrichment workers.
#'
#' @return Invisible exit status of the server process.
#'
#' @examples
#' \dontrun{
#' run_flame()
#' }
#'
#' @export
run_flame <- function(port = 8000, host = "127.0.0.1", workers = 4) {
  root <- findFlameSourceRoot()
  if (is.null(root)) {
    stop("Could not find the Flame source folder (with api/run.R). Run run_flame() inside it, or set FLAME_ROOT to it.", call. = FALSE)
  }
  script <- file.path(root, "api", "run.R")
  env <- c(sprintf("FLAME_PORT=%s", port), sprintf("FLAME_HOST=%s", host),
           sprintf("FLAME_WORKERS=%s", workers))
  invisible(system2(file.path(R.home("bin"), "Rscript"), shQuote(script), env = env))
}

#' The Flame source folder (with DESCRIPTION and api/run.R), or NULL. The installed package has
#' no api/ folder, so look in FLAME_ROOT, the working directory and the package path, and in
#' the folders above them.
#' @keywords internal
findFlameSourceRoot <- function() {
  starts <- c(Sys.getenv("FLAME_ROOT"), getwd(), tryCatch(getFlameRoot(), error = function(e) ""))
  for (d in starts[nzchar(starts) & dir.exists(starts)]) {
    d <- normalizePath(d)
    repeat {
      if (file.exists(file.path(d, "api", "run.R")) && file.exists(file.path(d, "DESCRIPTION"))) return(d)
      up <- dirname(d)
      if (identical(up, d)) break
      d <- up
    }
  }
  NULL
}
