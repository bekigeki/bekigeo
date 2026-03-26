#' List directory contents from an HTML index
#'
#' Reads an HTML directory listing (e.g. from an Apache-style index page),
#' extracts all linked entries and returns their hrefs, excluding the parent
#' directory entry `"../"`.
#'
#' @param url Character scalar. URL of the HTML directory listing to parse.
#'
#' @return A character vector of relative hrefs contained in the page,
#'   without `"../"`.
#'
#' @examples
#' \dontrun{
#'   list_dir("https://example.org/data/")
#' }
#' @export
list_dir <- function(url) {
  html <- read_html(url)
  hrefs <- html_elements(html, "a") |> html_attr("href")
  hrefs[!hrefs %in% c("../")]
}

#' Crawl VG250 directory structure
#'
#' Traverses a VG250 base URL that exposes an HTML index, collects all ZIP
#' file URLs found in the root directory and in all immediate year
#' subdirectories (identified by trailing `"/"`), and returns their full URLs.
#'
#' @param base Character scalar. Base URL of the VG250 directory, ending with
#'   a slash, e.g. `"https://example.org/vg250/"`.
#'
#' @return A character vector of full URLs to all discovered ZIP files.
#'
#' @examples
#' \dontrun{
#'   crawl_vg250("https://example.org/vg250/")
#' }
#' @export
crawl_vg250 <- function(base) {
  # entries at root
  hrefs_root <- list_dir(base)

  # year dirs end with "/"
  year_dirs  <- hrefs_root[str_detect(hrefs_root, "/$")]
  files_root <- hrefs_root[str_detect(hrefs_root, "\\.zip$")]

  # build full URLs for root files
  urls_root <- paste0(base, files_root)

  # for each year dir, list and build full URLs
  urls_years <- map(year_dirs, function(yr) {
    u <- paste0(base, yr)
    files <- list_dir(u)
    files_zip <- files[str_detect(files, "\\.zip$")]
    paste0(u, files_zip)
  }) |> unlist()

  c(urls_root, urls_years)
}

#' Download VG250 ZIP files to a local cache
#'
#' Given a data frame of VG250 file metadata, creates a local directory
#' structure by CRS and year, and downloads all referenced ZIP files.
#'
#' @param df A data frame with at least the columns `url` (remote ZIP URL),
#'   `crs` (coordinate reference system identifier), and `year`
#'   (numeric or character).
#' @param crs Optional character vector of CRS codes to filter `df$crs` by
#'   before downloading. If `NULL`, all rows are used.
#' @param base_dir Character scalar. Root directory under which files are
#'   stored, organised as `base_dir/crs/year/`. Defaults to
#'   `"data-raw/vg250"`.
#'
#' @return The (possibly filtered) input data frame, invisibly, with the
#'   additional columns `target_dir` and `target_file`.
#'
#' @details
#' Missing or empty subsets after CRS filtering are detected early and
#' reported via a message, without performing any downloads.
#'
#' @examples
#' \dontrun{
#'   meta <- tibble::tibble(
#'     url  = c("https://example.org/vg250/ETRS89/vg250_2020.zip"),
#'     crs  = "gk3",
#'     year = 2020
#'   )
#'
#'   download_vg250(meta, crs = "gk3")
#' }
#' @export
download_vg250 <- function(df,
                           crs = NULL,
                           base_dir = "data-raw/vg250") {

  # optional filter by CRS (column df$crs)
  if (!is.null(crs)) {
    df <- df[which(df$crs %in% crs),]
  }

  if (nrow(df) == 0L) {
    message("No rows after filtering; nothing to download.")
    return(invisible(df))
  }

  df <- df |>
    mutate(
      target_dir  = file.path(base_dir, .data$crs, year),
      target_file = file.path(target_dir, basename(url))
    )

  unique(df$target_dir) |>
    walk(~ dir.create(.x, recursive = TRUE, showWarnings = FALSE))

  walk2(df$url, df$target_file,
        ~ download.file(.x, destfile = .y, mode = "wb"))

  invisible(df)
}
