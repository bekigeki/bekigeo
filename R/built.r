#' Unzip VG250 data for a given CRS
#'
#' For a given coordinate reference system (CRS), this function walks the
#' directory tree `base_dir/crs/<year>/`, looks for VG250 ZIP archives with
#' a fixed naming scheme, and unzips them into per-year subdirectories.
#'
#' @param crs Character scalar. CRS code used in the VG250 file names
#'   (e.g. `"utm32s"`), and as the second-level directory under `base_dir`.
#' @param base_dir Character scalar. Root directory containing VG250
#'   downloads, typically created by `download_vg250()`. Defaults to
#'   `"data-raw/vg250"`.
#'
#' @return Invisibly returns the path to the CRS directory.
#'
#' @details
#' Within `base_dir/crs/<year>/`, the function expects ZIP archives named
#' `vg250_12-31.<crs>.shape.ebenen.zip`. For each year, it unzips into
#' a folder named `vg250_12-31_<year>_<crs>` if that folder does not yet
#' exist. Existing unzipped directories are skipped.
#'
#' @examples
#' \dontrun{
#'   unz_vg250_crs("utm32s")
#' }
#' @export
unz_vg250_crs <- function(crs,
                          base_dir = "data-raw/vg250") {
  crs_dir <- file.path(base_dir, crs)

  if (!dir.exists(crs_dir)) {
    stop("Directory does not exist: ", crs_dir)
  }

  years <- list.dirs(crs_dir, full.names = FALSE, recursive = FALSE)

  for (year in years) {
    zip_dir  <- file.path(crs_dir, year)
    zip_file <- file.path(
      zip_dir,
      sprintf("vg250_12-31.%s.shape.ebenen.zip", crs)
    )
    out_dir  <- file.path(
      zip_dir,
      sprintf("vg250_12-31_%s_%s", year, crs)
    )

    if (!file.exists(zip_file)) {
      warning("ZIP not found for year ", year, " and crs ", crs, ": ", zip_file)
      next
    }

    if (!dir.exists(out_dir)) {
      message("Unzipping ", zip_file, " -> ", out_dir)
      unzip(zip_file, exdir = out_dir)
    } else {
      message("Skip ", year, " (", crs, ", already unzipped).")
    }
  }

  invisible(crs_dir)
}

#' Find VG250 shapefiles for a given level
#'
#' Recursively searches a root directory for VG250 shapefiles of a given
#' administrative level (GEM, KRS, or LAN) and returns their paths and
#' associated years.
#'
#' @param root Character scalar. Root directory under which shapefiles
#'   are stored. Defaults to `"data-raw"`.
#' @param level Character scalar, one of `"GEM"`, `"KRS"`, or `"LAN"`,
#'   selecting the VG250 administrative level to search for.
#'
#' @return A tibble with columns `path` (full file paths) and `year`
#'   (integer year extracted from the file path), with rows having
#'   `NA` years removed.
#'
#' @examples
#' \dontrun{
#'   paths_gem <- find_vg250_paths(root = "data-raw/vg250", level = "GEM")
#' }
#' @export
find_vg250_paths <- function(root = "data-raw",
                             level = c("GEM", "KRS", "LAN")) {
  level <- match.arg(level)
  pattern <- paste0("VG250_*", level, "\\.shp$")

  paths <- list.files(
    root,
    pattern    = pattern,
    full.names = TRUE,
    recursive  = TRUE,
    ignore.case = TRUE
  )

  years <- stringr::str_extract(paths, "([0-9]{4})") |> as.integer()

  tibble::tibble(path = paths, year = years) |>
    dplyr::filter(!is.na(year))
}


#' Build year-wise ID column map for VG250
#'
#' Inspects a set of VG250 shapefiles and determines, for each year,
#' which attribute column should be used as the primary ID, based on
#' common naming conventions of VG250 datasets.
#'
#' @param paths_df A data frame or tibble with columns `path` and `year`,
#'   typically produced by `find_vg250_paths()`.
#' @param level Character scalar, one of `"GEM"`, `"KRS"`, or `"LAN"`,
#'   specifying the VG250 administrative level. Controls the priority of
#'   candidate ID columns.
#'
#' @return A tibble with columns `year` and `id_col`, containing one row
#'   per year and the chosen ID column name (or `NA` if none could be
#'   determined).
#'
#' @details
#' For `level = "GEM"`, the preference order is `AGS_0`, `AGS`, `RS_0`,
#' `RS`, then `KEY`. For `level = "KRS"` or `"LAN"`, the preference is
#' `ARS_0`, `RS_0`, `ARS`, `RS`, `KEY`, `RAU`, then `SHN`.
#'
#' @examples
#' \dontrun{
#'   paths_gem <- find_vg250_paths("data-raw/vg250", level = "GEM")
#'   id_map_gem <- build_vg250_id_map(paths_gem, level = "GEM")
#' }
#' @export
build_vg250_id_map <- function(paths_df,
                               level = c("GEM", "KRS", "LAN")) {
  level <- match.arg(level)

  choose_id_col <- function(path, year) {
    x   <- sf::st_read(path, quiet = TRUE)
    nms <- names(x)

    non_empty <- function(col) col %in% nms && !all(is.na(x[[col]]))

    if (level == "GEM") {
      if (non_empty("AGS_0")) return("AGS_0")
      if (non_empty("AGS"))   return("AGS")
      if (non_empty("RS_0"))  return("RS_0")
      if (non_empty("RS"))    return("RS")
      if (non_empty("KEY"))   return("KEY")
    } else {
      if (non_empty("ARS_0")) return("ARS_0")
      if (non_empty("RS_0"))  return("RS_0")
      if (non_empty("ARS"))   return("ARS")
      if (non_empty("RS"))    return("RS")
      if (non_empty("KEY"))   return("KEY")
      if (non_empty("RAU"))   return("RAU")
      if (non_empty("SHN"))   return("SHN")
    }

    NA_character_
  }

  id_map <- purrr::map2_chr(paths_df$path, paths_df$year, choose_id_col)

  tibble::tibble(
    year   = paths_df$year,
    id_col = id_map
  ) |>
    dplyr::distinct(year, id_col)
}

#' Read one VG250 file for Thuringia at a given level
#'
#' Reads a single VG250 shapefile, ensures a coordinate reference system,
#' transforms it to a target CRS, and subsets to Thuringia using a
#' year-specific ID column from `id_map`.
#'
#' @param path Character scalar. Full path to the shapefile.
#' @param year Integer or character year corresponding to the file.
#' @param level Character scalar, one of `"GEM"`, `"KRS"`, or `"LAN"`,
#'   indicating the administrative level.
#' @param id_map A tibble with columns `year` and `id_col` as produced by
#'   `build_vg250_id_map()`.
#' @param target_crs Integer EPSG code of the target coordinate reference
#'   system. Defaults to `25832` (ETRS89 / UTM zone 32N).
#'
#' @return An `sf` object filtered to Thuringia, with columns `id`,
#'   all original attributes, and `geometry`, plus a `year` column.
#'
#' @examples
#' \dontrun{
#'   id_map <- build_vg250_id_map(paths_gem, level = "GEM")
#'   one <- read_one_vg250(paths_gem$path[1], paths_gem$year[1],
#'                         level = "GEM", id_map = id_map)
#' }
#' @export
read_one_vg250 <- function(path, year,
                           level = c("GEM", "KRS", "LAN"),
                           id_map,
                           target_crs = 25832) {
  level <- match.arg(level)

  x <- sf::st_read(path, quiet = TRUE)

  if (is.na(sf::st_crs(x))) {
    if (grepl("gk3", path))    sf::st_crs(x) <- 31467
    if (grepl("utm32s", path)) sf::st_crs(x) <- 25832
    if (grepl("utm32w", path)) sf::st_crs(x) <- 32632
  }

  x <- sf::st_transform(x, target_crs)

  id_col <- id_map$id_col[id_map$year == year]
  if (length(id_col) == 0L || is.na(id_col)) {
    stop("No id_col mapping for year ", year)
  }
  if (!id_col %in% names(x)) {
    stop("Mapped id_col ", id_col, " not in data for year ", year)
  }

  if ("WIRKSAMKEI" %in% names(x)) x[["WIRKSAMKEI"]]  <- as.character(x[["WIRKSAMKEI"]])
  if ("WIRKSAMKEIT" %in% names(x)) x[["WIRKSAMKEIT"]] <- as.character(x[["WIRKSAMKEIT"]])

  x |>
    dplyr::mutate(
      id   = .data[[id_col]],
      bl   = substr(id, 1, 2),
      year = year,
      .before = 1
    ) |>
    dplyr::filter(bl == "16") |>
    dplyr::select(id, dplyr::everything(), -bl)
}

#' Read all VG250 files for a given level (Thuringia only)
#'
#' Finds all VG250 shapefiles for the specified level under a root
#' directory, reads them, harmonises their CRS, and combines them into
#' a single `sf` object containing only features for Thuringia.
#'
#' @param root Character scalar. Root directory under which VG250 data
#'   is stored. Defaults to `"data-raw/vg250"`.
#' @param level Character scalar, one of `"GEM"`, `"KRS"`, or `"LAN"`,
#'   indicating the administrative level.
#' @param id_map A tibble with columns `year` and `id_col` as produced
#'   by `build_vg250_id_map()` for the same `level`.
#'
#' @return An `sf` object created by row-binding all per-year Thuringia
#'   subsets.
#'
#' @examples
#' \dontrun{
#'   paths_gem <- find_vg250_paths("data-raw/vg250", level = "GEM")
#'   id_map_gem <- build_vg250_id_map(paths_gem, level = "GEM")
#'   all_gem_th <- read_all_vg250_level(root = "data-raw/vg250",
#'                                      level = "GEM",
#'                                      id_map = id_map_gem)
#' }
#' @export
read_all_vg250_level <- function(root = "data-raw/vg250",
                                 level = c("GEM", "KRS", "LAN"),
                                 id_map) {
  level <- match.arg(level)
  df <- find_vg250_paths(root = root, level = level)

  lst <- purrr::map2(
    df$path,
    df$year,
    ~ read_one_vg250(.x, .y, level = level, id_map = id_map)
  )

  dplyr::bind_rows(lst)
}


