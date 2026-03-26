#' Create VG250 overlay GIF for Thuringia
#'
#' Generates an animated GIF that overlays VG250 boundary geometries for
#' Thuringia over time at a chosen administrative level (KRS, GEM, LAN). For
#' each year, the current year's boundaries are drawn in black, and, if
#' available, the previous year's boundaries are shown in light grey.
#'
#' @param x An `sf` object (or data frame) containing at least a `year`
#'   column with the reference year and geometry, plus a `url` column used
#'   for captioning the data source.
#' @param level Character scalar, one of `"KRS"`, `"GEM"`, or `"LAN"`,
#'   indicating the VG250 administrative level displayed in the plot. This
#'   is used only for labelling frame files.
#' @param frames_dir Character scalar. Directory where individual PNG
#'   frames are written before GIF creation. It will be created if it does
#'   not exist.
#' @param gif_path Character scalar. File path of the output GIF to be
#'   written.
#' @param title_prefix Character scalar. Text prefix for the plot title;
#'   the year is appended automatically. Defaults to
#'   `"Grenzen Thüringen –"`.
#' @param layer_label Character scalar. Subtitle describing the layer
#'   styling. Defaults to `"Schwarz: aktuelles Jahr, Hellgrau: Vorjahr"`.
#' @param fps Numeric. Frames per second for the resulting GIF animation.
#'   Defaults to `1`.
#'
#' @return Invisibly returns the path to the created GIF file.
#'
#' @details
#' The function requires `ggplot2` and `magick`. For each distinct year in
#' `x$year`, a PNG frame is created in `frames_dir` with the current
#' year’s geometries in black and, if available, the previous year’s
#' geometries in light grey. All frames are then combined into an animated
#' GIF at the desired frame rate.
#'
#' @examples
#' \dontrun{
#'   plot_vg250_overlay_gif(
#'     x          = vg250_th_gem,
#'     level      = "GEM",
#'     frames_dir = "fig/vg250_gem_frames",
#'     gif_path   = "fig/vg250_gem_overlay.gif"
#'   )
#' }
#' @export
plot_vg250_overlay_gif <- function(x,
                                   level = c("KRS", "GEM", "LAN"),
                                   frames_dir,
                                   gif_path,
                                   title_prefix = "Grenzen Thüringen –",
                                   layer_label = "Schwarz: aktuelles Jahr, Hellgrau: Vorjahr",
                                   fps = 1) {
  level <- match.arg(level)

  years <- sort(unique(x$year))

  dir.create(frames_dir, recursive = TRUE, showWarnings = FALSE)

  for (i in seq_along(years)) {
    y  <- years[i]
    y0 <- if (i == 1) NA_integer_ else years[i - 1]

    cur  <- dplyr::filter(x, year == y)
    prev <- if (!is.na(y0)) dplyr::filter(x, year == y0) else NULL

    url <- unique(cur$url)

    p <- ggplot2::ggplot() +
      { if (!is.null(prev))
          ggplot2::geom_sf(
            data  = prev,
            fill  = NA,
            color = "grey80",
            size  = 0.2
          )
        else NULL } +
      ggplot2::geom_sf(
        data  = cur,
        fill  = NA,
        color = "black",
        size  = 0.4
      ) +
      ggplot2::coord_sf() +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text    = ggplot2::element_blank(),
        axis.ticks   = ggplot2::element_blank(),
        panel.grid   = ggplot2::element_blank(),
        plot.caption = ggplot2::element_text(size = 6, hjust = 0,
                                             face = "italic")
      ) +
      ggplot2::labs(
        title    = paste(title_prefix, y),
        subtitle = layer_label,
        caption  = paste0(
          "Geodaten basieren auf „Verwaltungsgebiete 1:250\\u202f000 (VG250)“,\n",
          "© GeoBasis-DE / BKG (", y, "), bezogen über\n",
          url,
          " (Daten verändert)."
        )
      )

    ggplot2::ggsave(
      filename = file.path(
        frames_dir,
        sprintf("th_%s_overlay_%d.png", tolower(level), y)
      ),
      plot   = p,
      width  = 6,
      height = 6,
      dpi    = 300
    )
  }

  png_files <- list.files(
    frames_dir,
    pattern    = sprintf("th_%s_overlay_\\d+\\.png$", tolower(level)),
    full.names = TRUE
  )

  img <- magick::image_read(png_files) |>
    magick::image_animate(fps = fps)

  magick::image_write(img, gif_path)

  invisible(gif_path)
}

