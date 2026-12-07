#' @rdname plot.pacea_oi
#'
#' @details For `pacea_area` objects, this function visualises the boundaries
#'   of spatial areas with optional coastline, EEZ layers and labelling of area
#'   when appropriate.
#'
#' @param add_label logical. Should area labels be plotted? If TRUE and the
#'   object has `label`, `X`, and `Y` columns, labels will be placed at the
#'   specified coordinates. Default is TRUE.
#' @param main character. Optional title for the plot. Default is NULL
#'   (no title).
#'
#' @examples
#' \dontrun{
#' plot(pmfc_major_4b)
#' plot(pmfc_major_4b, bc = TRUE, eez = TRUE)
#' }
#'
#' @importFrom ggplot2 ggplot theme_bw theme geom_sf labs xlab ylab element_blank
#' @importFrom sf st_bbox
#'
#' @export
plot.pacea_area <- function(x,
                            bc = TRUE,
                            eez = FALSE,
                            area_outline_col = "black",
                            area_outline_linewidth = 1,
                            restrict_plot = FALSE,
                            buffer_proportion = 0.2,
                            x_axis_labels = NULL,
                            y_axis_labels = NULL,
                            add_label = TRUE,
                            main = NULL,
                            ...){

  stopifnot("'x' must be a 'pacea_area' object" = inherits(x, "pacea_area"))

  # Get spatial bounds for restrict_plot functionality
  if(restrict_plot){
    area_bbox <- sf::st_bbox(x)
    xmin <- as.numeric(area_bbox["xmin"])
    xmax <- as.numeric(area_bbox["xmax"])
    ymin <- as.numeric(area_bbox["ymin"])
    ymax <- as.numeric(area_bbox["ymax"])

    # Add buffer in each direction
    x_width <- xmax - xmin
    y_height <- ymax - ymin
    data_coords <- c(xmin = xmin - buffer_proportion * x_width,
                     xmax = xmax + buffer_proportion * x_width,
                     ymin = ymin - buffer_proportion * y_height,
                     ymax = ymax + buffer_proportion * y_height)
  }

  # Create base plot
  tplot <- ggplot() + theme_bw() +
    theme(strip.background = element_blank())

  # Add EEZ and BC layers
  if(eez == TRUE){
    tplot <- tplot +
      geom_sf(data = bc_eez, fill = NA, lty = "dotted")
  }
  if(bc == TRUE){
    tplot <- tplot +
      geom_sf(data = bc_coast, fill = "darkgrey")
  }

  # Add the area polygon as the main feature
  tplot <- tplot +
    geom_sf(data = x,
            fill = NA,
            colour = area_outline_col,
            linewidth = area_outline_linewidth) +
    labs(title = main) + xlab(NULL) + ylab(NULL)

  # Add labels if requested and available
  if(add_label && "label" %in% colnames(x)){
    label_data <- data.frame(X = x$X,
                             Y = x$Y,
                             label = x$label)
    tplot <- tplot +
      ggplot2::geom_text(data = label_data,
                         ggplot2::aes(x = X,
                                      y = Y,
                                      label = label),
                         inherit.aes = FALSE)
  }

  # Apply coordinate limits if restrict_plot is TRUE
  if(restrict_plot){
    tplot <- tplot +
      ggplot2::coord_sf(xlim = c(data_coords["xmin"], data_coords["xmax"]),
                        ylim = c(data_coords["ymin"], data_coords["ymax"]),
                        expand = FALSE)

    if(is.null(x_axis_labels)) {
      tplot <- tplot +
        ggplot2::scale_x_continuous(guide = ggplot2::guide_axis(check.overlap = TRUE))
    } else {
      tplot <- tplot +
        ggplot2::scale_x_continuous(breaks = x_axis_labels,
                                    labels = paste0(abs(x_axis_labels), "°W"))
    }

    if(!is.null(y_axis_labels)){
      tplot <- tplot +
        ggplot2::scale_y_continuous(breaks = y_axis_labels,
                                    labels = paste0(y_axis_labels, "°N"))
    }
  }

  tplot
}
