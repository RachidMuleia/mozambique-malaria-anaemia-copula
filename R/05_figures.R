# Figure 1, the four age smooths, and Figure 2, the probability and tau maps.
#
# Figure 2 is not drawn from the enumeration-area model. A cluster intercept
# cannot be evaluated at a location that was not a sampled cluster. The map
# model keeps the same marginal covariates and the same logit-logit Frank
# copula, drops the cluster effect, and lets the Frank parameter vary with
# longitude and latitude through a thin-plate spline. Categorical covariates
# are held at the first observed value, except fever, mosquito-net ownership,
# stunting, and underweight, which are held at the values used to draw the
# published figure. The two ages are held at their sample means.

write_smooth_figure <- function(fitted, output_dir) {
  curves <- list(
    malaria_age = smooth_curve(fitted$model, equation = 1, index = 1),
    malaria_mother = smooth_curve(fitted$model, equation = 1, index = 2),
    anaemia_age = smooth_curve(fitted$model, equation = 2, index = 1),
    anaemia_mother = smooth_curve(fitted$model, equation = 2, index = 2)
  )
  if (max(curves$malaria_age$x, na.rm = TRUE) > 80) {
    stop("The first smooth on the malaria margin does not look like child's age.")
  }

  theme_smooth <- ggplot2::theme_bw(base_size = 14) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(face = "bold", size = 13, colour = "black"),
      axis.text = ggplot2::element_text(size = 12, colour = "black"),
      axis.line = ggplot2::element_line(colour = "black", linewidth = 0.6),
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.5),
      panel.grid.major = ggplot2::element_line(colour = "grey90", linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.8),
      plot.margin = ggplot2::margin(6, 8, 6, 6)
    )

  panel <- function(curve, x_label, y_label, tag) {
    ggplot2::ggplot(curve, ggplot2::aes(x = x, y = fit)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = lower, ymax = upper),
        fill = "grey70", alpha = 0.35, colour = NA
      ) +
      ggplot2::geom_line(colour = "#000000", linewidth = 1.1) +
      ggplot2::annotate(
        "text",
        x = min(curve$x, na.rm = TRUE), y = 2.2,
        label = tag, size = 5, fontface = "bold", hjust = 0
      ) +
      ggplot2::labs(x = x_label, y = y_label) +
      ggplot2::coord_cartesian(ylim = c(-4, 2.5), expand = TRUE) +
      theme_smooth
  }

  figure <- (
    panel(curves$malaria_age, "Child's age (months)", "Effect on malaria", "(a)") |
      panel(curves$anaemia_age, "Child's age (months)", "Effect on anaemia", "(b)")
  ) / (
    panel(curves$malaria_mother, "Mother's age (years)", "Effect on malaria", "(c)") |
      panel(curves$anaemia_mother, "Mother's age (years)", "Effect on anaemia", "(d)")
  )

  ggplot2::ggsave(
    file.path(output_dir, "figure_smooth_effects.jpg"),
    figure, width = 8.5, height = 8, dpi = 600
  )
  ggplot2::ggsave(
    file.path(output_dir, "figure_smooth_effects.pdf"),
    figure, width = 8.5, height = 8
  )
  message("Wrote figure_smooth_effects")
  invisible(figure)
}

smooth_curve <- function(fit, equation, index) {
  drawn <- plot(fit, eq = equation, plot = FALSE)
  piece <- drawn[[index]]
  data.frame(
    x = piece$x,
    fit = piece$fit,
    se = piece$se,
    lower = piece$fit - 1.96 * piece$se,
    upper = piece$fit + 1.96 * piece$se
  )
}

write_probability_maps <- function(fitted, output_dir, boundary_path, grid_n) {
  message("Fitting the Frank map model (no cluster effect, spatial dependence)")
  map_fit <- gjrm(
    list(fitted$eq_malaria_map, fitted$eq_anaemia_map, ~ s(LONGNUM, LATNUM)),
    margins = c("logit", "logit"),
    copula = "F",
    model = "B",
    data = fitted$data,
    weights = fitted$data$WEIGHTS
  )

  boundary <- read_boundary(boundary_path)
  if (is.na(sf::st_crs(boundary))) {
    sf::st_crs(boundary) <- 4326
  }
  grid <- prediction_grid(boundary, fitted$data, grid_n)
  message("Predicting ", nrow(grid), " grid cells")

  joint <- predict_joint(map_fit, grid)
  grid$pred_joint <- joint$pred_joint
  grid$theta <- joint$theta
  grid$tau <- joint$tau
  if (isTRUE(max(grid$pred_joint, na.rm = TRUE) > 1.5)) {
    grid$pred_joint <- grid$pred_joint / 100
  }
  grid$prob_malaria <- as.numeric(predict(map_fit, type = "response", newdata = grid, eq = 1))
  grid$prob_anemia <- as.numeric(predict(map_fit, type = "response", newdata = grid, eq = 2))

  outline <- sf::st_cast(boundary, "MULTILINESTRING")
  theme_map <- ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      axis.line = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.6),
      legend.position = "right",
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
  one_map <- function(fill, tag) {
    ggplot2::ggplot(grid) +
      ggplot2::geom_tile(ggplot2::aes(x = LONGNUM, y = LATNUM, fill = .data[[fill]])) +
      ggplot2::geom_sf(data = outline, colour = "grey20", linewidth = 0.25, inherit.aes = FALSE) +
      ggplot2::coord_sf(lims_method = "geometry_bbox") +
      ggplot2::scale_fill_gradientn("", colours = terrain.colors(5)) +
      ggplot2::annotate("text", x = 32, y = -11.5, label = tag, size = 5, fontface = "bold") +
      theme_map
  }
  figure <- (
    one_map("prob_malaria", "(a)") | one_map("prob_anemia", "(b)")
  ) / (
    one_map("pred_joint", "(c)") | one_map("tau", "(d)")
  )
  ggplot2::ggsave(
    file.path(output_dir, "figure_probability_maps.jpg"),
    figure, width = 9, height = 8.5, dpi = 600
  )
  ggplot2::ggsave(
    file.path(output_dir, "figure_probability_maps.pdf"),
    figure, width = 9, height = 8.5
  )
  message("Wrote figure_probability_maps")
  invisible(figure)
}

read_boundary <- function(path) {
  if (!is.null(path) && nzchar(path) && file.exists(path)) {
    return(sf::st_read(path, quiet = TRUE))
  }
  message("Boundary shapefile not found. Downloading the Natural Earth 1:50m outline.")
  zip_path <- tempfile(fileext = ".zip")
  utils::download.file(
    "https://naciscdn.org/naturalearth/50m/cultural/ne_50m_admin_0_countries.zip",
    zip_path,
    mode = "wb",
    quiet = TRUE
  )
  utils::unzip(zip_path, exdir = tempdir())
  world <- sf::st_read(file.path(tempdir(), "ne_50m_admin_0_countries.shp"), quiet = TRUE)
  mozambique <- world[world$ADMIN == "Mozambique", ]
  if (nrow(mozambique) != 1) {
    stop("Mozambique was not found in the Natural Earth file.")
  }
  mozambique
}

prediction_grid <- function(boundary, data, grid_n) {
  cells <- sf::st_make_grid(boundary, n = grid_n)
  inside <- lengths(sf::st_intersects(cells, boundary)) > 0
  coordinates <- as.data.frame(sf::st_coordinates(cells[inside])[, c("X", "Y")])
  names(coordinates) <- c("LONGNUM", "LATNUM")

  first_observed <- function(x) x[!is.na(x)][1]
  fixed <- c(
    had_fever = "1_YES",
    has_mosquito_net = "1_YES",
    stunted = "Not Stunted",
    underweight = "Not Underweight"
  )
  for (variable in names(data)) {
    if (variable %in% c("LONGNUM", "LATNUM", "malaria_response", "anemia_response", "WEIGHTS", "V001", "V022", "V001_f")) {
      next
    }
    if (variable %in% names(fixed)) {
      coordinates[[variable]] <- unname(fixed[variable])
    } else if (variable %in% c("AGE_CHILD", "MOTHERS_AGE")) {
      coordinates[[variable]] <- mean(data[[variable]], na.rm = TRUE)
    } else {
      coordinates[[variable]] <- first_observed(data[[variable]])
    }
    if (is.factor(data[[variable]])) {
      coordinates[[variable]] <- factor(
        as.character(coordinates[[variable]]),
        levels = levels(data[[variable]])
      )
    }
  }
  coordinates
}

predict_joint <- function(fit, newdata, chunk_size = 250) {
  n <- nrow(newdata)
  out <- data.frame(pred_joint = rep(NA_real_, n), theta = NA_real_, tau = NA_real_)
  for (start in seq(1, n, by = chunk_size)) {
    end <- min(start + chunk_size - 1, n)
    rows <- newdata[start:end, , drop = FALSE]
    estimated <- tryCatch(
      copula.prob(fit, y1 = 1, y2 = 1, newdata = rows, theta = TRUE, tau = TRUE),
      error = function(e) NULL
    )
    if (is.null(estimated)) {
      for (i in start:end) {
        one <- tryCatch(
          copula.prob(
            fit, y1 = 1, y2 = 1,
            newdata = newdata[i, , drop = FALSE],
            theta = TRUE, tau = TRUE
          ),
          error = function(e) NULL
        )
        if (!is.null(one)) {
          out[i, ] <- as.numeric(one[1, 1:3])
        }
      }
    } else {
      out$pred_joint[start:end] <- as.numeric(estimated[, 1])
      out$theta[start:end] <- as.numeric(estimated[, 2])
      out$tau[start:end] <- as.numeric(estimated[, 3])
    }
    message("  cells ", end, " of ", n)
  }
  out
}
