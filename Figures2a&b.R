####Figures 2a&b
coord_cartesian(clip = "on")

# Function to extract and print key meta-regression stats on Year
print_meta_summary <- function(model, label, data) {

  cat("\nModel:", label, "\n")

  ggplot(data, aes(x = DateParsed, y = g, size = weights)) +
    geom_point(alpha = 1, color = "steelblue", fill = "lightblue", shape = 21) +
    geom_text_repel(
      aes(label = AU),
      size = 5,
      fontface = "bold",
      color = "gray20",
      max.overlaps = Inf,
      box.padding = 0.5,
      force = 2,
      segment.color = "grey50"
    ) +
    geom_smooth(method = "lm", se = FALSE, color = "darkred", linetype = "dashed") +
    scale_size_continuous(range = c(3, 10), guide = "none") +
    scale_x_date(date_labels = "%b %Y", date_breaks = "6 months") +
    labs(x = "Date of Collection", y = "Effect Size (g)") +
    theme_minimal(base_size = 14) +
    coord_cartesian(clip = "on") +
    theme(plot.margin = margin(10, 10, 10, 10))
  
}

additiveModelPrint <- function(data) {
  # Count and print number of observations
  k <- nrow(data)
  message("Number of observations (k): ", k)
  
  # Count and print number of unique publications
  if ("NN" %in% names(data)) {
    NN_count <- length(unique(data$NN))
    message("Number of unique publications (NN): ", NN_count)
  } else {
    warning("Column 'NN' not found in the dataset.")
  }
  
  # Ensure DateParsed is a Date
  if (!inherits(data$DateParsed, "Date")) {
    data$DateParsed <- as.Date(data$DateParsed)
  }
  
  # Dynamic x-axis limits: add one month before and after
  x_min <- min(data$DateParsed, na.rm = TRUE) - 120   # subtract ~2 months
  x_max <- max(data$DateParsed, na.rm = TRUE) + 120   # add ~2 months
  
  ggplot(data, aes(x = DateParsed, y = g, color = DVShort)) +
    geom_point(size = 4, alpha = 0.7) +
    geom_text_repel(
      aes(label = AU),
      size = 3.5,
      fontface = "bold",
      max.overlaps = Inf,
      box.padding = 0.5,
      force = 2,
      segment.color = "grey50"
    ) +
    geom_smooth(
      method = "gam",
      formula = y ~ s(x, k = 4, bs = "cs"),
      se = TRUE,
      size = 1.2,
      color = "#2C3E50",
      fill = "#BDC3C7"
    ) +
    scale_x_date(
      limits = c(x_min, x_max),
      date_labels = "%b %Y",
      date_breaks = "6 months",
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      breaks = seq(-0.8, 0.8, by = 0.2),
      limits = c(-0.8, 0.8)
    ) +
    labs(
      x = "Date of Collection",
      y = "Effect Size (g)",
      color = "DV Measure"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid.major.x = element_line(color = "gray80"),
      panel.grid.major.y = element_line(color = "gray80"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "right"
    )
}

# Fit models
#Three-Level Meta-Analysis  per https://doing-meta.guide/multilevel-ma#multilevel-R
textYear <- rma.mv(yi = g, 
                     V = v, 
                     slab = AU,
                     data = metaGG[metaGG$GAIModelMerged != "Visual",],
                     random = ~ 1 | AU/index,  
                     method = "ML" ,
                     mods = ~ FractionalYear ,
                     control = list(optimizer = "optim"))

# display summaries
print_meta_summary(textYear, "Textual Misinformation", data = metaGG[metaGG$GAIModelMerged != "Visual",])
summary(textYear)

additiveModelPrint(metaGG[metaGG$GAIModelMerged != "Visual",])

#explain heterogeneity
i2 <- var.comp(textYear)
plot(i2)
summary(i2)

visYear <- rma.mv(yi = g, 
                  V = v, 
                  slab = AU,
                  data = metaGG[metaGG$GAIModelMerged == "Visual",],
                  random = ~ 1 | AU/index,  
                  method = "ML" ,
                  mods = ~ FractionalYear,
                  control = list(optimizer = "optim"))

print_meta_summary(visYear, "Visual Misinformation", data = metaGG[metaGG$GAIModelMerged == "Visual",])

summary(visYear)

additiveModelPrint(metaGG[metaGG$GAIModelMerged == "Visual",])

#explain heterogeneity
i2 <- var.comp(visYear)
plot(i2)
summary(i2)