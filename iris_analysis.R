# Iris Data Analysis Assignment
# Gayathri Gattu
# Dataset: iris | Group: Species
# Numeric variables: Sepal.Length and Sepal.Width
# Run this script with: Rscript iris_analysis.R
# It prints results and generates iris_analysis_output.pdf in the working directory.
# No external R packages are required.

data("iris", package = "datasets")

# STEP 1: Describe the data.
# iris has 150 observations, four numeric measurements and one factor (Species).
description <- capture.output({
  cat("Structure of the data\n")
  str(iris)
  cat("\nSummary of the data\n")
  print(summary(iris))
  cat("\nFirst six records\n")
  print(head(iris, 6))
})
cat(paste(description, collapse = "\n"), "\n\n")

# STEP 5: Calculate summary statistics and descending group medians.
# The sample standard deviation is calculated with sd().
statistics <- c(
  Mean = mean(iris$Sepal.Length),
  Median = median(iris$Sepal.Length),
  Minimum = min(iris$Sepal.Length),
  Maximum = max(iris$Sepal.Length),
  "Standard deviation" = sd(iris$Sepal.Length)
)
median_by_species <- aggregate(Sepal.Length ~ Species, data = iris,
                               FUN = median)
median_by_species_desc <- median_by_species[
  order(median_by_species$Sepal.Length, decreasing = TRUE), ]
rownames(median_by_species_desc) <- NULL

# Conclusions: Virginica has the highest median sepal length, followed by
# versicolor and setosa. The boxplot depicts differences in group medians.
# The histogram displays the overall distribution, with a density curve
# showing its shape. The scatterplot indicates that species differ in their
# combinations of sepal length and width, with some overlap.
results <- capture.output({
  cat("Overall Sepal.Length statistics (cm)\n")
  print(data.frame(Statistic = names(statistics), Value = unname(statistics)),
        row.names = FALSE)
  cat("\nMedian Sepal.Length by species (descending, cm)\n")
  print(median_by_species_desc, row.names = FALSE)
  cat("\nInterpretation\n")
  cat("Virginica has the highest median sepal length,\n",
      "followed by versicolor and setosa.\n",
      "The histogram shows the distribution across all species.\n",
      "The scatterplot shows species patterns and overlap.\n",
      sep = "")
})
cat(paste(results, collapse = "\n"), "\n")

# Set a consistent, distinguishable species palette.
species_palette <- c(setosa = "#0072B2", versicolor = "#009E73",
                     virginica = "#D55E00")
species_colors <- unname(species_palette[as.character(iris$Species)])

# Helper: write console output to a PDF page using base R graphics.
text_page <- function(title, content, cex = 0.82) {
  par(mar = c(1, 1, 1, 1), family = "sans")
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  text(0.03, 0.96, title, adj = c(0, 1), font = 2, cex = 1.35)
  content <- gsub("\t", "    ", content, fixed = TRUE)
  spacing <- min(0.045, 0.82 / max(1, length(content) - 1))
  text(rep(0.03, length(content)),
       0.90 - (seq_along(content) - 1) * spacing,
       content, adj = c(0, 1), family = "mono", cex = cex)
}

# Write an actual PDF directly from the same R code, not screenshots.
write_report <- function() {
  pdf("iris_analysis_output.pdf", width = 11, height = 8.5,
      title = "Iris Data Analysis - Gayathri Gattu", onefile = TRUE)
  on.exit(dev.off(), add = TRUE)
  text_page("Step 1: Describe the data", description, cex = 0.90)

  # STEP 2: Notched, colored box-and-whisker plot.
  # Notches provide an approximate visual comparison of group medians;
  # the plot alone does not establish a formal statistical test.
  par(mar = c(5.5, 4.5, 4, 2), family = "sans")
  boxplot(Sepal.Length ~ Species, data = iris,
          main = "Gayathri Gattu", notch = TRUE,
          col = unname(species_palette[levels(iris$Species)]),
          xlab = "Species", ylab = "Sepal length (cm)")
  mtext("Notched boxplots compare sepal length across the three species.",
        side = 1, line = 4.2, cex = 0.85)

  # STEP 3: Histogram with 10 manually specified equal-width bins.
  # Decoration: sky-blue bars, white borders, a red density line,
  # and a dashed vertical median reference line.
  h <- hist(iris$Sepal.Length, breaks = seq(4, 8, length.out = 11),
            plot = FALSE)
  den <- density(iris$Sepal.Length)
  plot(h, freq = FALSE, main = "Histogram of Sepal Length",
       xlab = "Sepal length (cm)", ylab = "Density",
       col = "skyblue", border = "white",
       ylim = c(0, max(h$density, den$y) * 1.12),
       xlim = range(h$breaks, den$x))
  lines(den, col = "#C62828", lwd = 3)
  abline(v = median(iris$Sepal.Length), col = "#333333", lty = 2, lwd = 2)
  legend("topright", legend = c("Density curve", "Median"),
         col = c("#C62828", "#333333"), lty = c(1, 2), lwd = c(3, 2),
         bty = "n")
  mtext("Decoration: colored bars, white borders, density line and median reference.",
        side = 1, line = 4.2, cex = 0.85)

  # STEP 4: Scatterplot with one color per species and solid circles.
  # Decoration: background grid, consistent colors, and a labeled legend.
  plot(iris$Sepal.Length, iris$Sepal.Width, type = "n",
       main = "Sepal Length vs. Sepal Width",
       xlab = "Sepal length (cm)", ylab = "Sepal width (cm)")
  grid(col = "gray88", lty = 1)
  points(iris$Sepal.Length, iris$Sepal.Width,
         col = species_colors, pch = 16, cex = 1.1)
  legend("topright", legend = levels(iris$Species),
         col = unname(species_palette[levels(iris$Species)]),
         pch = 16, title = "Species", bg = "white")
  mtext("Decoration: species-specific colors, solid circles, grid and legend.",
        side = 1, line = 4.2, cex = 0.85)

  # STEP 5: Present the computed statistics and conclusions.
  text_page("Step 5: Summary statistics and conclusions", results, cex = 1.0)
}
write_report()
