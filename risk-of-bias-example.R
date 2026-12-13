# Fictional estimates in recorded birds per site, with equal weight.
studies <- c(A = 30, B = -10, C = 10, D = 10)

included_studies <- list(
  "All four studies" = c("A", "B", "C", "D"),
  "Exclude both A and B" = c("C", "D"),
  "Exclude A only" = c("B", "C", "D"),
  "Exclude B only" = c("A", "C", "D")
)

sensitivity <- data.frame(
  analysis = names(included_studies),
  estimate = vapply(included_studies, function(ids) mean(studies[ids]), numeric(1)),
  row.names = NULL
)

plot_sensitivity <- function(results = sensitivity) {
  old_par <- par(mar = c(4.4, 12, 1, 1))
  on.exit(par(old_par))

  positions <- rev(seq_len(nrow(results)))
  full_mean <- results$estimate[1]
  limits <- range(0, results$estimate)
  padding <- max(diff(limits) * 0.15, 1)

  plot(
    results$estimate, positions,
    type = "n", yaxt = "n", ylab = "", bty = "n", las = 1,
    xlim = limits + c(-padding, padding),
    ylim = range(positions) + c(-0.5, 0.5),
    xlab = "Mean difference in recorded birds per site"
  )
  axis(2, at = positions, labels = results$analysis, las = 1, tick = FALSE)
  abline(v = full_mean, lty = 2, col = "grey45")
  points(results$estimate, positions, pch = 19, col = "#176C69", cex = 1.25)
  text(
    results$estimate, positions,
    labels = sprintf("%+.1f", results$estimate),
    pos = 3, offset = 0.55, cex = 0.9
  )
}

# Running Rscript directly prints the estimates and saves the plot.
# Quarto sources this file and calls the plotting function in a figure chunk.
if (sys.nframe() == 0L) {
  print(sensitivity, row.names = FALSE, digits = 3)
  png("risk-of-bias-sensitivity.png", width = 1440, height = 660, res = 180)
  plot_sensitivity()
  invisible(dev.off())
}
