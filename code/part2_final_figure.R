# Part Two - Final two-panel figure
# Run from the Simulation project root.

# Panel A: neutral community time series
source("code/part2_neutral_model.R")

# Preserve Panel A results before Panel B overwrites result_max/result_min
panelA_max <- result_max
panelA_min <- result_min
panelA_generations <- 0:T

# Panel B: equilibrium octave distributions
source("code/part2_panelB.R")

# Create final combined figure
dir.create("results", showWarnings = FALSE)

pdf("results/part2_final_figure.pdf", width = 12, height = 6)

par(mfrow = c(1, 2), oma = c(0, 0, 1, 0))

# Panel A
par(mar = c(5, 5, 3.5, 1.5), las = 1)

plot(
  panelA_generations,
  panelA_max$richness,
  type = "l",
  col = "#D94835",
  lwd = 2,
  ylim = c(0, J),
  xlim = c(0, T),
  xlab = "Generations",
  ylab = "Species richness",
  main = "Species richness over time"
)

lines(
  panelA_generations,
  panelA_min$richness,
  col = "#2463B5",
  lwd = 2
)

legend(
  "topright",
  legend = c("Maximum initial richness", "Minimum initial richness"),
  col = c("#D94835", "#2463B5"),
  lwd = 2,
  bty = "n"
)

# Panel B
plot_panelB()

# Panel labels
mtext("A", side = 3, outer = TRUE, adj = 0, line = 0, font = 2)
mtext("B", side = 3, outer = TRUE, adj = 0.51, line = 0, font = 2)

dev.off()

cat("Part 2 final figure saved: results/part2_final_figure.pdf\n")
