
# ============================================================
# Part Two - Final two-panel figure
# ============================================================

# 1. Run Panel A and Panel B scripts
# Make sure the working directory is the project root.

source("code/part2_panelA.R")
source("code/part2_panelB.R")


# 2. Create the final two-panel PDF

dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

pdf(
  "results/part2_final_figure.pdf",
  width = 12,
  height = 6
)

par(
  mfrow = c(1, 2),
  oma = c(0, 0, 1, 0)
)

# Panel A
plot_panelA()

# Panel B
plot_panelB()

# Add panel labels
mtext(
  "A",
  side = 3,
  outer = TRUE,
  adj = 0,
  line = 0,
  font = 2,
  cex = 1.2
)

mtext(
  "B",
  side = 3,
  outer = TRUE,
  adj = 0.51,
  line = 0,
  font = 2,
  cex = 1.2
)

dev.off()

cat("Final two-panel figure saved successfully!\n")
