# Part 3: Integrated analysis
# Reads the merged simulation CSV files and produces:
# 1. results/part3_analysis_summary.txt
# 2. results/part3_final_figure.pdf

dir.create("results", showWarnings = FALSE)

summary_file <- "results/part3_all_summary.csv"
timeseries_file <- "results/part3_all_timeseries.csv"

if (!file.exists(summary_file) || !file.exists(timeseries_file)) {
  stop("Required CSV files were not found in results/.")
}

dat <- read.csv(summary_file)
ts <- read.csv(timeseries_file)

required_summary <- c(
  "condition", "target_remaining", "loss_type", "replicate",
  "seed", "final_richness", "final_occupied_cells",
  "final_suitable_habitat", "initial_species_remaining",
  "initial_species_extinct", "initial_species_extinction_fraction"
)

required_timeseries <- c(
  "generation", "condition", "replicate", "species_richness",
  "initial_species_extinction_fraction"
)

if (!all(required_summary %in% names(dat))) {
  stop("The summary CSV is missing required columns.")
}
if (!all(required_timeseries %in% names(ts))) {
  stop("The timeseries CSV is missing required columns.")
}

# Set a consistent order for conditions.
condition_order <- c(
  "Control", "75_Gradual", "75_Abrupt",
  "50_Gradual", "50_Abrupt",
  "25_Gradual", "25_Abrupt"
)

dat$condition <- factor(dat$condition, levels = condition_order)
ts$condition <- factor(ts$condition, levels = condition_order)

# Helper function for mean and standard error.
mean_se <- function(x) {
  c(mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    se = sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))))
}

# Descriptive statistics.
descriptive <- do.call(rbind, lapply(
  split(dat, dat$condition),
  function(d) {
    r <- mean_se(d$final_richness)
    e <- mean_se(d$initial_species_extinction_fraction)
    data.frame(
      condition = as.character(d$condition[1]),
      n = nrow(d),
      mean_final_richness = r["mean"],
      sd_final_richness = r["sd"],
      mean_extinction_fraction = e["mean"],
      sd_extinction_fraction = e["sd"],
      mean_initial_species_remaining =
        mean(d$initial_species_remaining, na.rm = TRUE)
    )
  }
))
rownames(descriptive) <- NULL

# Paired comparisons against Control.
control <- dat[dat$condition == "Control", ]

paired_test <- function(treatment, control, variable) {
  treatment <- treatment[order(treatment$replicate), ]
  control <- control[order(control$replicate), ]

  common <- intersect(treatment$replicate, control$replicate)
  x <- treatment[match(common, treatment$replicate), variable]
  y <- control[match(common, control$replicate), variable]

  test <- t.test(x, y, paired = TRUE)

  data.frame(
    condition = as.character(treatment$condition[1]),
    outcome = variable,
    mean_difference_treatment_minus_control = mean(x - y),
    p_value = test$p.value
  )
}

treatment_conditions <- setdiff(condition_order, "Control")

control_comparisons <- do.call(rbind, lapply(
  treatment_conditions,
  function(condition) {
    treatment <- dat[dat$condition == condition, ]
    rbind(
      paired_test(treatment, control, "final_richness"),
      paired_test(
        treatment, control,
        "initial_species_extinction_fraction"
      )
    )
  }
))

control_comparisons$adjusted_p_BH <- ave(
  control_comparisons$p_value,
  control_comparisons$outcome,
  FUN = function(x) p.adjust(x, method = "BH")
)

# Paired abrupt-versus-gradual comparisons at each habitat extent.
rate_comparisons <- do.call(rbind, lapply(
  c(0.75, 0.50, 0.25),
  function(extent_value) {
    gradual <- dat[
      dat$target_remaining == extent_value &
        dat$loss_type == "gradual", ]
    abrupt <- dat[
      dat$target_remaining == extent_value &
        dat$loss_type == "abrupt", ]

    gradual <- gradual[order(gradual$replicate), ]
    abrupt <- abrupt[order(abrupt$replicate), ]

    common <- intersect(gradual$replicate, abrupt$replicate)
    g <- gradual[match(common, gradual$replicate), ]
    a <- abrupt[match(common, abrupt$replicate), ]

    outcomes <- c(
      "final_richness",
      "initial_species_extinction_fraction"
    )

    do.call(rbind, lapply(outcomes, function(variable) {
      test <- t.test(a[[variable]], g[[variable]], paired = TRUE)
      data.frame(
        target_remaining = extent_value,
        outcome = variable,
        mean_difference_abrupt_minus_gradual =
          mean(a[[variable]] - g[[variable]]),
        p_value = test$p.value
      )
    }))
  }
))

rate_comparisons$adjusted_p_BH <- ave(
  rate_comparisons$p_value,
  rate_comparisons$outcome,
  FUN = function(x) p.adjust(x, method = "BH")
)

# Factorial ANOVA for habitat-loss treatments.
# Control is excluded because it has no loss extent or loss type.
treat <- dat[dat$loss_type %in% c("gradual", "abrupt"), ]
treat$extent <- factor(
  treat$target_remaining,
  levels = c(0.25, 0.50, 0.75),
  labels = c("25% remaining", "50% remaining", "75% remaining")
)
treat$loss_type <- factor(treat$loss_type)
treat$replicate <- factor(treat$replicate)

model_richness <- aov(
  final_richness ~ extent * loss_type + replicate,
  data = treat
)

model_extinction <- aov(
  initial_species_extinction_fraction ~ extent * loss_type + replicate,
  data = treat
)

# Time-series means and standard errors.
timeseries_summary <- aggregate(
  cbind(species_richness, initial_species_extinction_fraction) ~
    generation + condition,
  data = ts,
  FUN = function(x) mean(x, na.rm = TRUE)
)

timeseries_se <- aggregate(
  cbind(species_richness, initial_species_extinction_fraction) ~
    generation + condition,
  data = ts,
  FUN = function(x) sd(x, na.rm = TRUE) /
    sqrt(sum(!is.na(x)))
)

names(timeseries_se)[3:4] <- c(
  "richness_se", "extinction_se"
)

timeseries_summary <- merge(
  timeseries_summary,
  timeseries_se,
  by = c("generation", "condition")
)

# Selected time points for concise reporting.
selected_generations <- c(0, 50, 100, 150, 200)
selected_times <- timeseries_summary[
  timeseries_summary$generation %in% selected_generations, ]

# Write all statistical analyses into one text file.
out <- file("results/part3_analysis_summary.txt", open = "wt")

sink(out)
cat("PART 3: INTEGRATED ANALYSIS SUMMARY\n")
cat("===================================\n\n")

cat("DATA CHECK\n")
cat("----------\n")
cat("Number of simulations:", nrow(dat), "\n")
cat("Number of time-series records:", nrow(ts), "\n")
cat("Replicates per condition:\n")
print(table(dat$condition))
cat("\n")

cat("DESCRIPTIVE STATISTICS\n")
cat("----------------------\n")
print(descriptive, row.names = FALSE, digits = 4)
cat("\n")

cat("PAIRED COMPARISONS: EACH TREATMENT AGAINST CONTROL\n")
cat("--------------------------------------------------\n")
cat("Positive differences indicate a higher treatment value than Control.\n")
print(control_comparisons, row.names = FALSE, digits = 5)
cat("\n")

cat("PAIRED COMPARISONS: ABRUPT VERSUS GRADUAL LOSS\n")
cat("----------------------------------------------\n")
cat("Positive differences indicate a higher Abrupt value than Gradual.\n")
print(rate_comparisons, row.names = FALSE, digits = 5)
cat("\n")

cat("FACTORIAL ANOVA: FINAL SPECIES RICHNESS\n")
cat("---------------------------------------\n")
print(summary(model_richness))
cat("\n")

cat("FACTORIAL ANOVA: INITIAL-SPECIES EXTINCTION FRACTION\n")
cat("----------------------------------------------------\n")
print(summary(model_extinction))
cat("\n")

cat("LINEAR MODEL DETAILS: FINAL SPECIES RICHNESS\n")
cat("--------------------------------------------\n")
print(summary(model_richness))
cat("\n")

cat("LINEAR MODEL DETAILS: INITIAL-SPECIES EXTINCTION FRACTION\n")
cat("---------------------------------------------------------\n")
print(summary(model_extinction))
cat("\n")

cat("TIME-SERIES MEANS AT SELECTED GENERATIONS\n")
cat("-----------------------------------------\n")
print(selected_times, row.names = FALSE, digits = 4)
cat("\n")

cat("NOTES ON INTERPRETATION\n")
cat("-----------------------\n")
cat("- Final species richness includes species introduced by speciation.\n")
cat("- Initial-species extinction fraction measures the loss of species\n")
cat("  present at the beginning of the simulation.\n")
cat("- These two outcomes describe different aspects of community change.\n")
cat("- Paired tests use replicate number to match simulations across\n")
cat("  conditions. P-values are adjusted using the Benjamini-Hochberg method.\n")
cat("- ANOVA excludes Control and tests habitat extent, loss type,\n")
cat("  their interaction, and replicate as a blocking factor.\n")

sink()
close(out)

# Produce a four-panel figure.
condition_colours <- hcl.colors(length(condition_order), "Dark 3")
names(condition_colours) <- condition_order

pdf(
  "results/part3_final_figure.pdf",
  width = 12,
  height = 8
)

par(mfrow = c(2, 2), mar = c(5, 4, 3, 1), oma = c(0, 0, 2, 0))

# Panel A: species richness through time.
plot(
  NA,
  xlim = range(ts$generation),
  ylim = range(ts$species_richness, na.rm = TRUE),
  xlab = "Generation",
  ylab = "Mean species richness",
  main = "A. Species richness through time"
)

for (condition in condition_order) {
  d <- timeseries_summary[
    timeseries_summary$condition == condition, ]
  d <- d[order(d$generation), ]
  lines(
    d$generation,
    d$species_richness,
    col = condition_colours[condition],
    lwd = 1.8
  )
}

abline(v = c(50, 100), lty = 3, col = "grey50")
legend(
  "topright",
  legend = condition_order,
  col = condition_colours[condition_order],
  lty = 1,
  lwd = 1.8,
  cex = 0.68,
  bty = "n"
)

# Panel B: extinction of initially present species through time.
plot(
  NA,
  xlim = range(ts$generation),
  ylim = c(0, 1),
  xlab = "Generation",
  ylab = "Mean extinction fraction",
  main = "B. Extinction of initial species"
)

for (condition in condition_order) {
  d <- timeseries_summary[
    timeseries_summary$condition == condition, ]
  d <- d[order(d$generation), ]
  lines(
    d$generation,
    d$initial_species_extinction_fraction,
    col = condition_colours[condition],
    lwd = 1.8
  )
}

abline(v = c(50, 100), lty = 3, col = "grey50")

# Panel C: final species richness.
final_order <- condition_order
final_means <- descriptive$mean_final_richness[
  match(final_order, descriptive$condition)
]
final_sds <- descriptive$sd_final_richness[
  match(final_order, descriptive$condition)
]
final_n <- descriptive$n[
  match(final_order, descriptive$condition)
]
final_se <- final_sds / sqrt(final_n)

pos <- seq_along(final_order)
plot(
  pos,
  final_means,
  ylim = c(0, max(final_means + final_se) * 1.2),
  xaxt = "n",
  xlab = "",
  ylab = "Final species richness",
  main = "C. Final species richness",
  pch = 19,
  col = condition_colours[final_order]
)
axis(1, at = pos, labels = final_order, las = 2, cex.axis = 0.75)
arrows(
  pos, final_means - final_se,
  pos, final_means + final_se,
  angle = 90, code = 3, length = 0.05
)

# Panel D: extinction fraction of initially present species.
ext_means <- descriptive$mean_extinction_fraction[
  match(final_order, descriptive$condition)
]
ext_sds <- descriptive$sd_extinction_fraction[
  match(final_order, descriptive$condition)
]
ext_se <- ext_sds / sqrt(final_n)

plot(
  pos,
  ext_means,
  ylim = c(0, 1),
  xaxt = "n",
  xlab = "",
  ylab = "Extinction fraction",
  main = "D. Initial-species extinction",
  pch = 19,
  col = condition_colours[final_order]
)
axis(1, at = pos, labels = final_order, las = 2, cex.axis = 0.75)
arrows(
  pos, ext_means - ext_se,
  pos, ext_means + ext_se,
  angle = 90, code = 3, length = 0.05
)

mtext(
  "Part 3: Effects of habitat-loss extent and rate",
  outer = TRUE,
  cex = 1.2,
  font = 2
)

dev.off()

cat("Analysis completed successfully.\n")
cat("Created: results/part3_analysis_summary.txt\n")
cat("Created: results/part3_final_figure.pdf\n")
