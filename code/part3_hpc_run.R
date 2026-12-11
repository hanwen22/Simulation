source("code/part3_model.R")

conditions <- data.frame(
  condition = c(
    "Control",
    "75_Gradual",
    "75_Abrupt",
    "50_Gradual",
    "50_Abrupt",
    "25_Gradual",
    "25_Abrupt"
  ),
  target_remaining = c(
    1.00,
    0.75, 0.75,
    0.50, 0.50,
    0.25, 0.25
  ),
  loss_type = c(
    "none",
    "gradual", "abrupt",
    "gradual", "abrupt",
    "gradual", "abrupt"
  ),
  stringsAsFactors = FALSE
)

task_id <- as.integer(Sys.getenv("PBS_ARRAY_INDEX"))

if (is.na(task_id) || task_id < 1 || task_id > 14) {
  stop("Invalid PBS_ARRAY_INDEX.")
}

condition_id <- ceiling(task_id / 2)
batch_half <- ifelse(task_id %% 2 == 1, 1, 2)

current_condition <- conditions[condition_id, ]

replicate_ids <- if (batch_half == 1) {
  1:10
} else {
  11:20
}

cat("Part 3 simulation started\n")
cat("Task ID:", task_id, "\n")
cat("Condition:", current_condition$condition, "\n")
cat("Replicates:", replicate_ids[1], "to",
    replicate_ids[length(replicate_ids)], "\n")

timeseries_list <- vector("list", length(replicate_ids))
summary_list <- vector("list", length(replicate_ids))

for (i in seq_along(replicate_ids)) {

  rep_id <- replicate_ids[i]

  simulation_seed <- 1000 + rep_id

  cat(
    "Running replicate:", rep_id,
    "| Seed:", simulation_seed, "\n"
  )

  result <- run_spatial_simulation(
    side = 20,
    initial_species = 20,
    speciation_rate = 0.001,
    target_remaining = current_condition$target_remaining,
    loss_type = current_condition$loss_type,
    burn_in = 50,
    loss_duration = 50,
    recovery_time = 100,
    seed = simulation_seed
  )

  ts <- as.data.frame(result$timeseries)

  ts$condition <- current_condition$condition
  ts$replicate <- rep_id
  ts$seed <- simulation_seed

  timeseries_list[[i]] <- ts

  final_row <- ts[nrow(ts), , drop = FALSE]

  summary_list[[i]] <- final_row

  cat("Replicate", rep_id, "completed\n")
}

batch_timeseries <- do.call(rbind, timeseries_list)
batch_summary <- do.call(rbind, summary_list)

batch_result <- list(
  task_id = task_id,
  condition = current_condition,
  replicate_ids = replicate_ids,
  timeseries = batch_timeseries,
  summary = batch_summary
)

output_file <- sprintf("RDA/part3_batch_%02d.RDA", task_id)

save(batch_result, file = output_file)

write.csv(
  batch_timeseries,
  sprintf("results/part3_batch_%02d_timeseries.csv", task_id),
  row.names = FALSE
)

write.csv(
  batch_summary,
  sprintf("results/part3_batch_%02d_summary.csv", task_id),
  row.names = FALSE
)

cat("Task", task_id, "finished successfully\n")
cat("Saved:", output_file, "\n")
