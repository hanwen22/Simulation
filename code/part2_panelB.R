J <- 100

nu <- 0.1

burn_in <- 500

collection_time <- 1000

random_seed <- 123

neutral_step <- function(community, nu, next_species_id) {

  J <- length(community)

  if (J < 2) {
    stop("Community must contain at least two individuals.")
  }

  if (nu < 0 || nu > 1) {
    stop("Speciation rate must be between 0 and 1.")
  }

  dead <- sample(seq_len(J), 1)

  possible_parents <- setdiff(seq_len(J), dead)

  parent <- sample(possible_parents, 1)

  if (runif(1) < nu) {

    offspring_species <- next_species_id

    next_species_id <- next_species_id + 1

  } else {

    offspring_species <- community[parent]

  }

  community[dead] <- offspring_species

  return(list(
    community = community,
    next_species_id = next_species_id
  ))
}


simulate_generation <- function(community,
                                nu,
                                next_species_id) {

  J <- length(community)

  n_steps <- floor(J / 2)

  for (i in seq_len(n_steps)) {

    result <- neutral_step(
      community = community,
      nu = nu,
      next_species_id = next_species_id
    )

    community <- result$community

    next_species_id <- result$next_species_id
  }

  return(list(
    community = community,
    next_species_id = next_species_id
  ))
}

octave_distribution <- function(community) {

  J <- length(community)

  abundance <- as.integer(table(community))

  octave_id <- floor(log2(abundance)) + 1

  n_octaves <- floor(log2(J)) + 1

  octave_counts <- tabulate(
    octave_id,
    nbins = n_octaves
  )

  return(octave_counts)
}

collect_equilibrium <- function(initial_community,
                                nu,
                                burn_in,
                                collection_time) {

  community <- initial_community

  J <- length(community)

  next_species_id <- max(community) + 1

  for (generation in seq_len(burn_in)) {

    result <- simulate_generation(
      community = community,
      nu = nu,
      next_species_id = next_species_id
    )

    community <- result$community

    next_species_id <- result$next_species_id
  }

  n_octaves <- floor(log2(J)) + 1

  octave_data <- matrix(
    0,
    nrow = collection_time,
    ncol = n_octaves
  )

  richness_data <- numeric(collection_time)


  for (generation in seq_len(collection_time)) {

    result <- simulate_generation(
      community = community,
      nu = nu,
      next_species_id = next_species_id
    )

    community <- result$community

    next_species_id <- result$next_species_id

    octave_data[generation, ] <-
      octave_distribution(community)

    richness_data[generation] <-
      length(unique(community))
  }


  mean_octaves <- colMeans(octave_data)

  mean_richness <- mean(richness_data)


  return(list(
    mean_octaves = mean_octaves,
    octave_data = octave_data,
    mean_richness = mean_richness,
    richness_data = richness_data,
    final_community = community
  ))
}

test_community <- c(1, 1, 2, 2, 3, 3, 4, 4)

test_result <- neutral_step(
  community = test_community,
  nu = 0.1,
  next_species_id = 5
)

stopifnot(length(test_result$community) == 8)

stopifnot(all(test_result$community > 0))

test_result <- simulate_generation(
  community = 1:10,
  nu = 1,
  next_species_id = 11
)

stopifnot(length(test_result$community) == 10)

stopifnot(test_result$next_species_id == 16)

test_community <- c(
  rep(1, 1),
  rep(2, 2),
  rep(3, 3),
  rep(4, 4),
  rep(5, 5)
)

test_octaves <- octave_distribution(test_community)

stopifnot(identical(
  as.integer(test_octaves),
  c(1L, 2L, 2L, 0L)
))


cat("All unit tests passed!\n")

initial_max <- 1:J

initial_min <- rep(1, J)

set.seed(random_seed)

cat("Running maximum initial richness simulation...\n")

result_max <- collect_equilibrium(
  initial_community = initial_max,
  nu = nu,
  burn_in = burn_in,
  collection_time = collection_time
)


cat("Running minimum initial richness simulation...\n")

result_min <- collect_equilibrium(
  initial_community = initial_min,
  nu = nu,
  burn_in = burn_in,
  collection_time = collection_time
)

stopifnot(length(result_max$mean_octaves) ==
            floor(log2(J)) + 1)

stopifnot(length(result_min$mean_octaves) ==
            floor(log2(J)) + 1)

stopifnot(all(result_max$mean_octaves >= 0))

stopifnot(all(result_min$mean_octaves >= 0))


cat("\nMean species richness during sampling:\n")

cat(
  "Maximum initial richness:",
  round(result_max$mean_richness, 3),
  "\n"
)

cat(
  "Minimum initial richness:",
  round(result_min$mean_richness, 3),
  "\n"
)


cat("\nMean octave distribution:\n")

print(data.frame(
  octave = seq_along(result_max$mean_octaves),
  maximum_initial = round(result_max$mean_octaves, 3),
  minimum_initial = round(result_min$mean_octaves, 3)
))

plot_panelB <- function() {

  n_octaves <- floor(log2(J)) + 1

  octave_labels <- sapply(seq_len(n_octaves), function(k) {

    if (k == 1) {
      return("1")
    }

    lower <- 2^(k - 1)

    upper <- min(2^k - 1, J)

    paste0(lower, "-", upper)
  })


  plot_data <- rbind(
    result_max$mean_octaves,
    result_min$mean_octaves
  )

  par(
    mar = c(5, 5, 3.5, 1.5),
    las = 1,
    cex.lab = 1.2,
    cex.axis = 1.05,
    cex.main = 1.3
  )

  barplot(
    plot_data,
    beside = TRUE,
    names.arg = octave_labels,
    col = c("#D94835", "#2463B5"),
    border = NA,
    xlab = "Species abundance octave",
    ylab = "Mean number of species",
    main = "Species abundance distribution",
    ylim = c(
      0,
      max(plot_data) * 1.2 + 0.1
    ),
    legend.text = c(
      "Maximum initial richness",
      "Minimum initial richness"
    ),
    args.legend = list(
      x = "topright",
      bty = "n",
      cex = 0.9
    )
  )
}

dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

pdf(
  "results/part2_panelB.pdf",
  width = 8,
  height = 6
)

plot_panelB()

dev.off()

cat("\nPanel B figure saved successfully!\n")

dir.create(
  "RDA",
  showWarnings = FALSE,
  recursive = TRUE
)

save(
  result_max,
  result_min,
  initial_max,
  initial_min,
  J,
  nu,
  burn_in,
  collection_time,
  random_seed,
  file = "RDA/part2_panelB_data.RDA"
)

cat("Panel B simulation data saved successfully!\n")
