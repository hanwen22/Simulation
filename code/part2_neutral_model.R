J <- 100
T <- 200
nu <- 0.1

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

simulate_community <- function(initial_community,
                               nu,
                               T) {

  community <- initial_community

  J <- length(community)

  if (J < 2) {
    stop("Community size must be at least two.")
  }

  if (T < 1 || T != floor(T)) {
    stop("T must be a positive integer.")
  }

  if (nu < 0 || nu > 1) {
    stop("Speciation rate must be between 0 and 1.")
  }

  if (anyNA(community) ||
      any(community < 1) ||
      any(community != floor(community))) {
    stop("Species identities must be positive integers.")
  }

  next_species_id <- max(community) + 1

  richness <- numeric(T + 1)

  richness[1] <- length(unique(community))

  for (generation in seq_len(T)) {

    result <- simulate_generation(
      community = community,
      nu = nu,
      next_species_id = next_species_id
    )

    community <- result$community

    next_species_id <- result$next_species_id

    richness[generation + 1] <-
      length(unique(community))
  }

  return(list(
    richness = richness,
    generations = 0:T,
    final_community = community
  ))
}

set.seed(random_seed)

test_community <- c(1, 1, 2, 2, 3, 3, 4, 4)

test_result <- neutral_step(
  community = test_community,
  nu = 0.1,
  next_species_id = 5
)

stopifnot(length(test_result$community) == 8)

stopifnot(all(test_result$community > 0))

test_community <- c(1, 1, 2, 2, 3, 3, 4, 4)

for (i in 1:1000) {

  test_result <- neutral_step(
    community = test_community,
    nu = 0.1,
    next_species_id = 5
  )

  test_community <- test_result$community
}

stopifnot(length(test_community) == 8)

test_result <- simulate_generation(
  community = 1:10,
  nu = 1,
  next_species_id = 11
)

stopifnot(test_result$next_species_id == 16)

stopifnot(length(test_result$community) == 10)

test_result <- simulate_community(
  initial_community = 1:J,
  nu = nu,
  T = T
)

stopifnot(length(test_result$richness) == T + 1)

stopifnot(all(test_result$richness >= 1))

stopifnot(all(test_result$richness <= J))

stopifnot(test_result$richness[1] == J)

cat("All unit tests passed!\n")

set.seed(random_seed)

initial_max <- 1:J

initial_min <- rep(1, J)

result_max <- simulate_community(
  initial_community = initial_max,
  nu = nu,
  T = T
)

result_min <- simulate_community(
  initial_community = initial_min,
  nu = nu,
  T = T
)

stopifnot(result_max$richness[1] == J)

stopifnot(result_min$richness[1] == 1)

stopifnot(length(result_max$richness) == T + 1)

stopifnot(length(result_min$richness) == T + 1)

cat("Maximum initial richness:",
    result_max$richness[1], "->",
    result_max$richness[T + 1], "\n")

cat("Minimum initial richness:",
    result_min$richness[1], "->",
    result_min$richness[T + 1], "\n")

plot_panelA <- function() {

  par(
    mar = c(5, 5, 3.5, 1.5),
    las = 1,
    cex.lab = 1.2,
    cex.axis = 1.05,
    cex.main = 1.3
  )

  plot(
    result_max$generations,
    result_max$richness,
    type = "l",
    col = "#D94835",
    lwd = 2,
    ylim = c(0, J),
    xlim = c(0, T),
    xaxs = "i",
    yaxs = "i",
    xlab = "Generations",
    ylab = "Species richness",
    main = "Species richness over time"
  )

  lines(
    result_min$generations,
    result_min$richness,
    col = "#2463B5",
    lwd = 2
  )

  legend(
    "topright",
    legend = c(
      "Maximum initial richness",
      "Minimum initial richness"
    ),
    col = c("#D94835", "#2463B5"),
    lwd = 2,
    bty = "n",
    cex = 1
  )
}

dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

pdf(
  "results/part2_panelA.pdf",
  width = 8,
  height = 6
)

plot_panelA()

dev.off()

cat("Panel A figures saved successfully!\n")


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
  T,
  nu,
  random_seed,
  file = "RDA/part2_panelA_data.RDA"
)

cat("Panel A simulation data saved successfully!\n")

