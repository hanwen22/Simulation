initialise_community <- function(side = 20,
                                 initial_species = 20,
                                 seed = 123) {

  if (side < 2 ||
      initial_species < 1 ||
      initial_species > side^2) {
    stop("Invalid side length or number of initial species.")
  }

  set.seed(seed)

  habitat <- matrix(TRUE, side, side)

  community <- matrix(
    sample(seq_len(initial_species),
           side^2,
           replace = TRUE),
    side,
    side
  )


  species_present <- sort(
    unique(as.integer(as.vector(community)))
  )

  list(
    habitat = habitat,
    community = community,
    next_species_id = initial_species + 1L,
    initial_species = species_present
  )
}

get_neighbours <- function(row, col, side) {

  offsets <- expand.grid(
    row_offset = -1:1,
    col_offset = -1:1
  )

  offsets <- offsets[
    !(offsets$row_offset == 0 &
      offsets$col_offset == 0),
  ]

  rr <- row + offsets$row_offset
  cc <- col + offsets$col_offset

  valid <- rr >= 1 & rr <= side &
    cc >= 1 & cc <= side

  cbind(
    row = rr[valid],
    col = cc[valid]
  )
}

spatial_step <- function(habitat,
                         community,
                         next_species_id,
                         speciation_rate = 0.001) {

  if (speciation_rate < 0 || speciation_rate > 1) {
    stop("speciation_rate must be between 0 and 1.")
  }

  side <- nrow(community)

  occupied <- which(
    habitat & !is.na(community)
  )

  if (!length(occupied)) {
    return(list(
      community = community,
      next_species_id = next_species_id
    ))
  }

  
  dead_cell <- sample(occupied, 1)

  pos <- arrayInd(dead_cell, dim(community))

  r <- pos[1, 1]
  c <- pos[1, 2]

  community[r, c] <- NA_integer_

  neighbours <- get_neighbours(r, c, side)

  if (!nrow(neighbours)) {
    return(list(
      community = community,
      next_species_id = next_species_id
    ))
  }

  neighbour_species <- community[
    cbind(neighbours[, "row"],
          neighbours[, "col"])
  ]

  neighbour_habitat <- habitat[
    cbind(neighbours[, "row"],
          neighbours[, "col"])
  ]

  available <- which(
    !is.na(neighbour_species) &
      neighbour_habitat
  )

  if (!length(available)) {
    return(list(
      community = community,
      next_species_id = next_species_id
    ))
  }

  parent_species <- neighbour_species[
    sample(available, 1)
  ]

  if (runif(1) < speciation_rate) {

    offspring_species <- next_species_id
    next_species_id <- next_species_id + 1L

  } else {

    offspring_species <- parent_species

  }

  community[r, c] <- offspring_species

  list(
    community = community,
    next_species_id = next_species_id
  )
}

remove_habitat <- function(habitat,
                           community,
                           target_remaining = 0.75,
                           gradual = FALSE,
                           loss_start = 50,
                           loss_duration = 50,
                           current_generation = 1,
                           loss_order = NULL) {

  if (target_remaining <= 0 ||
      target_remaining > 1) {
    stop("target_remaining must be > 0 and <= 1.")
  }

  total_cells <- length(habitat)

  target_cells <- ceiling(
    total_cells * target_remaining
  )

  cells_to_remove <- total_cells - target_cells

  if (cells_to_remove == 0 ||
      current_generation < loss_start ||
      current_generation >= loss_start + loss_duration) {

    return(list(
      habitat = habitat,
      community = community,
      loss_order = loss_order
    ))
  }

  if (is.null(loss_order)) {
    loss_order <- sample(which(habitat))
  }

  if (!gradual) {

    cells_now <- if (current_generation == loss_start) {

      loss_order[
        seq_len(min(cells_to_remove,
                    length(loss_order)))
      ]

    } else {

      integer(0)

    }

  } else {

  
    elapsed <- current_generation - loss_start + 1

    cumulative <- floor(
      cells_to_remove * elapsed / loss_duration
    )

    previous <- floor(
      cells_to_remove * (elapsed - 1) / loss_duration
    )

    cells_now <- if (cumulative > previous) {

      loss_order[
        seq.int(previous + 1, cumulative)
      ]

    } else {

      integer(0)

    }
  }

  if (length(cells_now)) {

    habitat[cells_now] <- FALSE
    community[cells_now] <- NA_integer_

  }

  list(
    habitat = habitat,
    community = community,
    loss_order = loss_order
  )
}

measure_community <- function(habitat,
                              community,
                              initial_species) {

  present <- unique(
    as.integer(community[!is.na(community)])
  )

  original_present <- intersect(
    initial_species,
    present
  )

  data.frame(
    suitable_habitat = sum(habitat),

    occupied_cells = sum(
      !is.na(community)
    ),

    species_richness = length(present),

    initial_species_remaining =
      length(original_present),

    initial_species_extinct =
      length(initial_species) -
      length(original_present),

    initial_species_extinction_fraction =
      (length(initial_species) -
         length(original_present)) /
      length(initial_species)
  )
}

run_spatial_simulation <- function(
    side = 20,
    initial_species = 20,
    speciation_rate = 0.001,
    target_remaining = 0.75,
    loss_type = c("none", "gradual", "abrupt"),
    burn_in = 50,
    loss_duration = 50,
    recovery_time = 100,
    seed = 123) {

  loss_type <- match.arg(loss_type)

  if (burn_in < 0 ||
      loss_duration < 1 ||
      recovery_time < 0) {
    stop("Invalid simulation timing parameters.")
  }

  if (speciation_rate < 0 ||
      speciation_rate > 1) {
    stop("speciation_rate must be between 0 and 1.")
  }

  if (loss_type == "none") {
    target_remaining <- 1
  }

  set.seed(seed)

  state <- initialise_community(
    side,
    initial_species,
    seed
  )

  habitat <- state$habitat
  community <- state$community

  next_species_id <- state$next_species_id
  original_species <- state$initial_species

  total_generations <- burn_in +
    loss_duration +
    recovery_time

  records <- vector(
    "list",
    total_generations + 1
  )

  records[[1]] <- cbind(
    generation = 0,
    loss_type = loss_type,
    target_remaining = target_remaining,
    measure_community(
      habitat,
      community,
      original_species
    )
  )

  loss_order <- NULL

  for (generation in seq_len(total_generations)) {

  
    for (step in seq_len(side^2)) {

      result <- spatial_step(
        habitat,
        community,
        next_species_id,
        speciation_rate
      )

      community <- result$community
      next_species_id <- result$next_species_id
    }

  
    if (loss_type != "none") {

      h <- remove_habitat(
        habitat = habitat,
        community = community,
        target_remaining = target_remaining,
        gradual = loss_type == "gradual",
        loss_start = burn_in + 1,
        loss_duration = loss_duration,
        current_generation = generation,
        loss_order = loss_order
      )

      habitat <- h$habitat
      community <- h$community
      loss_order <- h$loss_order
    }

    records[[generation + 1]] <- cbind(
      generation = generation,
      loss_type = loss_type,
      target_remaining = target_remaining,
      measure_community(
        habitat,
        community,
        original_species
      )
    )
  }

  list(
    timeseries = do.call(rbind, records),

    final_community = community,

    final_habitat = habitat,

    initial_species = original_species,

    next_species_id = next_species_id,

    parameters = list(
      side = side,
      initial_species = initial_species,
      speciation_rate = speciation_rate,
      target_remaining = target_remaining,
      loss_type = loss_type,
      burn_in = burn_in,
      loss_duration = loss_duration,
      recovery_time = recovery_time,
      seed = seed
    )
  )
}

run_model_tests <- function() {

  s <- initialise_community(
    side = 10,
    initial_species = 5,
    seed = 1
  )

  stopifnot(
    all(s$habitat),

    sum(!is.na(s$community)) == 100,

    length(unique(
      as.vector(s$community)
    )) <= 5,

    setequal(
      s$initial_species,
      unique(as.integer(
        as.vector(s$community)
      ))
    )
  )

  one <- spatial_step(
    s$habitat,
    s$community,
    s$next_species_id,
    speciation_rate = 0
  )

  stopifnot(
    sum(!is.na(one$community)) == 100,

    all(one$community %in% 1:5)
  )

  test <- run_spatial_simulation(
    side = 10,
    initial_species = 5,
    speciation_rate = 0,
    target_remaining = 0.75,
    loss_type = "abrupt",
    burn_in = 2,
    loss_duration = 2,
    recovery_time = 2,
    seed = 10
  )

  stopifnot(
    nrow(test$timeseries) == 7,

    tail(
      test$timeseries$suitable_habitat,
      1
    ) == 75,

    sum(test$final_habitat) == 75
  )

  gradual_test <- run_spatial_simulation(
    side = 10,
    initial_species = 5,
    speciation_rate = 0,
    target_remaining = 0.75,
    loss_type = "gradual",
    burn_in = 2,
    loss_duration = 2,
    recovery_time = 2,
    seed = 10
  )

  stopifnot(
    sum(gradual_test$final_habitat) == 75
  )

  cat(
    "All basic spatial model tests passed.\n"
  )

  invisible(TRUE)
}
