# Stationary Gaussian process on a lattice with rho^(|dx| + |dy|) correlation,
# where offsets are measured in lattice steps. Filter independent normals
# along each axis and start each recursion at its stationary variance.
gaussian_lattice <- function(n, rho) {
  field <- matrix(rnorm(n * n), n, n)
  innovation_sd <- sqrt(1 - rho^2)
  for (i in seq.int(2, n)) {
    field[i, ] <- rho * field[i - 1, ] + innovation_sd * field[i, ]
  }
  for (j in seq.int(2, n)) {
    field[, j] <- rho * field[, j - 1] + innovation_sd * field[, j]
  }
  as.vector(field)
}

soil_moisture_field <- function(seed) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
    sample.kind = "Rejection")
  blocks <- expand.grid(x = seq(50, 1950, by = 100), y = seq(50, 1950, by = 100))
  fine <- expand.grid(x = seq(10, 1990, by = 20), y = seq(10, 1990, by = 20))
  fine$block <- 1 + fine$x %/% 100 + 20 * (fine$y %/% 100)
  blocks$terrain <- gaussian_lattice(20, rho = 0.82)
  fine$latent <- 25 + 3 * blocks$terrain[fine$block] +
    3 * gaussian_lattice(100, rho = 0.75)
  blocks$U <- as.numeric(rowsum(fine$latent, fine$block) / 25)
  list(fine = fine, blocks = blocks)
}

soil_moisture_validation <- function() {
  training <- soil_moisture_field(seed = 41L)
  validation <- soil_moisture_field(seed = 42L)
  error_variance <- 4
  set.seed(43L)
  fine <- validation$fine
  fine$observed <- fine$latent + rnorm(nrow(fine), sd = sqrt(error_variance))
  sites <- split(seq_len(nrow(fine)), fine$block)
  reference <- vapply(sites, function(i) sample(i, 1L), integer(1))

  test <- transform(validation$blocks, response = fine$observed[reference],
    W = fine$latent[reference], id = paste0("validation-", seq_len(nrow(validation$blocks))))
  train <- transform(training$blocks, response = U, W = NA_real_,
    id = paste0("training-", seq_len(nrow(training$blocks))))
  list(train = train, test = test, fine = fine, reference = reference,
    error_variance = error_variance)
}
