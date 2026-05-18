# -----------------------------------------------------------
# Function: simpson_index
#
# Purpose:
# Computes Simpson's Biodiversity Index (D).
#
# Description:
# Simpson's Index measures the probability that two
# individuals randomly selected from a sample belong
# to the same species.
#
# Formula:
# D = sum(n_i * (n_i - 1)) / (N * (N - 1))
#
# Inputs:
# species_vector
#   A vector containing species labels.
#   Each element represents one individual.
#
# Output:
# Returns a numeric value between 0 and 1.
#
# Lower values indicate higher biodiversity.
# Higher values indicate lower biodiversity.
# -----------------------------------------------------------

simpson_index <- function(species_vector) {
  
  # Convert to factor for easier counting
  species_factor <- factor(species_vector)
  
  # Count individuals in each species
  species_counts <- table(species_factor)
  
  # Total number of individuals
  N <- sum(species_counts)
  
  # Handle edge case
  if (N <= 1) {
    stop("At least two individuals are required.")
  }
  
  # Compute numerator
  numerator <- sum(species_counts * (species_counts - 1))
  
  # Compute denominator
  denominator <- N * (N - 1)
  
  # Simpson's Index
  D <- numerator / denominator
  
  return(D)
}