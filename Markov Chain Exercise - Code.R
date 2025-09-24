
# ============================== Code for Markov Chain Exercise ==============================

# Define the transition matrix for the Markov chain
transition_matrix <- matrix(c(
  0.65, 0.20, 0.10, 0.05, 0.00,     # Transitions from state 1
  0.25, 0.40, 0.20, 0.10, 0.05,     # Transitions from state 2
  0.10, 0.20, 0.40, 0.20, 0.10,     # Transitions from state 3
  0.00, 0.10, 0.30, 0.40, 0.20,     # Transitions from state 4
  0.00, 0.00, 0.00, 0.00, 1.00      # Transitions from state 5
), nrow = 5, byrow = TRUE)

states <- paste("Level", 1:5)
rownames(transition_matrix) <- states
colnames(transition_matrix) <- states

# Function to calculate mean steps to the absorbing state (Level 5)
mean_steps_to_absorbing <- function(transition_matrix, absorbing_state) {
  n <- nrow(transition_matrix)
  mean_steps <- numeric(n)  # Initialize mean steps vector
  absorbing_index <- which(states == absorbing_state)
  
  # Set mean steps for the absorbing state to 0
  mean_steps[absorbing_index] <- 0
  
  # Initialize mean steps for non-absorbing states to 0
  for (i in 1:n) {
    if (i != absorbing_index) {
      mean_steps[i] <- 0
    }
  }
  
  # Iteratively update mean steps until convergence
  converged <- FALSE
  while (!converged) {
    prev_mean_steps <- mean_steps
    for (i in 1:n) {
      if (i != absorbing_index) {
        mean_steps[i] <- 1 + sum(transition_matrix[i, ] * prev_mean_steps)
      }
    }
    # Check for convergence
    converged <- all(abs(mean_steps - prev_mean_steps) < 1e-6)
  }
  
  return(mean_steps)
}

# Calculate the mean steps from all states to Level 5
mean_steps <- mean_steps_to_absorbing(transition_matrix, "Level 5")

# Extract the mean steps from Level 1 to Level 5
mean_steps_1_to_5 <- mean_steps[which(states == "Level 1")]
print(mean_steps_1_to_5)
