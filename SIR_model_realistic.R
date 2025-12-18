
library(ggplot2)
######################### Arrays to keep track of data #########################


# i-th element is the time at which reaction the i-th reaction happened
t_array <- c()

#  i-th element is n_S at the reaction i
S_array <- c()

#  i-th element is n_I at the reaction i
I_array <- c()

#  i-th element is n_R at the reaction i
R_array <- c()

######################### Data initialization ##################################

## Rate constants 
# ORIGINAL UNDERSTANDING: Probability that a Susceptible individual becomes infected after being in
# contact with an Infected individual

# ASSUMPTION AFTER COMPARISONS WITH SLIDES AND USUAL SIR MODELS
# beta is the probability that an Infected individual will infect a Susceptible
# one upon contact, times the average number of contacts per person daily
# S + I --> 2I
beta <- 0.3

# Rate constant for the second reaction;
# Probability that an Infected individual is moving to the Recovered state
# I --> R
phi <- 0.1

# Rate constant for the third reaction;
# Probability that an Infected individual reverts to the Susceptible state
# I --> S
sigma <- 0.05

## Initial demographics

# Number of infected individuals
n_I <- 1
# Number of recovered individuals
n_R <- 0
# Number of susceptible individuals
n_S <- 999

######################### Helper functions #####################################
###  SAMPLING THE WAITING TIME UNTIL THE NEXT REACTION

## Computes at what time the next event will occur
## Parameters:
# lambda: sum of the rates of all involved reactions
# time: current time (i.e time of the latest reaction)
## Result:
# time: time stamp of the next event
next_time <- function(lambda_tot, time) {
  u <- runif(1)
  sampled_time <- -(1/lambda_tot) * log(1-u)
  #print(paste("Next reaction in: ", sampled_time))
  time <- time + sampled_time
  return(time)
}

#### DETERMINING WHICH REACTION IS HAPPENING
## Computes the probability that a reaction j occurs given that a reaction is occuring
# lambda_tot is the sum of the rates of all possible reactions
# rate_j is the rate law of j
j_occurs <- function(rate_j, lambda_tot) {
  prob <- rate_j / lambda_tot
  return(prob)
}


which_reaction <- function(rate_beta, rate_phi, rate_sigma, lambda_tot) {
  # Calculate the probabilities that each reaction occurs given that a reaction
  # is occurring 
  p_beta <- j_occurs(rate_beta, lambda_tot)
  p_phi <- j_occurs(rate_phi, lambda_tot)
  p_sigma <- j_occurs(rate_sigma, lambda_tot)
  
  #print(paste("p_beta is: ", p_beta))
  #print(paste("p_phi is: ", p_phi))
  #print(paste("p_sigma is: ", p_sigma))
  #print(paste("sum of probabilities is ", p_beta + p_sigma + p_phi))
  
  # Generate a random number between 0 and 1
  u <- runif(1)
  # Determine the what subintervals of [0,1] map to which outcome
  # The b_i's are "upper bounds"
  # bound for the beta reaction
  # [0, b_beta)
  b_beta <- p_beta
  # [b_beta, b_phi)
  b_phi <- p_beta + p_phi
  # [b_phi, 1]
  # b_sigma <- 1
  
  # Check to which interval u belongs
  if (u <= b_beta) {
    return("beta")
  }
  else if (u <= b_phi) {
    return("phi")
  }
  else {
    return("sigma")
  }
}



SIR <- function(t_tot) {
  # Initial number of infected individuals (for graphing purposes)
  n_I_init <- n_I
  # Total amount of people (for graphing purposes)
  N <- n_S + n_I + n_R
  
  ## Rate laws
  # Note: Initial code: rate_beta <- (beta * n_S * n_I)
  rate_beta <- (beta * n_S * n_I) / N
  rate_phi <- phi * n_I 
  rate_sigma <- sigma * n_I
  # Rate of any of the 3 reactions happening per unit of time
  lambda_tot <- rate_beta + rate_sigma + rate_phi
  # Time of the next reaction, initialized to the time of the first reaction
  t <- next_time(lambda_tot, 0)
  #print(paste("First sample time is: ", t))
  
  while (t <= t_tot) {
    #print(t)
    # For debugging purpose: checking that N stays constant
    # N <- n_S + n_I + n_R
    # print(t)
    # print(t_tot)
    # Determine which reaction is happening
    reac <- which_reaction(rate_beta, rate_phi, rate_sigma, lambda_tot)
    ##print(paste("Reaction is: ", reac))
    # Add that time to the reaction time array
    t_array <- c(t_array, t)
    if (reac == "beta") {
      # S + I -> 2I
      n_I = n_I + 1
      n_S = n_S - 1
    }
    else if (reac == "phi") {
      # I -> R
      n_I = n_I - 1
      n_R = n_R + 1
    }
    # Last possible choice, reac == sigma
    else {
      # I -> S
      n_I = n_I - 1
      n_S = n_S + 1
    }
    ## Update the rates
    
    rate_beta <- (beta * n_S * n_I) / N
    rate_phi <- phi * n_I 
    rate_sigma <- sigma * n_I
    lambda_tot <- rate_beta + rate_phi + rate_sigma
    
    print(paste("Amount of infected people is: ", n_I))
    # Recompute the next time until a reaction
    t <- next_time(lambda_tot, t)
    # Update the population arrays
    S_array <- c(S_array, n_S)
    I_array <- c(I_array, n_I)
    R_array <- c(R_array, n_R)
    
    ##print(paste("n_S is ", n_S))
    ##print(paste("n_I is ", n_I))
    ##print(paste("n_R is ", n_R))
  }
  
  x <- t_array
  y1 <- S_array
  y2 <- I_array
  y3 <- R_array
  
  # Create a data frame
  df <- data.frame(x = x, y1 = y1, y2 = y2, y3 = y3)
  
  ggplot(df, aes(x = x)) +
    geom_line(aes(y = y1, color = "Susceptible")) +
    geom_line(aes(y = y2, color = "Infected")) +
    geom_line(aes(y = y3, color = "Recovered")) +
    scale_x_continuous(limits = c(0, t_tot)) +
    scale_y_continuous(limits= c(0, N)) +
    labs(x = "Days", y = "Number of People",
         title = paste("β = ", beta, ", φ = ", phi, " , σ = ", sigma, ", initial people infected = ", n_I_init)) +
    scale_color_manual(values = c("red", "green", "blue")) +
    theme_minimal()
 
}
SIR(150)

## Variables and Constants for the udpated implementation
# Number of vaccinated susceptible people
S_v <- 0
# Number of unvaccinated susceptible people
S_n <- 99
# Number of vaccinated infected people
I_v <- 0
# Number of unvaccinated infected people
I_n <- 10
# Number of recovered people
R <- 0
# Number of people an infected person is in contact with
n_c <- 1
# Number of people vaccinated, assuming recovered people are not vaccinated
V <- I_v + S_v
# Transmission rate of disease between I_n and S_n
alpha_1 <- 0.3
# Transmission rate of disease between I_n and S_v
alpha_2 <- 0.15
# Transmission rate of disease between I_v and S_n 
alpha_3 <- 0.1
# Transmission rate of disease between I_v and S_v
alpha_4 <- 0.05

# Recovery constant for infected non-vaccinated individuals
phi_1 <- 0.1
# Recovery constant for infected vaccinated individuals
phi_2 <- 0.3

# Rate constant of sigma 1 for I_n
sigma_1 <- 0.05
# Rate constant of sigma 2 for I_v
sigma_2 <- 0.005

# Rate constant for one S_n to get vaccinated
gamma <- 0.1

## Arrays to keep track of data 
# i-th element is the time at which reaction the i-th reaction happened
t_array <- c()

#  i-th element is S_v + S_n at the reaction i
S_array <- c()

#  i-th element is I_v + I_n at the reaction i
I_array <- c()

#  i-th element is R at the reaction i
R_array <- c()

# i-th element is how many people were vaccinated at reaction i

V_array <- c()
## Helper functions for the updated implementation
which_reaction_vac <- function(rate_beta_1, rate_beta_2, rate_beta_3, rate_beta_4,
                           rate_phi_1, rate_phi_2,
                           rate_sigma_1, rate_sigma_2,
                           rate_gamma, 
                           lambda_tot) {
  # Calculate the probabilities that each reaction occurs given that a reaction
  # is occurring 
  p_beta_1 <- j_occurs(rate_beta_1, lambda_tot)
  p_beta_2 <- j_occurs(rate_beta_2, lambda_tot)
  p_beta_3 <- j_occurs(rate_beta_3, lambda_tot)
  p_beta_4 <- j_occurs(rate_beta_4, lambda_tot)
  
  
  p_phi_1 <- j_occurs(rate_phi_1, lambda_tot)
  p_phi_2 <- j_occurs(rate_phi_2, lambda_tot)
  
  p_sigma_1 <- j_occurs(rate_sigma_1, lambda_tot)
  p_sigma_2 <- j_occurs(rate_sigma_2, lambda_tot)
  
  p_gamma <- j_occurs(rate_gamma, lambda_tot)
  
  #print(paste("p_beta is: ", p_beta))
  #print(paste("p_phi is: ", p_phi))
  #print(paste("p_sigma is: ", p_sigma))
  # Should sum up to 1
  #print(paste("sum of probabilities is ", 
  #            p_beta_1 + p_beta_2 + p_beta_3 + p_beta_4 
  #            + p_phi_1 + p_phi_2 
  #            + p_sigma_1 + p_sigma_2 
  #            + p_gamma))
  
  # Generate a random number between 0 and 1
  u <- runif(1)
  # Determine the what subintervals of [0,1] map to which outcome
  # The b_i's are "upper bounds"
  # bound for the beta reaction
  # [0, b_beta)
  b_beta_1 <- p_beta_1
  b_beta_2 <- b_beta_1 + p_beta_2
  b_beta_3 <- b_beta_2 + p_beta_3
  b_beta_4 <- b_beta_3 + p_beta_4
  
  b_phi_1 <- b_beta_4 + p_phi_1
  b_phi_2 <- b_phi_1 + p_phi_2
  
  b_sigma_1 <- b_phi_2 + p_sigma_1
  b_sigma_2 <- b_sigma_1 + p_sigma_2
  
  # b_gamma = 1
  
  
  # Check to which interval u belongs
  if (u <= b_beta_1) {
    return("beta 1")
  }
  else if (u <= b_beta_2) {
    return("beta 2")
  }
  else if (u <= b_beta_3) {
    return("beta 3")
  }
  else if (u <= b_beta_4) {
    return("beta 4")
  }
  else if (u <= b_phi_1) {
    return("phi 1")
  }
  else if (u <= b_phi_2) {
    return("phi 2")
  }
  else if (u <= b_sigma_1) {
    return("sigma 1")
  }
  else if (u <= b_sigma_2) {
    return("sigma 2")
  }
  else {
    return("gamma")
  }
}

SIR_vaccination <- function(t_tot) {
  # Initial number of infected individuals (for graphing purposes)
  n_I_init <- I_n
  # Total amount of people (for graphing purposes)
  N <- S_v + S_n + I_v + I_n
  
  ## Rate laws
  # Note: Initial code: rate_beta <- (beta * n_S * n_I)
  rate_beta_1 <- (alpha_1 * n_c * I_n * S_n) / N
  rate_beta_2 <- (alpha_2 * n_c * I_n * S_v) / N
  rate_beta_3 <- (alpha_3 * n_c * I_v * S_n) / N
  rate_beta_4 <- (alpha_4 * n_c * I_v * S_v) / N
  
  rate_phi_1 <- phi_1 * I_n
  rate_phi_2 <- phi_2 * I_v 
  
  rate_sigma_1 <- sigma_1 * I_n
  rate_sigma_2 <- sigma_2 * I_v
  
  rate_gamma <- gamma * S_n
  

  # Rate of any of the 9 reactions happening per unit of time
  lambda_tot <- rate_beta_1 + rate_beta_2 + rate_beta_3 + rate_beta_4 + rate_phi_1 + rate_phi_2 + rate_sigma_1 + rate_sigma_2 + rate_gamma
  # Time of the next reaction, initialized to the time of the first reaction
  t <- next_time(lambda_tot, 0)
  #print(paste("First sample time is: ", t))
  
  while (t <= t_tot) {
    #print(t)
    # For debugging purpose: checking that N stays constant
    # N <- n_S + n_I + n_R
    # print(t)
    # print(t_tot)
    # Determine which reaction is happening
    reac <- which_reaction_vac(rate_beta_1, rate_beta_2, rate_beta_3, rate_beta_4,
                               rate_phi_1, rate_phi_2,
                               rate_sigma_1, rate_sigma_2,
                               rate_gamma, 
                               lambda_tot)
    ##print(paste("Reaction is: ", reac))
    # Add that time to the reaction time array
    t_array <- c(t_array, t)
    if (reac == "beta 1") {
      # I_n + S_n -> 2I_n
      I_n = I_n + 1
      S_n = S_n - 1
    }
    else if (reac == "beta 2") {
      # I_n + S_v -> I_n + I_v
      I_v = I_v + 1
      S_v = S_v - 1
    }
    else if (reac == "beta 3") {
      # I_v + S_n -> I_v + I_n 
      I_n = I_n + 1
      S_n = S_n - 1
    }
    else if (reac == "beta 4") {
      # I_v + S_v -> 2I_v
      I_v = I_v + 1
      S_v = S_v - 1
    }
    
    else if (reac == "phi 1") {
      # I_n -> R
      I_n = I_n - 1
      R = R + 1
    }
    else if (reac == "phi 2") {
      # I_v -> R
      I_v = I_v - 1
      R = R + 1
    }
    
    else if (reac == "sigma 1") {
      # I_n -> S_n
      I_n = I_n - 1
      S_n = S_n + 1
    }
    else if (reac == "sigma 2") {
      # I_v -> S_v
      I_v = I_v - 1
      S_v = S_v + 1
    }
    # Last possible choice, reac == gamma
    else {
      # S_n -> S_v
      S_n = S_n - 1
      S_v = S_v + 1
      V <- S_v + I_v + 1
    }
    ## Update the rates
    
    rate_beta_1 <- (alpha_1 * n_c * I_n * S_n) / N
    rate_beta_2 <- (alpha_2 * n_c * I_n * S_v) / N
    rate_beta_3 <- (alpha_3 * n_c * I_v * S_n) / N
    rate_beta_4 <- (alpha_4 * n_c * I_v * S_v) / N
    
    rate_phi_1 <- phi_1 * I_n
    rate_phi_2 <- phi_2 * I_v 
    
    rate_sigma_1 <- sigma_1 * I_n
    rate_sigma_2 <- sigma_2 * I_v
    
    rate_gamma <- gamma * S_n
    
    
    # Rate of any of the 9 reactions happening per unit of time
    lambda_tot <- rate_beta_1 + rate_beta_2 + rate_beta_3 + rate_beta_4 + rate_phi_1 + rate_phi_2 + rate_sigma_1 + rate_sigma_2 + rate_gamma
    
    print(paste("Amount of infected people is: ", I_n))
    # Recompute the next time until a reaction
    t <- next_time(lambda_tot, t)
    # Update the population arrays
    S_array <- c(S_array, S_n + S_v)
    I_array <- c(I_array, I_n + I_v)
    R_array <- c(R_array, R)
    V_array <- c(V_array, V)
    
    ##print(paste("n_S is ", n_S))
    ##print(paste("n_I is ", n_I))
    ##print(paste("n_R is ", n_R))
  }
  
  x <- t_array
  y1 <- S_array
  y2 <- I_array
  y3 <- R_array
  y4 <- V_array
  # Create a data frame
  df <- data.frame(x = x, y1 = y1, y2 = y2, y3 = y3, y4 = y4)
  
  ggplot(df, aes(x = x)) +
    geom_line(aes(y = y1, color = "Susceptible")) +
    geom_line(aes(y = y2, color = "Infected")) +
    geom_line(aes(y = y3, color = "Recovered")) +
    geom_line(aes(y = y4, color = "Vaccinated")) +
    
    scale_x_continuous(limits = c(0, t_tot)) +
    scale_y_continuous(limits= c(0, N)) +
    labs(x = "Days", y = "Number of People",
         title = paste("With vaccines, initial people infected = ", n_I_init)) +
    scale_color_manual(values = c("red", "green", "blue", "purple")) +
    theme_minimal()
  
}

SIR_vaccination(100)
