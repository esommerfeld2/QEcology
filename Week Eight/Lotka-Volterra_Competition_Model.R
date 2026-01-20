###################################
# Lotka-Volterra Competition Model

###################################

library(deSolve)

#Define model parameters
params <- c(
  r1    = 2,    # Intrinsic growth rate of species 1
  r2    = 0.5,    # Intrinsic growth rate of species 2
  K1    = 100,    # Carrying capacity for species 1
  K2    = 100,    # Carrying capacity for species 2
  alpha = 0.5,   # Competition coefficient: effect of species 2 on species 1
  beta  = 0.5    # Competition coefficient: effect of species 1 on species 2
)

#Define initial conditions
initial_state <- c(
  N1 = 10,   # Starting abundance of species 1
  N2 = 10    # Starting abundance of species 2
)

#Define time steps for the simulation
time <- seq(0, 100, by = 0.1)  # from time 0 to 100, in increments of 0.1

#Define the competition model function
# The function must return the rate of change (dN1/dt, dN2/dt) for each species
comp_model <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    
    # Lotka-Volterra competition equations:
    # dN1/dt = r1 * N1 * (1 - (N1 + alpha*N2)/K1)
    # dN2/dt = r2 * N2 * (1 - (N2 + beta*N1)/K2)
    
    dN1 <- r1 * N1 * (1 - (N1 + alpha * N2) / K1)
    dN2 <- r2 * N2 * (1 - (N2 + beta * N1) / K2)
    
    # Return the rate of change
    list(c(dN1, dN2))
  })
}

#Run the simulation using ode() from deSolve
out <- ode(
  y = initial_state,       # Initial state (N1, N2)
  times = time,            # Time vector
  func = comp_model,       # Model function
  parms = params           # Parameters
)

# Convert output to a data frame for easy handling
out_df <- as.data.frame(out)

# Plot the results
# Species 1 and Species 2 vs. Time
plot(out_df$time, out_df$N1, type = "l", col = "blue",
     xlab = "Time", ylab = "Population Size",
     ylim = c(0, max(out_df$N1, out_df$N2)),
     main = "Lotka-Volterra Competition Model")
lines(out_df$time, out_df$N2, col = "red")

legend("topright", legend = c("Species 1", "Species 2"),
       col = c("blue", "red"), lty = 1, bty = "n")



###################
#Predator-prey
###################

# Define model parameters
params <- c(
  alpha = 1.0,   # Prey growth rate in the absence of predators
  beta  = 2,   # Predation rate coefficient (effect of predators on prey)
  delta = 0.075, # Conversion efficiency of prey into predator offspring
  gamma = 0.5    # Predator mortality rate in the absence of prey
)

# Define initial conditions
initial_state <- c(
  prey = 30,     # Initial prey population size
  predator = 40   # Initial predator population size
)

# Define the time steps for simulation
time <- seq(0, 200, by = 0.1)  # Simulate from time 0 to 200 in 1 increments

# Define the predator-prey model function
predprey_model <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Differential equations for predator-prey dynamics:
    # dprey/dt     = alpha * prey - beta * prey * predator
    # dpredator/dt = delta * prey * predator - gamma * predator
    dprey     <- alpha * prey - beta * prey * predator
    dpredator <- delta * prey * predator - gamma * predator
    list(c(dprey, dpredator))
  })
}

# Solve the system of differential equations
out <- ode(
  y = initial_state,   # Initial state vector
  times = time,        # Time vector
  func = predprey_model, # Model function
  parms = params       # Model parameters
)

# Convert the output to a data frame for easier plotting
out_df <- as.data.frame(out)

# Plot the results
# Plotting both prey and predator populations vs. time
plot(out_df$time, out_df$prey, type = "l", col = "blue",
     xlab = "Time", ylab = "Population Size",
     ylim = range(out_df[, c("prey", "predator")]),
     main = "Lotka-Volterra Predator-Prey Model")
lines(out_df$time, out_df$predator, col = "red")
legend("topright", legend = c("Prey", "Predator"),
       col = c("blue", "red"), lty = 1, bty = "n")


#This choice of paramters leads to periodic dynamics in which the prey population initially increases, leading to an abundance of food for the predators. The predators increase in response (lagging the prey population), eventually overwhelming the prey population, which crashes. This in turn causes the predators to crash, and the cycle repeats.