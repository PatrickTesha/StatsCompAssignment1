library(ggplot2)
library(tidyverse)
library(nycflights13)
#---------Practical 1---------
#Question 1 + 2
data_1 <- airquality

#Checking which rows have missing values in the data set
data_1 <-  airquality

naRows <- c()
for (r in 1:nrow(data_1)){
  for (col in 1:ncol(data_1)){
    if (is.na(data_1[r, col])){
      naRows <- c(naRows, r)
      break
    }
  }
}
print(naRows)

#Data cleaning -- Removing rows which contain missing values.

data_clean <- data_1[-naRows, ]
head(data_clean)

#======Question 3======= 

working_data <- cars

y_dep <- working_data$dist
speed <- working_data$speed

x_ind <- cbind(1, speed)

beta_estimates <- solve(t(x_ind) %*% x_ind) %*% t(x_ind) %*% y_dep
print(beta_estimates)

#Comparing beta estimates from the lm() function

model_fit <- lm(dist ~ speed, data = cars)
summary(model_fit)


#========Day Four Questions=========

#========Question 4========

# Define x values
x <- seq(-2, 2, length.out = 2000)

# Define the function
y <- sin(x)

# Plot
plot(x, y,
     type = "l", col = 'red',
     main = "Plot of f(x) = sin(x)",
     xlab = "x",
     ylab = "sin(x)")

#========Question 5=========

#Reproducability of generated sample
set.seed(1)
n <- 1000
x <- sort(rt(n, df = 1))   # t(1) sample (sorted)

#Generate random values from a normal distribution
z <- sort(rnorm(2000))                    
idx <- round(((1:n) - 0.5)/n * length(z)) 
zq <- z[idx]


# --- 95% envelope from Normal simulation ---
B <- 2
sim <- replicate(B, sort(rnorm(n)))   
low <- apply(sim, 1, quantile, 0.025)
up  <- apply(sim, 1, quantile, 0.975)


plot(zq, x, pch = 16, cex = 0.5,
     xlab = "Normal quantiles (simulated)",
     ylab = "t(1) sample quantiles")
abline(0, 1, col = "red", lwd = 2)
lines(zq, low, col = "blue", lwd = 2)
lines(zq, up,  col = "blue", lwd = 2)


#=========Practical 4========

#View dataset
glimpse(flights)

#Filtering January data and performing statistical measures.

flights %>%
  filter(month==1) %>%    #Filtering January flights only
  group_by(carrier) %>%   #Grouping airlines by their codes
  summarise(
    mean_distance = mean(distance, na.rm = TRUE),
    sd_distance = sd(distance, na.rm = TRUE), 
    .groups = "drop") %>%
  arrange(mean_distance)

# Constructing a data frame with average departure delay for each carrier
flights %>%
  group_by(carrier, month) %>%
  summarise(avg_dep_delay = mean(dep_delay, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = carrier,      # Carriers become column headers
    values_from = avg_dep_delay # Fill with average departure delays
  )

# ========================================
# 5. Proportion: Delayed departure but on-time arrival
# ========================================

flights %>%
  filter(dep_delay > 0, arr_delay <= 0) %>%
  nrow() / nrow(flights)

#============Part 6.1===============

#Identify routes flown by more than 1 airline

multi_routes <- flights %>%
  group_by(origin, dest) %>%
  summarise(n_carriers = n_distinct(carrier), .groups = "drop") %>%
  filter(n_carriers > 1)
print("Routes with multiple airlines:")
multi_routes

#============Part 6.2===============

#Average arrival delay per airline per route + airline names

route_airlines <- flights %>%
  inner_join(multi_routes, by = c("origin", "dest")) %>%
  group_by(origin, dest, carrier) %>%
  summarise(avg_arr_delay = mean(arr_delay, na.rm = TRUE), .groups = "drop") %>%
  left_join(select(airlines, carrier, name), by = "carrier")

print("Avg arrival delays by route/airline:")
route_airlines

#============Part 6.3===============

#Finding best and worst airline performance per route they take
route_perf <- route_airlines %>%
  group_by(origin, dest) %>%
  summarise(
    best_carrier  = carrier[which.min(avg_arr_delay)],
    worst_carrier = carrier[which.max(avg_arr_delay)],
    best_delay  = min(avg_arr_delay),
    worst_delay = max(avg_arr_delay),
    diff = worst_delay - best_delay,
    .groups = "drop"
  )
print("Best/worst per route:")
route_perf %>% select(origin, dest, best_carrier, worst_carrier, diff)


#============Part 6.4===============

#Routes with greatest performance
worst_spread_route <- route_perf %>% slice_max(diff, n = 1)

top_route_carriers <- flights %>%
  filter(origin == worst_spread_route$origin[1],
         dest   == worst_spread_route$dest[1]) %>%
  left_join(airlines, by = "carrier") %>%
  group_by(carrier, name) %>%
  summarise(
    n_flights = n(),
    avg_arr_delay = mean(arr_delay, na.rm = TRUE),
    pct_cancelled = mean(is.na(arr_delay)) * 100,
    avg_distance = mean(distance, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_arr_delay))

top_route_carriers

# ======Step 6.5: Diagnose reason for worst spread (dynamic for top route)======
top_route_carriers <- flights %>%
  filter(
    origin == worst_spread_route$origin[1],   # Use actual top route
    dest == worst_spread_route$dest[1]
  ) %>%
  left_join(airlines, by = "carrier") %>%
  group_by(carrier, name) %>%
  summarise(
    n_flights = n(),                    # Sample size matters!
    avg_arr_delay = mean(arr_delay, na.rm = TRUE),
    pct_cancelled = mean(is.na(arr_delay)) * 100,  # Cancellation proxy
    avg_distance = mean(distance, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_arr_delay))           # Worst performers first

print("Why the difference? Detailed breakdown:")
top_route_carriers