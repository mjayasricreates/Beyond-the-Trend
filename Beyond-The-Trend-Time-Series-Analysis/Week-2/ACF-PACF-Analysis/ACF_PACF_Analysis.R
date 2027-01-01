#STEP 1: LOAD THE DATASET
data("AirPassengers")

# STEP 2: EXPLORE THE DATA
head(AirPassengers)
length(AirPassengers)
#starting and ending years.
start(AirPassengers)
end(AirPassengers)

#frequency of observations.
frequency(AirPassengers)

#information.
summary(AirPassengers)

# STEP 3: VISUALISE THE TIME SERIES
# Plot the data.
plot(AirPassengers,main = "Monthly Airline Passengers (1949-1960)",xlab = "Year",ylab = "Number of Passengers (Thousands)",col = "steelblue",lwd = 2)

# STEP 4: AUTOCORRELATION FUNCTION (ACF)
acf(AirPassengers,lag.max = 36,main = "ACF - Airline Passenger Data",col = "steelblue",lwd = 2)

# STEP 5: PARTIAL AUTOCORRELATION FUNCTION (PACF)
pacf(AirPassengers,lag.max = 36,main = "PACF - Airline Passenger Data",col = "darkorange",lwd = 2)
