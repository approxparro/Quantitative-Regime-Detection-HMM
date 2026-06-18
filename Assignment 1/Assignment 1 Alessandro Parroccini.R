

# Preliminaries -----------------------------------------------------------
library(readxl)
library(xts)
library(PerformanceAnalytics)

filepath <- "C:/Users/aparr/Documents/Investments/ASSIGNMENT 1/Assignment data.xlsx"

db_jpy <- read_xlsx(filepath, sheet = "JPY")

# Columns selection
db_selection <- db_jpy[-1, c(1, 7, 73)]


# What variable I'll be using:
# Equity ID: 7
# Bond ID: 73
# Currency: JPY

# Conversion

colnames(db_selection) <- c("date","msci","bond")

db_selection$msci <- as.numeric(db_selection$msci)

db_selection$bond <- as.numeric(db_selection$bond)

str(db_selection$msci) ; str(db_selection$bond)

# Point 1 -----------------------------------------------------------------

# Point 1 a ---------------------------------------------------------------
# Computing simple returns of a Portfolio that balances the end of each month

# Computing the Simple Returns - msci

R_msci_i <- db_selection$msci


# Normalization of MSCI to 1 for better interpretations of the outcomes
R_msci_i <- (R_msci_i/R_msci_i[1]) * 1

nobs <- length(R_msci_i) # 433 in total

# Computing the Returns
R_msci <- R_msci_i[-1]/R_msci_i[-nobs] - 1

head(R_msci_i)
head(R_msci)

# Creating the dataframe that is going to host the ts of both returns
R <- data.frame(Date = db_selection[-1,1]) 

R[,2] <- R_msci

# Computing the Simple Returns - bond

R_bond_i <- as.numeric(db_selection$bond)

# Normalizing to 1
R_bond_i <- (R_bond_i/R_bond_i[1]) * 1

# Computing the returns  
R_bond <- R_bond_i[-1]/R_bond_i[-nobs] - 1

head(R_bond_i)
head(R_bond)

R[,3] <- R_bond 


# Converting our returns dataframe into xts
R.xts <- as.xts(R)
colnames(R.xts) <- c("msci","bond")


# Computing PTF returns of a 60/40 ptf, monthly rebalance  

w <- c(0.6,0.4)

R_ptf <- Return.portfolio(R.xts, weight=w, wealth.index = FALSE, rebalance_on = "months")

# Point 1 b ----------------------------------------------------------------

# Computing the Indexes of the PTF

R_total <- cbind(R_ptf, R.xts[,1], R.xts[,2])

chart.CumReturns(R_total , wealth.index = TRUE, main = "Wealth indices",
                 legend.loc = "topleft", ylim = c(0, 10))



# Point 1 c ----------------------------------------------------------------

# Proposing summary Statistics

table.Stats(R_ptf)
table.Stats(R.xts[,1])
table.Stats(R.xts[,2])


# Exercise 2 --------------------------------------------------------------
# Exercise 2.1  ---------------------------------------------------------------


# Defining the sequence of the years
H <- seq(1, 30, by = 1)

# Defining the log Gross Returns
r_ptf <- log(1 + R_ptf) # = r (log returns), which follows a normal distribution

# Estimating the parameters for the Distribution
mu <- mean(r_ptf)   
sigma <- sd(r_ptf)  

# Declaring the matrix that will host the simulated sample
Rt <- matrix(nrow = 10000, ncol = length(H))

# Simulating one sample per year
for (i in 1:length(H)) {
  mu_H <- 12 * H[i] * mu  # Annualized mean
  sigma_H <- sqrt(12 * H[i]) * sigma  # annualized sd
  
  Rt[, i] <- rnorm(10000, mean = mu_H, sd = sigma_H)  # 10000 units for each year normally distribuited
}

tail(Rt)



Rt_gross <- exp(Rt) # Converting the log returns into gross returns

Rt_net <- Rt_gross  - 1 # Converting into net returns

# Computing the means

Rt_means <- colMeans(Rt_net)

Rt_means_ts <- ts(Rt_means, start = 2025)

# Computing the medians

Rt_median <- apply(Rt_net, MARGIN = 2, FUN = median)

Rt_median_ts <- ts(Rt_median, start = 2025)


# Computing the first and thirdquartile

Rt_qrt <- apply(Rt_net, MARGIN = 2, FUN = quantile, probs = c(0.25,0.75))

Rt_qrt_ts <- ts(Rt_qrt, start = 2025)

firstqrt <- Rt_qrt_ts[1,]

thirdqrt <- Rt_qrt_ts[2,]


# Computing the Standard Deviation

Rt_sd <- apply(Rt_net, MARGIN = 2, FUN = sd)

Rt_sd_ts <- ts(Rt_sd, start = 2025)


# Computing the Negative Returns Probabilities

Rt_negret <- apply(Rt_net, MARGIN = 2, FUN = function(x) mean(x < 0))

Rt_negret_ts <- ts(Rt_negret, start = 2025)


# Plotting alltogether the results
plot(Rt_means_ts, lwd=4, col=2 )
lines(Rt_median_ts, lwd=4, col=3 )
lines(ts(firstqrt, start=2025), lwd=4, col=4, lty=2) 
lines(ts(thirdqrt, start=2025), lwd=4, col=5, lty=2) 

legend("topleft", legend=c("Mean", "Median", "Q1", "Q3"), col=c(2,3,4,5), lwd=2, lty=c(1,1,2,2))

plot(Rt_negret_ts, lwd=4, col=2, ylab="Probability of Negative Returns" )


# Exercise 3 --------------------------------------------------------------


# Exercise 3.1 ------------------------------------------------------------


# Assigning the weights
w0 <- c(0.3,0.7)
w1 <- c(0.4,0.6)
w2 <- c(0.5,0.5)
w3 <- c(0.6,0.4)
w4 <- c(0.7,0.3)

# Horizons of Interests
H <- c(1,5,10,20,30)
B <- 10000

# Computing portfolio returns for each strategy, monthly rebalanced

PTF0 <- Return.portfolio(R.xts, weight=w0, wealth.index = FALSE, rebalance_on = "months")

PTF1 <- Return.portfolio(R.xts, weight=w1, wealth.index = FALSE, rebalance_on = "months")

PTF2 <- Return.portfolio(R.xts, weight=w2, wealth.index = FALSE, rebalance_on = "months")

PTF3 <- Return.portfolio(R.xts, weight=w3, wealth.index = FALSE, rebalance_on = "months")

PTF4 <- Return.portfolio(R.xts, weight=w4, wealth.index = FALSE, rebalance_on = "months")

# Bootstrap simulation

bootstrap_wH <- function(B, PTF, H) { 
  # Declaration of the matrix that will contain the Ending wealth output
  wH_matrix <- matrix(nrow = B, ncol = length(H))
  
  #* For cycle over 2 dimension:
  #* Temporal dimension, we will sample for each of the 5 different period
  #* And we will repeat the sampling process for 10.000 times
  for(i in 1:length(H)) {  
    for (b in 1:B) {    
      
#* For each iteration, the sampling procedure selects a number of return observations 
#* proportional to the investment horizon. Specifically, it samples H * 12 returns, 
#* which corresponds to the number of months in the given horizon H. 
#* This ensures that the simulated returns properly reflect 
#* the length of the investment period. 
      sample_r <- sample(PTF, size = H[i] * 12, replace = TRUE)   

#* As second step we are plugging in the sampled return in order to obtain
#* the ending wealth from each period, starting from an initial investment of 100
      wH_matrix[b, i] <- 100 * prod(1 + sample_r) 
    }
  }
  # The output of the function will be a matrix containing for each period an
  # empirical distribution of ending wealth.
  return(wH_matrix)
}

B <- 10000 
H <- c(1, 5, 10, 20, 30)  
years <- 2025 + H   

# Applying the bootstrap function over the return data of the 5 different portfolios 
wH_PTF0 <- bootstrap_wH(B=B, PTF=PTF0, H=H)

wH_PTF1 <- bootstrap_wH(B=B, PTF=PTF1, H=H)

wH_PTF2 <- bootstrap_wH(B=B, PTF=PTF2, H=H)

wH_PTF3 <- bootstrap_wH(B=B, PTF=PTF3, H=H)

wH_PTF4 <- bootstrap_wH(B=B, PTF=PTF4, H=H)



# Exercise 3.2.a ----------------------------------------------------------


mean_PTF0 <- colMeans(wH_PTF0)

mean_PTF1 <- colMeans(wH_PTF1)

mean_PTF2 <- colMeans(wH_PTF2)

mean_PTF3 <- colMeans(wH_PTF3)

mean_PTF4 <- colMeans(wH_PTF4)

years <- 2025 + H   

plot(years, mean_PTF0, type="o", pch=16, col="blue", lwd=4, 
     xlab="Time", ylab="Mean Ending Wealth", main="Evolution of Mean Wealth", ylim=c(0, 1000) )
lines(years, mean_PTF1, type="o", pch=16, col="red", lwd=4)
lines(years, mean_PTF2, type="o", pch=16, col="lightblue", lwd=4)
lines(years, mean_PTF3, type="o", pch=16, col="lightgreen", lwd=4)
lines(years, mean_PTF4, type="o", pch=16, col="salmon", lwd=4)

legend("topleft", legend=c("PTF0 30/70", "PTF1 40/60","PTF2 50/50", "PTF3 60/40", "PTF4 70/30"), col=c("blue", "red","lightblue", "lightgreen", "salmon"), 
       lwd=2, pch=16)

# Exercise 3.2.b ----------------------------------------------------------

median_PTF0 <- apply(wH_PTF0, MARGIN = 2, FUN = median)

median_PTF1 <- apply(wH_PTF1, MARGIN = 2, FUN = median)

median_PTF2 <- apply(wH_PTF2, MARGIN = 2, FUN = median)

median_PTF3 <- apply(wH_PTF3, MARGIN = 2, FUN = median)

median_PTF4 <- apply(wH_PTF4, MARGIN = 2, FUN = median)

plot(years, median_PTF0, type="o", pch=16, col="blue", lwd=4, 
     xlab="Time", ylab="Median Ending Wealth", main="Evolution of Median Wealth", ylim=c(0, 1000) )
lines(years, median_PTF1, type="o", pch=16, col="red", lwd=4)
lines(years, median_PTF2, type="o", pch=16, col="lightblue", lwd=4)
lines(years, median_PTF3, type="o", pch=16, col="lightgreen", lwd=4)
lines(years, median_PTF4, type="o", pch=16, col="salmon", lwd=4)

legend("topleft", legend=c("PTF0 30/70", "PTF1 40/60","PTF2 50/50", "PTF3 60/40", "PTF4 70/30"), col=c("blue", "red","lightblue", "lightgreen", "salmon"), 
       lwd=2, pch=16)

# Exercise 3.2.c ----------------------------------------------------------


negretp_PTF0 <- apply(wH_PTF0, MARGIN = 2, FUN = function(x) mean(x < 100))

negretp_PTF1 <- apply(wH_PTF1, MARGIN = 2, FUN = function(x) mean(x < 100))

negretp_PTF2 <- apply(wH_PTF2, MARGIN = 2, FUN = function(x) mean(x < 100))

negretp_PTF3 <- apply(wH_PTF3, MARGIN = 2, FUN = function(x) mean(x < 100))

negretp_PTF4 <- apply(wH_PTF4, MARGIN = 2, FUN = function(x) mean(x < 100))

plot(years, negretp_PTF0, type="o", pch=16, col="blue", lwd=2, 
     xlab="Time", ylab="Probability of negative returns", main="Evolution of Loss Probability Across Periods", ylim=c(0, 0.4) )
lines(years, negretp_PTF1, type="o", pch=16, col="red", lwd=2)
lines(years, negretp_PTF2, type="o", pch=16, col="violet", lwd=2)
lines(years, negretp_PTF3, type="o", pch=16, col="lightgreen", lwd=4)
lines(years, negretp_PTF4, type="o", pch=16, col="salmon", lwd=4)

legend("topright", legend=c("PTF0 30/70", "PTF1 40/60","PTF2 50/50", "PTF3 60/40", "PTF4 70/30"), col=c("blue", "red","violet", "lightgreen", "salmon"), 
       lwd=2, pch=16)

# Exercise 3.2.d ----------------------------------------------------------

lessmean_PTF0 <- apply(wH_PTF0, MARGIN = 2, FUN = function(x) mean(x < mean_PTF0))

lessmean_PTF1 <- apply(wH_PTF1, MARGIN = 2, FUN = function(x) mean(x < mean_PTF1))

lessmean_PTF2 <- apply(wH_PTF2, MARGIN = 2, FUN = function(x) mean(x < mean_PTF2))

lessmean_PTF3 <- apply(wH_PTF3, MARGIN = 2, FUN = function(x) mean(x < mean_PTF3))

lessmean_PTF4 <- apply(wH_PTF4, MARGIN = 2, FUN = function(x) mean(x < mean_PTF4))

plot(years, lessmean_PTF0, type="o", pch=16, col="blue", lwd=2, 
     xlab="Time", ylab="Probability of underperforming the mean returns", main="Evolution of the underperformance Probability across periods", ylim=c(0.2,1) )
lines(years, lessmean_PTF1, type="o", pch=16, col="red", lwd=2)
lines(years, lessmean_PTF2, type="o", pch=16, col="lightblue", lwd=2)
lines(years, lessmean_PTF3, type="o", pch=16, col="lightgreen", lwd=2)
lines(years, lessmean_PTF4, type="o", pch=16, col="salmon", lwd=3)

legend("topright", legend=c("PTF0 30/70", "PTF1 40/60","PTF2 50/50", "PTF3 60/40", "PTF4 70/30"), col=c("blue", "red","lightblue", "lightgreen", "salmon"), 
       lwd=2, pch=16)


# Exercise 3.3 ------------------------------------------------------------

# Similiarly to before we are creating empirical distributions, but in this case of returns

#* Since we are provided of monthly data, at each draw the return will be annualized 
#* in order to be consistent with the later computation, making us able to take into
#* account even the Horizon dimension of the matter.


bootstrap_R <- function(B, PTF, H) { 
  R_matrix <- matrix(nrow = B, ncol = length(H))  
  
  for(i in 1:length(H)) {  
    for (b in 1:B) {    
      sampled_returns <- sample(PTF, size = H[i] * 12, replace = TRUE)
      
      annual_return <- prod(1 + sampled_returns) - 1  
      #* Annualization of the returns 

      R_matrix[b, i] <- annual_return
    }
  }
  
  # The final output is a matrix which contains 5 empirical distributions of 
  # annualized returns at five different periods.
  return(R_matrix)  
}




# Applying the function to our five different portfolios
R_PTF0 <- bootstrap_R(B=B, PTF=PTF0, H=H) 

R_PTF1 <- bootstrap_R(B=B, PTF=PTF1, H=H)

R_PTF2 <- bootstrap_R(B=B, PTF=PTF2, H=H)

R_PTF3 <- bootstrap_R(B=B, PTF=PTF3, H=H)

R_PTF4 <- bootstrap_R(B=B, PTF=PTF4, H=H)

#* We will now deploy our distribution for the computation of the Certainty Equivalent
#* in order to take the most coherent decision according to the given risk appetite
#* of the investors.

powerUf <- function(R, alpha) {
  
  # Ensures 1+R remains coherent, cannot lose more than what you invest
  R[R < -0.99] <- -0.99  
  
  # Computing our Utility operator through the Power Utility Function Framework
  U <- ((1 + R)^(1 - alpha)) / (1 - alpha)
  
  # Computing the Mean Utility of our Power Utility Function
  U_bar <- colMeans(U, na.rm = TRUE)
  
  #* Computing the Inverse function our Utility operator in function of the average Utility
  #* in order to obtain the Gross Certain Equivalent value of our choice 
  CE_gross <- ((U_bar*(1 - alpha))^(1 / (1 - alpha))) 
  
  # Proposing the net Certain Equivalent of our choice
  CE <- CE_gross - 1
  return(CE)
}

# Compute CE for each portfolio with the alpha = 2
CE_PTF0_2 <- powerUf(R=R_PTF0, alpha=2)

CE_PTF1_2 <- powerUf(R=R_PTF1, alpha=2)

CE_PTF2_2 <- powerUf(R=R_PTF2, alpha=2)

CE_PTF3_2 <- powerUf(R=R_PTF3, alpha=2)

CE_PTF4_2 <- powerUf(R=R_PTF4, alpha=2)

# Printing the results
list(
  PTF0 = CE_PTF0_2,
  PTF1 = CE_PTF1_2,
  PTF2 = CE_PTF2_2,
  PTF3 = CE_PTF3_2,
  PTF4 = CE_PTF4_2
)


# Exercise 3.4 ------------------------------------------------------------

# Here we will propose the exact same analysis but with an investor that has 
# an higher risk aversion with alpha = 4

CE_PTF0_4 <- powerUf(R=R_PTF0, alpha=4)

CE_PTF1_4 <- powerUf(R=R_PTF1, alpha=4)

CE_PTF2_4 <- powerUf(R=R_PTF2, alpha=4)

CE_PTF3_4 <- powerUf(R=R_PTF3, alpha=4)

CE_PTF4_4 <- powerUf(R=R_PTF4, alpha=4)

# Printing the results
list(
  PTF0 = CE_PTF0_4,
  PTF1 = CE_PTF1_4,
  PTF2 = CE_PTF2_4,
  PTF3 = CE_PTF3_4,
  PTF4 = CE_PTF4_4
)


