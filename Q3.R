library(xts)


# Crypto prices csv path.
prices <- read.csv("/Users/stepanpelc/Library/CloudStorage/OneDrive-MiddlesexUniversity/Lessons/2nd Year/Data Analysis for Enterprice Modelling/Coursework 1/Data/crypto-prices.csv")

# Converting into time series format.
prices <- as.xts(prices[,-1], order.by = as.Date(prices[,1]))

head(prices)


# ==========
# Question 1
# ==========

# Converting NA values.
prices <- na.locf(prices, fromLast = TRUE)

head(prices[,c("BTCGBP", "BTCUSD", "ETHBTC", "XMRBTC")])



# ==========
# Question 2
# ==========

# Converting the prices into log returns.
log.returns <- diff.xts(prices, lag = 1, log = TRUE, na.pad = FALSE)

head(log.returns[,c("BTCGBP", "BTCUSD", "ETHBTC", "XMRBTC")])



# ==========
# Question 3
# ==========

# Plotting prices of some currency pairs.
plot(prices$BTCGBP, col = "blue", main = "BTCGBP prices")
plot(prices$BTCUSD, col = "blue", main = "BTCUSD prices")
plot(prices$ETHBTC, col = "blue", main = "ETHBTC prices")
plot(prices$XMRBTC, col = "blue", main = "XMRBTC prices")

# Plotting log-returns of the same pairs.
plot(log.returns$BTCGBP, col = "darkgreen", main = "BTCGBP log-returns")
plot(log.returns$BTCUSD, col = "darkgreen", main = "BTCUSD log-returns")
plot(log.returns$ETHBTC, col = "darkgreen", main = "ETHBTC log-returns")
plot(log.returns$XMRBTC, col = "darkgreen", main = "XMRBTC log-returns")










