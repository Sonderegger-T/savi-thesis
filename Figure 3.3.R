par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.5, 1))

# Wealth Process (q = 0.6):
q <- 0.6
#number of tosses
n <- 1:210 

# GROW (values taken from thesis)
GROWe <- 1.1
E_log_growthrate_GROW <- q * log(GROWe) + (1 - q) * log(2 - GROWe)
WealthProc_GROW <- exp(n * E_log_growthrate_GROW)

# REGROW(values taken from thesis)
REGROWe <- 1.545
E_log_growthrate_REGROW <- q * log(REGROWe) + (1 - q) * log(2 - REGROWe)
WealthProc_REGROW <- exp(n * E_log_growthrate_REGROW)

# GRO (Oracle)
GROe <- q / 0.5
E_log_growthrate_GRO <- q * log(GROe) + (1 - q) * log(2 - GROe)
WealthProc_GRO <- exp(n * E_log_growthrate_GRO)

# Plotting:
plot(x = n, y = WealthProc_GROW, type = "l", ylim = c(0, 30),
     xlab = "Toss (n)", ylab = expression("Wealth process (" * W[n] == e^{n %.% E * "[" * log ~ E^"*" * "]"} * ")"), main = "q = 0.6")
lines(x = n, y = WealthProc_REGROW, type = "l", col = "darkblue")
lines(x = n, y = WealthProc_GRO, type = "l", col = "dodgerblue")

abline(h = 20, col = "red", lty = 3) # 1 / alpha = 20 threshold
legend("topleft",
       legend = c("GROW (1.1)", "REGROW (1.545)", "GRO (Oracle)", "Threshold (1/alpha = 20)"),
       col = c("black", "darkblue", "dodgerblue", "red"), 
       lty = c(1, 1, 1, 3), bty = "n")

# ----------------------
# Wealth Process (q = 0.9):
q <- 0.9
#number of tosses
n2 <- 1:43

# GROW
GROWe <- 1.1
E_log_growthrate_GROW <- q * log(GROWe) + (1 - q) * log(2 - GROWe)
WealthProc_GROW <- exp(n2 * E_log_growthrate_GROW)

# REGROW
REGROWe <- 1.545
E_log_growthrate_REGROW <- q * log(REGROWe) + (1 - q) * log(2 - REGROWe)
WealthProc_REGROW <- exp(n2 * E_log_growthrate_REGROW)

# GRO (Oracle)
GROe <- q / 0.5
E_log_growthrate_GRO <- q * log(GROe) + (1 - q) * log(2 - GROe)
WealthProc_GRO <- exp(n2 * E_log_growthrate_GRO)

# Plotting:
plot(x = n2, y = WealthProc_GROW, type = "l", ylim = c(0, 30),
     xlab = "Toss (n)", ylab = expression("Wealth process (" * W[n] == e^{n %.% E * "[" * log ~ E^"*" * "]"} * ")"), main = "q = 0.9")
lines(x = n2, y = WealthProc_REGROW, type = "l", col = "darkblue")
lines(x = n2, y = WealthProc_GRO, type = "l", col = "dodgerblue")

abline(h = 20, col = "red", lty = 3) # 1 / alpha = 20 threshold (Ville)
