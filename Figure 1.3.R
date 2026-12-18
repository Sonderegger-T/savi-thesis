set.seed(2003)

n_tosses <- 80
p0 <- 0.5           
q <- 0.7          
alpha_sig <- 0.05 
ville_threshold <- log(1 / alpha_sig) 

# Define Allocations
alpha_subopt <- 0.55  
alpha_star <- q      
alpha_over <- 0.95  

# Simulate Coin Tosses under Alternative Model
tosses <- rbinom(n_tosses, 1, q)

# Calculate Multipliers (oucome of the coin toos)
mult_pocket  <- ifelse(tosses == 1, (1 - alpha_subopt) + (alpha_subopt / p0), 1 - alpha_subopt)
mult_hedged  <- ifelse(tosses == 1, alpha_subopt / p0, (1 - alpha_subopt) / (1 - p0))
mult_kelly   <- ifelse(tosses == 1, alpha_star / p0, (1 - alpha_star) / (1 - p0))
mult_over    <- ifelse(tosses == 1, alpha_over / p0, (1 - alpha_over) / (1 - p0))

# Calculate Log-Wealth 
log_wealth_pocket <- cumsum(log(mult_pocket))
log_wealth_hedged <- cumsum(log(mult_hedged))
log_wealth_kelly  <- cumsum(log(mult_kelly))
log_wealth_over   <- cumsum(log(mult_over))

# Adjusting y-scale (readability)
y_min <- min(log_wealth_pocket, log_wealth_hedged, log_wealth_kelly, log_wealth_over)
y_max <- max(log_wealth_pocket, log_wealth_hedged, log_wealth_kelly, ville_threshold)

# Plot (Kelly Optimal)
plot(1:n_tosses, log_wealth_kelly, type="l", col="darkblue", lwd=2,
     ylim=c(y_min, y_max + 1),
     xlab="Number of Tosses (t)", ylab=expression(log(W[t])))

# Add other strategy lines
lines(1:n_tosses, log_wealth_hedged, col="darkgreen", lwd=1.5)
lines(1:n_tosses, log_wealth_pocket, col="darkorange", lwd=1.5)
lines(1:n_tosses, log_wealth_over, col="darkred", lwd=1.5)


# Add reference lines
abline(h=ville_threshold, col="red", lty=2, lwd=2) #Ville Threshold
abline(h=0, col="black", lty=2, lwd=2) 

#first crossing point
cp_kelly <- which(log_wealth_kelly >= ville_threshold)[1]
cp_hedged <- which(log_wealth_hedged >= ville_threshold)[1]
cp_pocket <- which(log_wealth_pocket >= ville_threshold)[1]
cp_over <- which(log_wealth_over >= ville_threshold)[1]
cp_all <- c(cp_kelly, cp_hedged, cp_pocket, cp_over)
print(cp_all)
# Add Legend
legend("bottomleft", 
       legend=c("Kelly-Optimal (0.7)", "Hedged (0.55)", "Pocket (0.55)", "Over-betting (0.95)"), 
       col=c("darkblue", "darkgreen", "darkorange", "darkred"), 
       lwd=2,bty="n", cex=0.9)


