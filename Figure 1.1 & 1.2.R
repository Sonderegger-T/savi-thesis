#Only Hedge achieves positive growth (I)
p0 <- 0.7  
q  <- 0.5


#Pocket and Hedge achieve positive growth (II)
#p0 <- 0.5  
#q  <- 0.7

#Strategies
g_hedge  <- function(a) q * log(a / p0) + (1 - q) * log((1 - a) / (1 - p0))
g_pocket <- function(a) q * log(1 - a + a / p0) + (1 - q) * log(1 - a)

#allocation of capital (avoiding ruin)
a <- seq(0.01, 0.99, length.out = 500)

par(mar = c(5.0, 4.8, 1.5, 1.5))
plot(a, g_hedge(a), type = "l", lwd = 3.5, col = "darkblue",
     ylim = c(-0.35, 0.15),
     xlab = expression(bold(alpha)), ylab = expression(g(alpha)),
     cex.lab = 1.4, cex.axis = 1.1)
lines(a, g_pocket(a), lwd = 3, col = "darkorange", lty = 2)

# Black reference lines
abline(h = 0, lty = 2, lwd = 2.2, col = "black")
abline(v = q, lty = 3, lwd = 2.2, col = "black")

# Larger alpha* = q label (placed left when q < p0, right when q > p0 to avoid the orange curve)
text(q, -0.30, labels = expression(alpha^"*" == q),
     pos = ifelse(q < p0, 2, 4), offset = 0.5, col = "black", cex = 1.6)

legend("topleft", legend = c("Hedged", "Pocket"),
       col = c("darkblue", "darkorange"), lty = c(1, 2), lwd = 3,
       bty = "n", cex = 1.15)
