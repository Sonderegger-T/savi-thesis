#H1 probability
q  <- 0.7 
#H0 probabiliry
p  <- 0.5    
#space of possible e-variables (approx)
eh <- seq(1, 1.99, by = 0.001) 

GRO <- q * log(eh) + (1 - q) * log(2-eh)

#max growth rate
max(GRO)

#Plotting
plot(eh, GRO, type = "l", 
        ylim = c(-0.15, 0.1), 
        lwd = 2, col = "navy",
        xlab = expression(e[H]), ylab = expression(E[0.7] * group("[", log ~ E(Y), "]")))
abline(h = 0, lty = 2)
abline(v = 1.4, lty=1,col="red")
abline(h=max(GRO), lty = 2,col="red")

legend("bottomleft",
       legend = c(expression(E[0.7] * group("[", log ~ E(Y), "]")),
                  expression(e[H]^"*" == 1.4),
                  "Max GRO",
                  "Zero baseline"),
       col    = c("navy", "red", "red", "black"),
       lty    = c(1, 1, 2, 2),
       lwd    = c(2, 1, 1, 1),
       cex    = 0.75,   
       bty    = "n")    


