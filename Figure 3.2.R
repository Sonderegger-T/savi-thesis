set.seed(2003)

#e-variables
REGROWe<-1.545 #Theta1={0.55,0.75,0.95}
GROWe <- 1.1 

#Defining Theta=[0.55,0.95]
theta1 <- seq(from=0.55, to=0.95,by=0.001) 

#Functions:
#REGROW
f<- function(theta1){
  theta1*log(REGROWe)+(1-theta1)*log(2-REGROWe)
}
#GROW
g <- function(theta1){
  theta1*log(GROWe)+(1-theta1)*log(2-GROWe)
}

#Oracle Growth
h <- function(theta1) {
  theta1 * log(theta1 / 0.5) + (1 - theta1) * log((1 - theta1) / 0.5)
}


#Roots:
rootf <- uniroot(f,range(theta1))$root

#Plotting:
plot(theta1, f(theta1),
     xlab = expression(theta[1]),
     ylab = expression(E[theta[1]] * "[" * log(E) * "]"),
     type = "l",
     ylim = c(-0.13, 0.52))
lines(theta1,g(theta1),col="darkgrey")
lines(theta1,h(theta1),col="darkblue")

abline(h = 0, lty = 2, col = "black")

abline(v=rootf,lty=2,col="orange")

legend("topleft",
       legend = c(expression(E[theta[1]] * "[" * logE[plain(REGROW)] * "]"), expression(E[theta[1]] * "[" * logE[plain(GROW)] * "]"), "Zero growth", "Point of Strong evidence", expression("Oracle growth " * f(theta[1]))),
       col = c("black", "darkgrey", "black", "orange","darkblue"),
       lty = c(1, 1, 2, 2),
       lwd = c(2, 2, 1, 1),
       y.intersp = 1.4,
       bty       = "n")

axis(side = 1, at = rootf, labels = "0.644")
axis(side = 1, at = 0.55,labels = "0.55")


