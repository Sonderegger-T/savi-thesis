set.seed(2003)

#(I) discrete alternative setup (no clinically relevant effect size):
#theta1 <- numeric(4)
#theta1[1]<- 0.5
#theta1[2] <- 0.55
#theta1[3] <- 0.75
#theta1[4] <- 0.95

#(II) discrete alternative setup (with clinically relevant effect size):
#theta1 <- numeric(3)
#theta1[1]<- 0.55
#theta1[2] <- 0.75
#theta1[3] <- 0.95


#(III) continuous alternative setup (0.5,1):
#theta1<- seq(from=0.50001,to=0.99999,by=0.001)

#length of alternative
lengthT1 <- length(theta1)

#Calculating f(\theta) (GRO)
ftheta <- numeric(lengthT1)
for(i in 1:lengthT1){
  
  ftheta[i]<- (theta1[i])*log(theta1[i] /0.5)+(1-theta1[i])*log((1-theta1[i])/0.5)
  }

#vector of possible GRO e-variables
eval <- seq(from=1, to = 2, by= 0.001)
n<- length(eval)

#Function to calculate all possible combinations of REGROW
gtheta <- matrix(nrow=n,ncol=lengthT1)
for(i in 1:n){
  for (j in 1:lengthT1) {
    gtheta[i,j]= (theta1[j]*log(eval[i])+(1-theta1[j])*log(2-eval[i]))-ftheta[j]
    
  }
}

#finding the e_h value that minimizes regret
#First minimum of each row
minregretrow <- matrix(ncol=1,nrow=n)
for(i in 1:n){
  minregretrow[i] <- min(gtheta[i,])
}

#position of maximal minimal regret
index<- which.max(minregretrow)

#extracting e_h
REGROWe <- eval[index]

REGROWe

#Calculating expected logarithmic growth rate
exp_log_growth <-numeric(lengthT1)
for (j in 1:lengthT1) {
 exp_log_growth[j] <- theta1[j]*log(REGROWe)+(1-theta1[j])*log(2-REGROWe)
}


