library(MASS)
library(ggplot2)
library(coda)

#----------------------------------------------------------------------#
#  Review of beta and binomial distributions
#----------------------------------------------------------------------#
# beta distribution: continuous, (0,1)
# P(X=0.3) =0
# P(X<0.3)
pbeta(0.3, shape1=2,shape=3)

# shape of beta(2,10) distribution
# mean = 2/12
curve(dbeta(x,shape1=2,shape2=10))

# density function
dbeta(0.2, shape1=2,shape2=10)
dbeta(0.8, shape1=2,shape2=10)
dbeta(1.2, shape1=2,shape2=10)


# binomial: discrete, 0,1,..,n
# P(X=5)
dbinom(5, size=20, prob=0.3)
dbinom(35, size=20, prob=0.3)

# P(X<5) = P(X<=4)
pbinom(4, size=20, prob=0.3)



# bayesian updating
curve(dbeta(x,1,1))

# get one head
curve(dbeta(x,2,1))

# get one head
curve(dbeta(x,3,1))

# get one tail
curve(dbeta(x,3,2))

# out of 3 flips, I got 2 heads
# data: p-hat= 2/3 = 0.677
# prior mean = 0.5
# posterior mean = 3/5 = 0.6
# Posterior is a compromise between data and the prior



curve(dbeta(x,4.8,5.2))
curve(dbeta(x,80+4.8+20,80+5.2+0))


par(mfrow=c(2,2))
curve(dbeta(x,3,2),main='prior')
curve(dbeta(x,3,3),main='one tail')
curve(dbeta(x,4,3),main='one head')
curve(dbeta(x,4,4),main='one tail')


curve(dbeta(x,10020,10000),main='strong belief of fair coin')



#----------------------------------------------------------------------#
#  Beta-binomial model for estimating p = P(field goal)
#----------------------------------------------------------------------#
#### initialization and global constants
NCHAIN <- 10000   #number of updates
BURNIN <- 2000 #burn-in length

result <- rep(NA,NCHAIN)
proposal.vector <- rep(NA,NCHAIN)

result[1] <- 0.1  #initial value of p
prop.sd <- 0.01 #sd for normal proposal

#data
data.success <- 80  #number of successes
data.trial <- 160 #number of trails

#beta prior parameters
prior.alpha <- 4.8  
prior.beta <- 5.2


#----------------------#
#  visualize prior vs posterior
#  (posterior can be obtained without MCMC)
#----------------------#
curve(dbeta(x,shape1=prior.alpha+data.success,
            shape2=(prior.beta+data.trial-data.success)),
      col='red',lwd=2,  xlab='chance of making a field goal',
      yaxt='n',ylab=NA)
curve(dbeta(x, shape1=prior.alpha, shape2=prior.beta),
      main='prior',add=T,col='darkblue')
legend('topright',
       legend=c('prior','posterior'),
       col=c('darkblue','red'),lty = c(1,1))



#----------------------#
#  run MCMC
#----------------------#

#### update
for(m in 1:(NCHAIN-1)){
  current <- result[m]
  proposal <- rnorm(1,mean=current,sd=prop.sd)
  proposal.vector[m+1] <- proposal  #save the proposed values for plotting
  
  if(proposal>1 || proposal<0){
    acc.rate <- 0
  }else{
    a <- dbinom(x=data.success,size=data.trial,prob=proposal)*dbeta(proposal,shape1=prior.alpha,shape2=prior.beta) 
    b <- dbinom(x=data.success,size=data.trial,prob=current)*dbeta(current,shape1=prior.alpha,shape2=prior.beta)
    acc.rate <- min(1,a/b)
  }
  
  if(runif(1)<acc.rate){
    result[m+1] <- proposal
  }else{
    result[m+1] <- current
  }
}


#----------------------#
# visualizing results
#----------------------#

# Trace plot for the first 20 updates
plot(result[1:20],type='b',
     main='first 20 MCMC updates',
     xlab=NA,ylab=NA,
     xaxt='n',yaxt='n',
     ylim=c(-1,2),
     col='darkblue',
     pch=16)
axis(2, at=seq(0,1,by=0.1),labels=seq(0,1,by=0.1),col.axis="black",las=2)
points(proposal.vector[1:20],
       type='b',
       col='orange',
       pch=1,
       lty='dotted')
legend("topleft",
       col=c("darkblue","orange"),
       lty=c('solid','dotted'),
       pch=c(16,1),
       legend=c("Current","Proposal"),
       bty='n')



# Trace plot
plot(result,type='l',
     main=paste(NCHAIN,'MCMC updates'),
     ylim=c(0,1),
     pch=16,
     col='darkblue')



# Histogram of posterior
result.keep <- result[(BURNIN+1):NCHAIN]
hist(result.keep,main='Histogram after burn-in',
     col='royalblue',probability = T,xlim=c(0,1),nclass=20,
     xlab='chance of making a field goal')

curve(dbeta(x,shape1=prior.alpha+data.success,
            shape2=(prior.beta+data.trial-data.success)),
      add=T,col='red',lwd=2)


#----------------------#
# diagnostics using coda package
#----------------------#
plot(mcmc(result))
rejectionRate(mcmc(result))
autocorr.plot(mcmc(result))

effectiveSize(mcmc(result))

summary(mcmc(result.keep))
HPDinterval(mcmc(result.keep))






#----------------------------------------------------------------------#
#  MCMC for (p1,p2) in basketball example
logit <- function(x) log(x / (1 - x))
inv_logit <- function(x) exp(x) / (1 + exp(x))
#----------------------------------------------------------------------#

# prior
p_mu <- c(0.48,0.35)   
std <- c(0.2,0.3)
correlation <- 0.7

#----------------------#
# visualize prior
#----------------------#
bivn <- mvrnorm(10000, 
             mu=logit(p_mu),
             Sigma=diag(std)%*%matrix(c(1, correlation, correlation,1),nrow=2) %*%diag(std) ) 
simdata <- data.frame(p1=inv_logit(bivn)[,1], p2=inv_logit(bivn)[,2])

ggplot(data=simdata) +
  stat_density2d(aes(x=p1,y=p2,fill=after_stat(density)),geom='tile',contour=F,n=100) +
  labs(x = "chance of making 2-pointer",
       y = "chance of making 3-pointer") +
  scale_fill_gradient(low="aliceblue", high="blue")+
  theme_minimal() +
  ggtitle(paste0('std=(', paste(std,collapse=','),'); correlation=', correlation)) + 
  coord_cartesian(xlim=c(0,1), ylim=c(0,1))


#----------------------#
# data and constants
#----------------------#

p1n <- 123 # 2-point field goals made
p1total <- 239 # 2-point field goals attempted
p2n <- 28 # 3-point field goals made
p2total <- 73 # 3-point field goals attempted

NCHAIN <- 50000   #number of updates
BURNIN <- 10000  #burn in length


#----------------------#
# run MCMC
#----------------------#
# initialize
result <- rbind(rep(NA,NCHAIN),rep(NA,NCHAIN))
proposal.vector <- rbind(rep(NA,NCHAIN),rep(NA,NCHAIN))
result[,1] <- c(logit(0.1),logit(0.1))  #initial value of the parameter

# update
for(m in 1:(NCHAIN-1)){
  current <- result[,m]
  proposal <- mvrnorm(1, mu=logit(p_mu),Sigma=diag(std)%*%matrix(c(1, correlation, correlation,1),nrow=2) %*%diag(std)) 
  proposal.vector[,m+1] <- proposal  #save the proposed values for plotting
  
  a <- log(dbinom(x=p1n,size=p1total,prob=inv_logit(proposal[1]))) + 
    log(dbinom(x=p2n,size=p2total,prob=inv_logit(proposal[2])))
  b <- log(dbinom(x=p1n,size=p1total,prob=inv_logit(current[1]))) + 
    log(dbinom(x=p2n,size=p2total,prob=inv_logit(current[2])))
  acc.rate <- min(1,exp(a-b))
  
  if(runif(1)<acc.rate){
    result[,m+1] <- proposal
  }else{
    result[,m+1] <- current
  }
}

# result
resultdf <- data.frame(p1=inv_logit(result[1,]),
                    p2=inv_logit(result[2,]),
                    prop1=inv_logit(proposal.vector[1,]),
                    prop2=inv_logit(proposal.vector[2,]))

#----------------------#
# 2D trace plots
#----------------------#
ggplot(resultdf)+
  geom_line(aes(x=p1,y=p2),alpha=0.3,lwd=0.1)+
  annotate("point", x=resultdf$p1[1], y=resultdf$p2[1], color='red',size=2)+
  ylim(0,1)+
  xlim(0,1)+
  theme_minimal() +
  labs(x = "",
       y = "") +
  ggtitle('2D trace')


#----------------------#
# Posterior heatmap
#----------------------#
ggplot(data=resultdf) +
  stat_density2d(aes(x=p1,y=p2,fill=after_stat(density)),geom='tile',contour=F,n=100) +
  labs(x = "chance of making 2-pointer",
       y = "chance of making 3-pointer") +
  scale_fill_gradient(low="aliceblue", high="blue")+
  theme_minimal() +
  ggtitle('Posterior') + 
  coord_cartesian(xlim=c(0,1), ylim=c(0,1)) +
  annotate(geom="point", x=p1n/p1total, y=p2n/p2total, col='black',pch=8,size=1) +
  annotate(geom="text", x=p1n/p1total+0.1, y=p2n/p2total+0.1, label="observed performance",color="black",size=3)



#----------------------#
# Plots and diagnostics using coda
#----------------------#
resultdf <- data.frame(p1=inv_logit(result[1,]),
                    p2=inv_logit(result[2,]))
resultdf.keep <- data.frame(p1=inv_logit(result[1,(BURNIN+1):NCHAIN]),
                         p2=inv_logit(result[2,(BURNIN+1):NCHAIN]))


# all draws
plot(mcmc(resultdf))
rejectionRate(mcmc(resultdf))
autocorr.plot(mcmc(resultdf))
effectiveSize(mcmc(resultdf))

# draws after burn-in
plot(mcmc(resultdf.keep))
summary(mcmc(resultdf.keep))
HPDinterval(mcmc(resultdf.keep))





