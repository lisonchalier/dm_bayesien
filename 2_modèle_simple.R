## ajustement d'un modèle simple

library(R2jags)

data_gopher<-gopher

#-- glm avec effet lineaire de la prévalence sur shell numbers
m1 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- logA[i] + a0 + a1 * x[i]
  }
  a0 ~ dnorm(0, 1/10^2)
  a1 ~ dnorm(0, 1/10^2)
}

datax_1 <- list(n = nrow(data_gopher),
              y = data_gopher$shells,
              x = (data_gopher$prev - mean(data_gopher$prev))/sd(data_gopher$prev),
              logA = log(data_gopher$Area)) # offset


init1 <- list(a0 = -3, a1 = -0.5)
init2 <- list(a0 =  0, a1 =  0)
init3 <- list(a0 =  3, a1 =  0.5)
inits <- list(init1, init2, init3)

params <- c("a0", "a1")

mod1 <- jags(data = datax_1,
             inits = inits,
             parameters.to.save = params,
             model.file = m1,
             n.chains = 3,
             n.iter = 6000,
             n.burnin = 3000,
             n.thin = 3)

mod1

# traceplot
traceplot(mod1)
