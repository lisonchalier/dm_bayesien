## ajustement d'un modèle simple

library(R2jags)

data_gopher<-gopher

#-- glm avec effet lineaire de la prévalence sur shell numbers
reg_poisson_lineaire_1 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- a + bun * x[i]
  }
  bun ~ dnorm(0, 1/1.5^2)
  a ~ dnorm(0, 1/1.5^2)
}

datax1 <- list(n = nrow(data_gopher),
              y = data$shells,
              x = (data$prev - mean(data$prev))/sd(data$prev))

init1 <- list(a = -0.5, bun = -0.5)
init2 <- list(a = 0.5, bun = 0.5)
inits <- list(init1,init2)

params <- c("a", "bun")

mod1 <- jags(data = datax1,
             inits = inits,
             parameters.to.save = params,
             model.file = reg_poisson_lineaire_1,
             n.chains = 2,
             n.iter = 5000,
             n.burnin = 2500,
             n.thin = 1)

mod1

# traceplot
traceplot(mod1)
