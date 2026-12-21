## 2) Fitting a simple model

library(R2jags)

data_gopher<-gopher

#-- GLM with a linear effect of prevalence on shell numbers
# and a random Site effect on the intercept

m1 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- logA[i] + a0[site[i]] + a1 * x[i]
  }
  a1 ~ dnorm(0, 1/10^2)
  for(j in 1:nbsite){
    a0[j] ~ dnorm(mu.a0, tau.a0)
  }
  mu.a0 ~ dnorm(0, 1/10^2)
  tau.a0 <- 1 / (sd.a0 * sd.a0)
  sd.a0 ~ dunif(0,100)
}

# We convert the sites into numbers so that JAGS has a numerical index to take the random effect into account
data_gopher$Site <- as.numeric(factor(data_gopher$Site))

datax_1 <- list(n = nrow(data_gopher),
              y = data_gopher$shells,
              x = (data_gopher$prev - mean(data_gopher$prev))/sd(data_gopher$prev), # we scale the prevalence
              logA = log(data_gopher$Area), # we set offset
              site = data_gopher$Site, # random effect
              nbsite = max(data_gopher$Site)) 


init1_1 <- list(mu.a0 = -3, a1 = -0.5)
init1_2 <- list(mu.a0 =  0, a1 =  0)
init1_3 <- list(mu.a0 =  3, a1 =  0.5)
inits1 <- list(init1_1, init1_2, init1_3)

params1 <- c("mu.a0", "a1", "sd.a0")

set.seed(123)

mod1 <- jags(data = datax_1,
             inits = inits1,
             parameters.to.save = params1,
             model.file = m1,
             n.chains = 3,
             n.iter = 6000,
             n.burnin = 3000,
             n.thin = 1)

mod1

# traceplot
traceplot(mod1)
