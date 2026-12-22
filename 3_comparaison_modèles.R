## 3) Model comparison :

## null model: offset + random intercept by site, with no effect of prevalence

m0 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- logA[i] + a0[site[i]]
  }
  for(j in 1:nbsite){
    a0[j] ~ dnorm(mu.a0, tau.a0)
  }
  mu.a0 ~ dnorm(0, 1/10^2)
  tau.a0 <- 1 / (sd.a0 * sd.a0)
  sd.a0 ~ dunif(0, 100)
}

datax_0 <- list(n = nrow(gopher),
                y = gopher$shells,
                logA = log(gopher$Area), # offset
                site = gopher$Site, # random effect
                nbsite = max(gopher$Site))

init0_1 <- list(mu.a0 = -3)
init0_2 <- list(mu.a0 =  0)
init0_3 <- list(mu.a0 =  3)
inits0 <- list(init0_1, init0_2, init0_3)

params0 <- c("mu.a0", "sd.a0")

set.seed(123)

mod0 <- jags(data = datax_0,
             inits = inits0,
             parameters.to.save = params0,
             model.file = m0,
             n.chains = 3,
             n.iter = 6000,
             n.burnin = 3000,
             n.thin = 1)

mod0
traceplot(mod0)

# Model m0 converged well (all Rhat ≤ 1.004, large effective sample sizes)

## Categorical model: high vs low prevalence effect + site random effect

m2 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- logA[i] + a0[site[i]] + a2 * H[i]
  }
  a2 ~ dnorm(0, 1/10^2)
  for(j in 1:nbsite){
    a0[j] ~ dnorm(mu.a0, tau.a0)
  }
  mu.a0 ~ dnorm(0, 1/10^2)
  tau.a0 <- 1 / (sd.a0 * sd.a0)
  sd.a0 ~ dunif(0, 100)
}

datax_2 <- list(n = nrow(gopher),
                y = gopher$shells,
                H = as.numeric(gopher$prev >= 25),
                logA = log(gopher$Area), # offset
                site = gopher$Site, # random effect
                nbsite = max(gopher$Site)) 

init2_1 <- list(mu.a0 = -3, a2 = -0.5)
init2_2 <- list(mu.a0 =  0, a2 =  0)
init2_3 <- list(mu.a0 =  3, a2 =  0.5)
inits2 <- list(init2_1, init2_2, init2_3)

params1 <- c("mu.a0", "a2", "sd.a0")

set.seed(123)

mod2 <- jags(data = datax_2,
             inits = inits2,
             parameters.to.save = c("mu.a0", "a2", "sd.a0"),
             model.file = m2,
             n.chains = 3, 
             n.iter = 6000, 
             n.burnin = 3000, 
             n.thin = 1)

mod2
traceplot(mod2)

# Model m2 converged well (all Rhat ≤ 1.005, effective sample sizes ≥ 710).

## Model with density set as a fixed effect

m3 <- function(){
  for(i in 1:n){
    y[i] ~ dpois(lambda[i])
    log(lambda[i]) <- logA[i] + a0[site[i]] + a1 * x[i] + a3 * D[i]
  }
  a1 ~ dnorm(0, 1/10^2)
  a3 ~ dnorm(0, 1/10^2)
  for(j in 1:nbsite){
    a0[j] ~ dnorm(mu.a0, tau.a0)
  }
  mu.a0 ~ dnorm(0, 1/10^2)
  tau.a0 <- 1 / (sd.a0 * sd.a0)
  sd.a0 ~ dunif(0, 100)
}

datax_3 <- list(n = nrow(gopher),
                y = gopher$shells,
                x = as.numeric(scale(gopher$prev)),
                D = as.numeric(scale(gopher$density)),   # densité standardisée
                logA   = log(gopher$Area),                    # offset
                site   = gopher$Site,
                nbsite = max(gopher$Site))

init3_1 <- list(mu.a0 = -3, a1 = -0.5, a3 = -0.5)
init3_2 <- list(mu.a0 =  0, a1 =  0,   a3 =  0)
init3_3 <- list(mu.a0 =  3, a1 =  0.5, a3 =  0.5)
inits3 <- list(init3_1, init3_2, init3_3)

params3 <- c("mu.a0", "a1", "a3", "sd.a0")

set.seed(123)

mod3 <- jags(data = datax_3, 
             inits = inits3,
             parameters.to.save = params3,
             model.file = m3,
             n.chains = 3, 
             n.iter = 6000, 
             n.burnin = 3000, 
             n.thin = 1)
mod3
traceplot(mod3)

# Model m3 converged well (all Rhat ≤ 1.023, effective sample sizes ≥ 160, the lowest being for sd.a0)

## DICs comparison

c(DIC_m0 = mod0$BUGSoutput$DIC, DIC_m1 = mod1$BUGSoutput$DIC, DIC_m2 = mod2$BUGSoutput$DIC, DIC_m3 = mod3$BUGSoutput$DIC)
