## comparaison de modèles

# modèle nul : offset + intercept aléatoire par site, sans effet de la prévalence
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

# mêmes données que pour m1 (x ne sera simplement pas utilisé)
init0_1 <- list(mu.a0 = -3, sd.a0 = 0.5)
init0_2 <- list(mu.a0 =  0, sd.a0 = 2)
init0_3 <- list(mu.a0 =  3, sd.a0 = 10)
inits0 <- list(init0_1, init0_2, init0_3)

params0 <- c("mu.a0", "sd.a0")

mod0 <- jags(data = datax_1,
             inits = inits0,
             parameters.to.save = params0,
             model.file = m0,
             n.chains = 3,
             n.iter = 6000,
             n.burnin = 3000,
             n.thin = 1)

mod0
traceplot(mod0)

## 

# comparaison des DIC
c(DIC_m0 = mod0$BUGSoutput$DIC, DIC_m1 = mod1$BUGSoutput$DIC)
