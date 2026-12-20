## distribution posterieure apres selection de modeles

# compute posterior mean
apply(mod1$BUGSoutput$sims.matrix, 2, mean)

# compute posterior sd
apply(mod1$BUGSoutput$sims.matrix, 2, sd)

# compute credible intervals
apply(mod1$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)

# have a look to posterior distribution
hist(mod1$BUGSoutput$sims.matrix[,"b"])
plot(density(mod1$BUGSoutput$sims.matrix[,"b"]))
