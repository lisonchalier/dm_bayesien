## distribution posterieure apres selection de modeles

# compute posterior mean
apply(mod1$BUGSoutput$sims.matrix, 2, mean)

# compute posterior sd
apply(mod1$BUGSoutput$sims.matrix, 2, sd)

# compute credible intervals
apply(mod1$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)

