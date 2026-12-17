library(LMMCMC)
library(tidyverse)
load("diabetes.RData")
y <- scale(diabetes$y)
md <- lm.mcmc(y, diabetes$X, model.prior = matryoshka_doll.prior(), coef.prior = hyper_g.prior(), burnin.iterations = 0, mcmc.iterations = 1000000)
model_weights <- md$postprobs.RN
n <- length(model_weights)
models <- lapply(1:n, function(x) md$which[[x]][-1])
marg_inc_probs <- rep(0,64)
for(loop in 1:n){
  marg_inc_probs[models[[loop]]] <- marg_inc_probs[models[[loop]]] + model_weights[loop]
}
marg_inc_probs