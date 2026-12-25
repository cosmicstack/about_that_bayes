library(tidyverse)
library(rethinking)

data("bangladesh")
d <- bangladesh
head(d)

hist(d$age.centered)
table(d$district)

# non centered priors

dat <- list(
  C = d$use.contraception,
  D = d$district,
  U = d$urban,
  K = d$living.children,
  A = d$age.centered
)

mCDUnc <- ulam(
  alist(
    C ~ dbern(p),
    logit(p) <- a[D] + b[D]*U,
    
    # non centered prior, "save" saves a deterministic element
    save> vector[61]:a <<- abar + za*sigma,
    save> vector[61]:b <<- bbar + zb*tau,
    
    vector[61]:za ~ dnorm(0, 1),
    vector[61]:zb ~ dnorm(0, 1),
    
    c(abar, bbar) ~ dnorm(0, 1),
    c(sigma, tau) ~ dexp(1)
  ),
  data = dat,
  chains = 4
)
precis(mCDUnc, depth = 2)

# using a MVN for correlated features

# centered version
mCDUcov <- ulam(
  alist(
    C ~ dbern(p),
    logit(p) <- a[D] + b[D]*U,
    
    transpars> vector[61]:a <<- v[,1],
    transpars> vector[61]:b <<- v[,2],
    
    matrix[61, 2]:v ~ dmvnorm(abar, rho, sigma),
    vector[2]:abar ~ dnorm(0, 1),
    corr_matrix[2]:rho ~ dlkjcorr(4),
    vector[2]:sigma ~ dexp(1)
  ),
  data = dat,
  chains = 4
)

# non centered version
mCDUcov_nc <- ulam(
  alist(
    C ~ dbern(p),
    logit(p) <- a[D] + b[D]*U,
    
    transpars> vector[61]:a <<- abar[1] + v[,1],
    transpars> vector[61]:b <<- abar[2] + v[,2],
    transpars> matrix[61, 2]: v <- compose_noncentered(sigma, L_Rho, Z),
    
    matrix[2,61]:Z ~ dnorm(0, 1),
    vector[2]:abar ~ dnorm(0, 1),
    cholesky_factor_corr[2]:L_Rho ~ lkj_corr_cholesky(4),
    vector[2]:sigma ~ dexp(1),
    
    gq> matrix[2,2]:Rho <<- Chol_to_Corr(L_Rho)
  ),
  data = dat,
  chains = 4
)
