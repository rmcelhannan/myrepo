df <- with(mtcars, data.frame(y=mpg, x1=disp, x2=hp, x3=wt))

nll_lm <- function(par, data) {
  X <- cbind(1, data$x1, data$x2, data$x3)
  eps <- data$y - X %*% par[1:4]
  llik <- dnorm(eps, mean=0, sd=par[5], log=TRUE)
  return(-sum(llik))
}

inits <- c(mean(df$y), 0, 0, 0, 1)
fit <- optim(inits, nll_lm, data=df, control=list(maxit=1000), 
             method="L-BFGS-B", lower=c(rep(-.Machine$double.xmax, 4), .Machine$double.xmin), 
             upper=rep(.Machine$double.xmax, 5))
fit$par

X <- cbind(1, df$x1, df$x2, df$x3)
y <- df$y
beta_hat <- solve(crossprod(X), crossprod(X, y))
cbind(fit$par[1:4], drop(beta_hat))

sqrt(sum((y - X %*% beta_hat)^2)/(nrow(X) - ncol(X)))
fit$par[5]

fit <- optim(inits, nll_lm, data=df, hessian=TRUE, control=list(maxit=1000), 
             method="L-BFGS-B", lower=c(rep(-.Machine$double.xmax, 4), .Machine$double.xmin), 
             upper=rep(.Machine$double.xmax, 5))
sqrt(diag(solve(fit$hessian)))[1:4]

fit_lm <- lm(y ~ x1 + x2 + x3, data=df)
coef(fit_lm)
summary(fit_lm)$sigma
