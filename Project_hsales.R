
mydata <- hsales
plot(mydata)

dec1 <- decompose(mydata, type="additive")
plot(dec1)

dec2 <- decompose(mydata, type="multiplicative")
plot(dec2)

mod1 <- ses(mydata)
mod2 <- holt(mydata)
mod3 <- hw(mydata, seasonal="additive")
mod4 <- hw(mydata, seasonal="multiplicative")
mod5 <- ets(mydata)

summary(mod1)
summary(mod2)
summary(mod3)
summary(mod4)
summary(mod5)

res5 <- residuals(mod5)
plot(res5)
shapiro.test(res5)
t.test(res5)

mod_mult <- ets(mydata, model="MAM")
res_mult <- residuals(mod_mult)
plot(res_mult)
shapiro.test(res_mult)

fcst <- forecast(mod_mult, h=10, level=c(80, 90, 95, 99))
plot(fcst)

h.step <- 10
R_sim <- 1000
l.mat <- matrix(0, nrow=h.step, ncol=R_sim)
b.mat <- matrix(0, nrow=h.step, ncol=R_sim)
y.mat <- matrix(0, nrow=h.step, ncol=R_sim)

mod_sim <- holt(mydata, damped=TRUE)
phi <- mod_sim$model$par["phi"]
alpha <- mod_sim$model$par["alpha"]
beta <- mod_sim$model$par["beta"]
sig <- sqrt(mod_sim$model$sigma2)

l.last <- mod_sim$model$states[nrow(mod_sim$model$states), 1]
b.last <- mod_sim$model$states[nrow(mod_sim$model$states), 2]

eps1 <- rnorm(n=R_sim, mean=0, sd=sig)
y.mat[1,] <- l.last + phi*b.last + eps1
l.mat[1,] <- l.last + phi*b.last + alpha*eps1
b.mat[1,] <- phi*b.last + beta*eps1

for(h in 2:10){
  eps_h <- rnorm(n=R_sim, mean=0, sd=sig)
  y.mat[h,] <- l.mat[h-1,] + phi*b.mat[h-1,] + eps_h
  l.mat[h,] <- l.mat[h-1,] + phi*b.mat[h-1,] + alpha*eps_h
  b.mat[h,] <- phi*b.mat[h-1,] + beta*eps_h
}

q_norm <- apply(y.mat, 1, quantile, probs=c(0.1, 0.9, 0.05, 0.95, 0.025, 0.975, 0.005, 0.995))
q_norm

y.boot <- matrix(0, nrow=h.step, ncol=R_sim)
l.boot <- matrix(0, nrow=h.step, ncol=R_sim)
b.boot <- matrix(0, nrow=h.step, ncol=R_sim)

myres <- residuals(mod_sim)
myres <- myres[!is.na(myres)]

eps_b1 <- sample(myres, size=R_sim, replace=TRUE)
y.boot[1,] <- l.last + phi*b.last + eps_b1
l.boot[1,] <- l.last + phi*b.last + alpha*eps_b1
b.boot[1,] <- phi*b.last + beta*eps_b1

for(h in 2:10){
  eps_bh <- sample(myres, size=R_sim, replace=TRUE)
  y.boot[h,] <- l.boot[h-1,] + phi*b.boot[h-1,] + eps_bh
  l.boot[h,] <- l.boot[h-1,] + phi*b.boot[h-1,] + alpha*eps_bh
  b.boot[h,] <- phi*b.boot[h-1,] + beta*eps_bh
}

q_boot <- apply(y.boot, 1, quantile, probs=c(0.1, 0.9, 0.05, 0.95, 0.025, 0.975, 0.005, 0.995))
q_boot
