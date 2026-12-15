generate_dat <- function(n) {
  
  #data generation
  ie <- 0.13
  de <- 0.39
  
  y_theta1 <- 0.4
  y_theta2 <- 0.6
  y_theta3 <- 0.9
  
  a0 <- -0.5
  a1 <- 1
  me_a1_0 <- 0.5
  me_a2_0 <- 0.5
  me_a3_0 <-- 0.5
  me_a1_1 <- 0.5
  me_a2_1 <- 0.5
  me_a3_1 <- -0.5
  
  f.a <- function(x) {
    1/((sqrt(2*pi))^3) * exp(-1/2 * (x[1]^2)) * exp(-1/2 * (x[2]^2)) * exp(-1/2 * (x[3]^2))* 
      (1/(1 + exp(-(a0 + a1 + me_a1_1 * x[1] + me_a2_1 * x[2] + me_a3_1 * x[3]))) 
       - 1/(1 + exp(-(a0 + me_a1_0 * x[1] + me_a2_0 * x[2] + me_a3_0 * x[3]))))
  }
  f.b <- function(x) {
    1/((sqrt(2*pi))^3) * exp(-1/2 * (x[1]^2)) * exp(-1/2 * (x[2]^2)) * exp(-1/2 * (x[3]^2))/
      (1 + exp(-(a0 + me_a1_0 * x[1] + me_a2_0 * x[2] + me_a3_0 * x[3])))
  }
  
  library(R2Cuba)
  a <- cuhre(3, 1, f.a, lower=rep(-10,3)*2, upper=rep(10,3)*2, flags=list(verbose=0), rel.tol<-1e-6, abs.tol <-1e-7,max.eval=1e7)$value
  b <- cuhre(3, 1, f.b, lower=rep(-10,3)*2, upper=rep(10,3)*2, flags=list(verbose=0), rel.tol<-1e-6, abs.tol <-1e-7,max.eval=1e7)$value
  
  theta0 <- 20
  theta2 <- 3/4 * (ie/a)
  theta3 <- theta2 * 1/3
  theta1 <- de - theta3 * b
  
  
  tr <-rbinom(n, 1, 0.5)
  x1 <-rnorm(n)
  x2 <-rnorm(n)
  x3 <-rnorm(n)
  y_e <-rnorm(n, 0, 0.6)
  
  me_logit <- a0 + (a1+ me_a1_1 * x1 + me_a2_1 * x2 + me_a3_1 * x3)*tr + (me_a1_0 * x1 + me_a2_0 * x2 + me_a3_0 * x3)*(1-tr)
  me_p <- exp(me_logit)/(1 + exp(me_logit))
  me <- NULL
  for (i in 1:n) 
    me <- c(me, rbinom(1, 1, me_p[i]))
  
  y <- theta0 + theta1 * tr + theta2 * me + theta3 * tr * me + y_theta1 * x1 + y_theta2 * x2 + y_theta3 * x3 + y_e
  
  data <- as.data.frame(cbind(tr, x1, x2, x3, me, y))
  
  return(data)
}


check <- generate_dat(n = 1000)
