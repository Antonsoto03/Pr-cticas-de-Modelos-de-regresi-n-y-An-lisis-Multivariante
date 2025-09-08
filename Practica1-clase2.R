#LABORATORIO 3

set.seed(234784)
 n<- 100
 x <- 0.01*(1:n)
 
 beta0 <- 1
 beta1 <- 2
 sigma <- 0.3
 y <- beta0 + beta1*x + rnorm(n, mean=0, sd=1)
 plot(y~x, pch=19)
 abline(a=beta0, b=beta1, lty=2)
 
 mod <- lm(y~x)
 abline(mod)
str(mod) #para ver todo lo que está almacenado
mod$coefficients

#Propiedades do estimador:
B <- 500
beta1_vec <- numeric(B)

for (b in 1:B){
  y <- beta0 + beta1*x+ rnorm(n)
mod <- lm(y~x)
beta1_vec[b] <- mod$coefficients[2]
}
hist(beta1_vec, freq=F)
abline(v=beta1, col=2, lwd=2)
mean(beta1_vec)

#Consistencia (actualizar subido en el cv)

#INFERENCIA:


#INTERVALO De CONFIANZA 95%
set.seed(234784)
n<- 100
x <- 0.01*(1:n)

beta0 <- 1
beta1 <- 2
sigma <- 0.3
y <- beta0 + beta1*x + rnorm(n, mean=0, sd=1)
plot(y~x, pch=19)
abline(a=beta0, b=beta1, lty=2)

mod <- lm(y~x)
abline(mod)
#Formulas:
alfa <- 0.05 #95%

sigma_hat <- sqrt(sum(mod$residuals^2)/(n-2))
sigma_hat
c <- sqrt((n-1)*var(x))
L <- mod$coef[2] - (sigma_hat/c)*qt(1-alfa/2, df=n-2, lower.tail= TRUE)
U  <- mod$coef[2] + (sigma_hat/c)*qt(1-alfa/2, df=n-2, lower.tail= TRUE)

confint(mod)
confint(mod, level=0.9)


#Analisis de la cobertura del intervalo
B <- 500
beta1_mat <- matrix(0,nrow=B, ncol=2)
for (b in 1:B){
  y <- beta0 + beta1*x+ rnorm(n)
  mod <- lm(y~x)
  beta1_mat[b,] <- confint(mod)[2,]
}

sum((beta1_mat[,1]< beta1)*(beta1_mat[,2]>beta1))/n

#####
#CLASE 3
set.seed(234784)
n<- 100
x <- 0.01*(1:n)


beta0 <- 1
beta1 <- 2
sigma <- 0.3
y <- beta0 + beta1*x + rnorm(n, mean=0, sd=sigma)
plot(y~x, pch=19)
abline(a=beta0, b=beta1, lty=2)

mod <- lm(y~x)
abline(mod)

#TEST DE SIGNIFICACION DA PENDENTE:

#A man:
sigma_hat <- sqrt(sum(mod$residuals^2)/(n-2))
c <- sqrt((n-1)*var(x))
c
t_stat <- mod$coef[2]/(sigma_hat/c)
t_stat

#CUANTILES DA T- STUDENT:
alfa <- 0.05
qt(alfa/2, df=n-2)
qt(1-alfa/2, df=n-2)

#P-VALOR:

pt(q=abs(t_stat), df=n-2, lower.tail=FALSE) + pt(q=-abs(t_stat), df=n-2) #PROBABILIDAD QUE TE QUEDA HACIA LA DERECHA DE TSTAt

#Con R:
summary(mod)

#Á vista do p-valor<2e-16, menor que calquera dos niveis de 
#significacion habituais, consideramos que hai evidencias
#suficientes como para rexeitar H0 (podemos descartar que a pendente vale 0).
#Los alfas que hay que comentar son 0.1, 0.05, 0.01.

# CALIBRADO DO TEST USANDO MONTECARLO:

B <- 500
pval_vec <- numeric(B)

beta1 <- 1
for (b in 1:B) {
  y <- beta0 + beta1*x + rnorm(n, sd=sigma) #Baixo H0
  mod <- lm(y~x)
  pval_vec[b] <- summary(mod)$coef[2,4]
}

summary(mod)$coef[2,4]
pval_vec
alfa <- 0.05
pval_vec < alfa
sum(pval_vec < alfa)/B

