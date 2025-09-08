#Practica 1
######################
rm(list=ls()) #borra las variables almacenadas

#0.SIMULAR DATOS DUN MODELOS REGRESION LINEAL SIMPLE (MRLS)
b0 <- 1
b1<- 2
sigma <- 0.3

n <- 100

x <- seq(0,1,length=n)

y <- b0 +b1*x + rnorm(n,sd=sigma)

windows()
plot(y~x)
abline(a=b0,b=b1, lwd=2)

mod <- lm(y~x)
abline(mod, col=2, lwd=2)
summary(mod)
coef(mod)
mod$coefficients

#1.EFECTO DE SIGMA

sigma <- c(0.01,0.1, 0.2, 0.3, 2, 10)
windows()
par(mfrow=c(2,3))

for(s in sigma){
  y <- b0+ b1* x +rnorm(n,sd=s)
  plot(y~x)
abline(a=b0,b=b1,lwd=2) #teorica
mod <- lm(y~x)
abline(mod, col=2, lwd=2) #axustada
}

#2.HIPOTESIS
#2.1 HETEROCEDASTICIDAD

sd.vec <- 0.5*x
y <- b0 +b1*x +rnorm(n,sd=sd.vec)
windows()
plot(y~x)
abline(a=b0,b=b1, lwd=2) #teorica

mod <- lm(y~x)
abline(mod, col=2, lwd=2) #axustada

#2.2 ERRORES NO NORMALES
y <- b0 +b1*x+ rexp(n)
windows()
plot(y~x)
abline(a=b0,b=b1, lwd=2) #teorica

mod <- lm(y~x)
abline(mod, col=2, lwd=2) #axustada

#2.3 DATOS DEPENDENTES
#Cada dato depende del dia anterior exemplo
#MA(1)
eps <-  numeric(n)
eps[1] <- rnorm(1,sd=0.3)
for(i in 2:n) {
  eps[i] <- eps[i-1]+rnorm(1, sd=0.3)
  
}
y <- b0+b1*x+eps

windows()
plot(y~x)
abline(a=b0,b=b1, lwd=2) #teorica

mod <- lm(y~x)
abline(mod, col=2, lwd=2) #axustada


#INFERENCIA SOBRE B1






