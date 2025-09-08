#Practica 3 DIAGNOSE

n <- 20
x <- c(1:n)

set.seed(123456)

y <- 1 + 0.5*x + rnorm(n)

plot(y~x, pch=19)
modelo <- lm(y~x)
abline(modelo, lty=2, col= 'darkblue')

windows()
par(mfrow=c(2,2))

#Caso a).
plot(y~x, pch=19)
abline(modelo, lty=2, col='darkblue')

points(mean(x), mean(y), col='darkblue', pch=4, lwd=3)

x0 <- mean(x)
y0 <- mean(y)
points(x0,y0, pch=19, col=2)

xnew <- c(x,x0)
ynew <- c(y,y0)
modelo1 <- lm(ynew ~ xnew)
abline(modelo1, col=2, lty=2)

coef(modelo)
coef(modelo1)

summary(modelo)
summary(modelo1)
#Observación no atípica (pasa por la recta de regresión el nuevo valor), pouca capacidad de influencia, Non influinte


#Engadir un punto en la recta orginal no me cambiara la recta ajustada pero puede cambiar algun parametro de inferencia

# Caso b).

plot(y~x, pch=19)
abline(modelo, lty=2, col='darkblue')


x0 <- mean(x)
y0 <- min(y)
points(x0,y0, pch=19, col=2)

xnew2 <- c(x,x0)
ynew2 <- c(y,y0)
modelo2 <- lm(ynew2 ~ xnew2)
abline(modelo2, col=2, lty=2)

coef(modelo)
coef(modelo2)

summary(modelo)
summary(modelo2)


#Caso c).
plot(y~x, pch=19, xlim=c(0,30), ylim=c(0,17))
abline(modelo, lty=2, col='darkblue')


x0 <- 30
y0 <- predict(modelo, data.frame(x=30))
points(x0,y0, pch=19, col=2)

xnew3 <- c(x,x0)
ynew3 <- c(y,y0)
modelo3 <- lm(ynew3 ~ xnew3)
abline(modelo3, col=2, lty=2)

coef(modelo)
coef(modelo3)

summary(modelo)
summary(modelo3)

#ten capacidad de influencia pero no es influyente ya que está en la recta de regresion

# Caso d).

plot(y~x, pch=19, xlim=c(0,30), ylim=c(0,17))
abline(modelo, lty=2, col='darkblue')


x0 <- 30
y0 <- min(y)
points(x0,y0, pch=19, col=2)

xnew4 <- c(x,x0)
ynew4 <- c(y,y0)
modelo4 <- lm(ynew4 ~ xnew4)
abline(modelo4, col=2, lty=2)

coef(modelo)
coef(modelo4)

summary(modelo)
summary(modelo4)

#Efecto de apalancamiento, se mueve la recta de regresión
#Punto con capacidad de influencia y que ademas es influyente. Cambia la pendiente de la recta de regresion




#CAPACIDADE DE INFLUENCIA : LEVERAGE


#Caso a).
hat(model.matrix(modelo1))
round(hat(model.matrix(modelo1)),3)
2*2/21
which(hat(model.matrix(modelo1)) > 4/21)

#Caso b).
which(hat(model.matrix(modelo2))>4/21)

#Caso c).
which(hat(model.matrix(modelo3))>4/21)
hat(model.matrix(modelo3))

#Caso d).
which(hat(model.matrix(modelo4))>4/21)
hat(model.matrix(modelo4))

#Caso c y caso d tienen la misma capacidad de influencia, sin embargo una influe e outra non.



#ATIPICOS -> RESIDUOS 
#caso a).
modelo1$residuals
rstandard(modelo1)
rstudent(modelo1)

#Caso b).
modelo2$residuals
rstandard(modelo2)
rstudent(modelo2)

#Caso c).
modelo3$residuals
rstandard(modelo3)
rstudent(modelo3)
#Caso d).
modelo4$residuals
rstandard(modelo4)
rstudent(modelo4)

#