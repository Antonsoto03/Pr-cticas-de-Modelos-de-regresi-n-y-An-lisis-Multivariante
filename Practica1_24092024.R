#Pratica1
#Te falta lo que se hizo en clase de laboratorio el lunes
#Laboratorio 1

library(faraway)
data(savings)
head(savings)
attach(savings)

#Fenomeno de confusión (se pregunta mucho en el control):

modelo <- lm(sr~ pop75 + dpi); summary(modelo)
mod_pop75 <- lm(sr ~ pop75); summary(mod_pop75)
mod_dpi <- lm(sr ~ dpi); summary(mod_dpi)
cor(pop75,dpi)
cor(savings)
#ver dibujo campus virtual


# Correlacion simple
cor(sr, dpi)
mod_dpi$coefficients


cor(sr,dpi)^2
summary(mod_dpi)
#Nos coinciden el multiple R square


#Coefiente de correlación parcial (CCP)
mod1 <- lm(sr ~ pop75 )
mod2 <- lm(dpi ~ pop75)
cor(mod1$residuals, mod2$residuals)
modelo$coefficients

#Coefic corr multiple
cor(sr, modelo$fitted.values)
cor(sr,modelo$fitted.values)^2
summary(modelo)

#Comparar mod_dpi y modelo

TSS <- sum((sr- mean(sr))^2)
nonmodelo <- lm(sr~1)
summary(nonmodelo)
sum(nonmodelo$residuals^2)

#R2 ajustado para mod_dpi
RSS <- deviance(mod_dpi)
p <- 2
n <- nrow(savings)
R2ax_dpi <- 1-(RSS/(n-p)/(TSS/(n-1)))
R2ax_dpi
summary(mod_dpi)

#R2 ajustado para modelo
RSS_m <- deviance(modelo)
p <- 3
R2ax_m <- 1 - (RSS_m/(n-p)/(TSS/(n-1)))
R2ax_m
summary(modelo)

#######################################

modelo <- lm(sr~pop15+ pop75+ dpi + ddpi)
summary(modelo)

#Apartado c):
RSS <- deviance(modelo)
p <- 5
sigma2_hat <- RSS/(n-p)
sigma2_hat
sqrt(sigma2_hat)

#Apartado d):
X <- model.matrix(modelo)
XtXi <- solve(t(X) %*% X)

covbeta <- as.numeric(sigma2_hat)*XtXi
covbeta

ET <- sqrt(diag(covbeta))
ET

#Apartado e):

confint(modelo, level=0.95)

#Apartado f):
