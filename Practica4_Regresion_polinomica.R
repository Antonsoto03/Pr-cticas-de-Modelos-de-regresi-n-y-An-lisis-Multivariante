#Comienzo de la practica 4. REGRESION POLINOMICA
library(faraway)
data(savings)
head(savings)
attach(savings)

#ddpi
plot(sr~ddpi, pch=19)
modelo1 <- lm(sr~ddpi)
summary(modelo1)
abline(modelo1)

ddpi2 <- ddpi^2
modelo2 <- lm(sr ~ ddpi + ddpi2)
modelo2 <- lm(sr~ ddpi + I(ddpi^2))
summary(modelo2)

modelo3 <- lm(sr ~ ddpi + I(ddpi^2)+ I(ddpi^3))
summary(modelo3)

grid <- seq(0, to=max(ddpi), length.out=100)
y_hat2 <- predict(modelo2, newdata=data.frame(ddpi=grid))
points(grid, y_hat2, col=2,type="1")



#########33
#
ca <- c(750, 800, 850, 900 ,950, 1000, 1050, 1100 ,1150, 1200)
d <- c(280 ,300 ,440 ,350, 470, 320 ,380, 450, 500 ,360)
hueso <- c(1.06, 1.08, 1.04, 1.04, 1.15, 1.04, 1.15 ,1.21, 1.33, 1.21)

mod <- lm(hueso ~ ca + d)
summary(mod)
beta0_hat <- coef(mod)[1]
beta1_hat <- coef(mod)[2]
beta2_hat <- coef(mod)[3]

windows()
plot(hueso ~ d , pch=19, ylim=c(0.9,1.4))
     
ca0 <-750
 abline(a=(beta0_hat+beta1_hat*ca0 ), b=beta2_hat, lwd=2, col=2)
 
 ca0 <-1000
 abline(a=(beta0_hat+beta1_hat*ca0 ),b=beta2_hat, lwd=2, col=3)
 
 ca0 <-1200
 abline(a=(beta0_hat+beta1_hat*ca0 ),b=beta2_hat, lwd=2, col=4)
 
 
 legend("topleft", fill=c(2,3,4), legend=c("ca=750", "Ca=1000", "Ca=1200", col=c(2,3,4)))

 install.packages('rgl') 
library(rgl) 
open3d() 
plot3d(mod, plane.col= "yellow")
play3d(spin3d(axis=c(0,0,1)), duration=30)


#INTERCCIONS

mod_inter <- lm(hueso ~ ca +d +ca:d)
summary(mod_inter)

beta0_hat <- coef(mod_inter)[1]
beta1_hat <- coef(mod_inter)[2]
beta2_hat <- coef(mod_inter)[3]
beta12_hat <- coef(mod_inter)[4]

windows()
plot(hueso ~ d , pch=19, ylim=c(0.9,1.4))

ca0 <-750
abline(a=(beta0_hat+beta1_hat*ca0 ), b=(beta2_hat+beta12_hat*ca0), lwd=2, col=2)

ca0 <- 1000
abline(a=(beta0_hat+beta1_hat*ca0 ), b=(beta2_hat+beta12_hat*ca0), lwd=2, col=3)

ca0 <-1200
abline(a=(beta0_hat+beta1_hat*ca0 ), b=(beta2_hat+beta12_hat*ca0), lwd=2, col=4)

open3d()
plot3d(mod_inter)

###############
library(ggplot2)
ggplot()+geom_point(aes(x=ca, y=hueso, color=d), )


require(ggiraphExtra)
ggPredict(mod_inter, interactive=TRUE)
