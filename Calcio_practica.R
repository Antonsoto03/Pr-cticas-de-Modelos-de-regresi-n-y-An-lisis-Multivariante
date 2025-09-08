
# Modelos sin interacción:

# Variables: densidad ósea (hueso), ca (ingesta de calcio
# diaria mg/día), d (ingesta diaria de vitamina D UI/día)

ca <- c(750,800,850,900,950,1000,1050,1100,1150,1200)
d <- c(280, 300,440,350,470,320, 380, 450, 500, 360)
hueso <- c(1.06,1.08,1.04,1.04,1.15,1.04,1.15,1.21,1.33,1.21)

# Modelo lineal múltiple (sin interacción) -> efectos sumados
mod <- lm(hueso ~ ca + d)
summary(mod) # Vemos efectos principales de Ca y vitamina D
# En principio la vitamina D no tiene un efecto signific.

# Recordatorio: podemos tener fenómeno de confusión 

# Si consideramos el modelo sobre una covariable (ej vit D)
# vemos que la otra covariable solo modifica el intercepto

# Ej relación entre densidad ósea e ingesta de Calcio
# para un paciente con una ingesta diaria de 250 UI/día
# de vitamina D:

# Fijamos d=250
beta0_hat <- coef(mod)[1]
beta1_hat <- coef(mod)[2] # Ca
beta2_hat <- coef(mod)[3] # d

ca0 <- 750

windows()
plot(hueso ~ d, pch=19, ylim=c(0.9,1.4))
abline(a=(beta0_hat+beta1_hat*ca0), b=beta2_hat, col=2, lwd=2)

ca0 <- 1000
abline(a=(beta0_hat+beta1_hat*ca0), b=beta2_hat, col=3, lwd=2)

ca0 <- 1200
abline(a=(beta0_hat+beta1_hat*ca0), b=beta2_hat, col=4, lwd=2)
legend(x=280, y=1.32, fill=c(2,3,4), legend=c("Ca=750","Ca=1000","Ca=1200"), col=c(2,3,4))

# Solo cambia el intercepto, los modelos ajustados
# son siempre rectas paralelas.
beta0_hat+beta1_hat*ca0

# La pendiente no es signific distinta de 0.

# Modelo ajustado:
# https://academo.org/demos/3d-surface-plotter/?expression=x%2By%2Bx*y&xRange=-50%2C%2050&yRange=-50%2C%2050&resolution=25
# 0.5791300494 + 0.0003941058*x + 0.0004353683*y
# x (ca): 700, 1200
# y (vitD): 200,400


########################################################

# Modelo con interacción: el efecto total no es solo la
# suma de los efectos principales sino que hay un efecto
# adicional por modificación conjunta

# Añadimos la libertad de que la pendiente pueda
# cambiar para distintos valores de la otra variable

cad <- ca*d
mod_inter <- lm(hueso ~ ca + d + cad)
summary(mod_inter) # Efectos principales y coef de interacción
                   # Construcción jerárquica!

# Ahora tantos los efectos principales como el de
# interacción son significativos:

beta0_hat <- coef(mod_inter)[1]
beta1_hat <- coef(mod_inter)[2] # Ca
beta2_hat <- coef(mod_inter)[3] # d
beta12_hat <- coef(mod_inter)[4] # Ca*d

ca0 <- 750

windows()
plot(hueso ~ d, pch=19, ylim=c(0.9,1.4))
abline(a=(beta0_hat+beta1_hat*ca0), b=(beta2_hat + beta12_hat*ca0), col=2, lwd=2)

ca0 <- 1000
abline(a=(beta0_hat+beta1_hat*ca0), b=(beta2_hat + beta12_hat*ca0), col=3, lwd=2)

ca0 <- 1200
abline(a=(beta0_hat+beta1_hat*ca0), b=(beta2_hat + beta12_hat*ca0), col=4, lwd=2)

legend(x=450, y=-1.5, fill=c(2,3,4), legend=c("Ca=750","Ca=1000","Ca=1200"), col=c(2,3,4))

# Ahora ya no es fácil visualizar como recoge el modelo
# el efecto de las covariables porque ya no es lineal
# (tiene el término de interacción)

# https://academo.org/demos/3d-surface-plotter/?expression=x%2By%2Bx*y&xRange=-50%2C%2050&yRange=-50%2C%2050&resolution=25
# 2.141777 - 0.001245635*x - 0.003882615*y + 0.0000045*x*y
# x (ca): 700, 1200
# y (vitD): 200,400

# Lo que importa: ahora permitimos que la pendiente 
# cambie con el valor de las covariables.

# Sintaxis alternativa:

modi <- lm(hueso ~ ca+d+ca:d)
modi <- lm(hueso ~ ca*d) # Respeta construcción xerárquica
        # Inclúe xa efecto principais e factor de interacción
