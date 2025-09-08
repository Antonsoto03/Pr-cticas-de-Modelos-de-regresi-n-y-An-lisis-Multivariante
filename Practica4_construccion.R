
# TEMA 3. CONSTRUCCIÓN DUN MODELO DE REGRESIÓN

# Práctica 4.

bridge <- read.table("bridge.txt", header=TRUE)
head(bridge)
attach(bridge)


# 1.  Axuste do modelo:

modelo <- lm(log(Time) ~ log(DArea)+log(CCost)+log(Dwgs)+log(Length)+log(Spans))
summary(modelo)



# 2. Analizamos a existencia de colinealidade:

  # Correlación entre covariables:

  # VIF:



# 3.
  # Simplificamos un modelo empregando un método de selección de variables
  # global: o criterio de información de Akaike (AIC)

  step(modelo)

  modelo_simplificado <- step(modelo)


  
# 4. 
  # Validación e diagnose:

  windows()
  plot(modelo_simplificado)

  # Hai problemas de colinealidade?

    # Correlación entre covariables:

    # VIF:


