##modelo pezzzzz
install.packages("deSolve")
library(deSolve)


cigua <- function(time, state, parameters) {
  with(as.list(c(state, parameters)), {
    
    # --- NIVEL 1: ALGAS (A) ---
    dA <- r * A * (1 - A / K)
    
    # --- NIVEL 2: PEZ HERBÍVORO (S1 -> I1) ---
    dS1 <- Lambda1 - (beta1 * S1 * A) - (mu1 * S1)
    dI1 <- (beta1 * S1 * A) - (mu1 * I1)
    
    # --- NIVEL 3: BARRACUDA (S2 -> I2) ---
    dS2 <- Lambda2 - (beta2 * S2 * I1) - (mu2 * S2)
    dI2 <- (beta2 * S2 * I1) - (mu2 * I2)
    
    # --- NIVEL 4: HUMANOS (Sh -> Ih -> Rh) ---
    lambda_hum <- (beta3 * I1) + (beta4 * I2)
    
    dShum <- Lambda_hum - (lambda_hum * Shum) - (mu_hum * Shum)
    dIhum <- (lambda_hum * Shum) - (gamma * Ihum) - (mu_hum * Ihum)
    dRhum <- (gamma * Ihum) - (mu_hum * Rhum)
    
    return(list(c(dA, dS1, dI1, dS2, dI2, dShum, dIhum, dRhum)))
  })
}


parameters <- c(
  # ALGAS
  r = 0.5,        
  K = 100,       
  
  # PEZ 1 (HERBÍVORO) 
  Lambda1 = 50,   
  mu1 = 0.05,     
  beta1 = 0.0005, 
  
  # PEZ 2 (BARRACUDA) 
  Lambda2 = 2,    
  mu2 = 0.02,     
  beta2 = 0.003,  
  
  # HUMANOS - 
  Lambda_hum = 0.1,
  mu_hum = 0.0002, 
  beta3 = 0.0005, 
  beta4 = 0.002,  
  gamma = 0.1    
)

#condiciones iniciales
N1_init <- 50/0.05
N2_init <- 2/0.02
Nh_init <- 0.1/0.0002

init <- c(
  A = 1,                
  S1 = N1_init, I1 = 0,  
  S2 = N2_init, I2 = 0,
  Shum = Nh_init, Ihum = 0, Rhum = 0 # Todos los humanos sanos
)


times <- seq(0, 300, by = 1)
out <- ode(y = init, times = times, func = cigua, parms = parameters)
output <- as.data.frame(out)

###########################
###########################
#    CÁLCULO              #

p <- as.list(parameters)
N1_eq <- p$Lambda1 / p$mu1
N2_eq <- p$Lambda2 / p$mu2
Nh_eq <- p$Lambda_hum / p$mu_hum

# --- A. CÁLCULO DE R0 ---
# R0 Nivel 1 (Ambiente -> Herbívoro)
R0_1 <- (p$beta1 * p$K * N1_eq) / p$mu

# R0 Nivel 2 (Herbívoro -> Barracuda)
R0_2 <- (p$beta2 * N1_eq) / p$mu2

#PUNTOS DE EQUILIBRIO ENDÉMICO 
# 1. Algas
A_star <- p$K

# 2. Pez Herbívoro 
I1_star <- (p$beta1 * N1_eq * A_star) / (p$mu1 + (p$beta1 * A_star))

# 3. Barracuda 
I2_star <- (p$beta2 * N2_eq * I1_star) / (p$mu2 + (p$beta2 * I1_star))

# 4. Humanos 
lambda_star <- (p$beta3 * I1_star) + (p$beta4 * I2_star)
I_hum_star <- (lambda_star * Nh_eq) / (lambda_star + p$gamma + p$mu_hum)

#GRÁFICAS
layout(matrix(c(1,1,2,3), 2, 2, byrow = TRUE))

# GRÁFICA 1
plot(output$time, output$A/p$K, type="l", col="forestgreen", lwd=3, ylim=c(0,1.1),
     main="A. Cascada de Bioacumulación (Normalizada)", 
     ylab="Saturación / Prevalencia (0-1)", xlab="Tiempo (Días)", cex.main=1.2)
lines(output$time, output$I1/N1_eq, col="blue", lwd=3)
lines(output$time, output$I2/N2_eq, col="red", lwd=3)
legend("right", legend=c("Algas (Recurso)", "Herbívoros (I1)", "Barracudas (I2)"),
       col=c("forestgreen", "blue", "red"), lwd=3, bty="n", cex=1)
grid()

#GRÁFICA 2
plot(output$time, output$I1, type="l", col="blue", lwd=2, ylim=c(0, max(output$I1)*1.2),
     main="B. Puntos de Equilibrio Endémico", ylab="Número de Individuos", xlab="Tiempo")
lines(output$time, output$I2, col="red", lwd=2)
legend("right", legend=c("Pez 1", "Barracuda"), 
       col=c("blue", "red"), lwd=c(2,1), lty=c(1,2), bty="n", cex=0.7)
grid()

# GRÁFICA C: Salud Pública
plot(output$time, output$Ihum, type="l", col="purple", lwd=2,
     main="C. Brote Epidémico Humano (SIR)", ylab="Personas", xlab="Tiempo")
lines(output$time, output$Rhum, col="orange", lwd=2, lty=2)
legend("right", legend=c("Infectados Activos", "Total Recuperados"), 
       col=c("purple", "orange"), lwd=2, lty=c(1,2), bty="n", cex=0.8)
grid()
##
