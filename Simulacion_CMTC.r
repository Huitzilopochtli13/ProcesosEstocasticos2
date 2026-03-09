#---------------------------------------------------------#
#Universidad Nacional Autonóma de México
#Facultad de Ciencias
#Procesos Estocásticos 2
#Profesor: Orlando René Martínez Medrano
#Ayudante: Huitzil Sánchez Martínez
#Programa: Simulacion_CMTC.r
#Objetivo: Simular una Cadena de Markov a Tiempo Continuo a partir
#          del algoritmo desarrollado en la ayudantía.
#Fecha: Lunes 09/03/2026
#---------------------------------------------------------#
#¡Comenzamos! :)
#---------------------------------------------------------#
#Paso 1. Materia prima. Le damos:
#-Un espacio de estados = {1,2,3,...,N}
#-Un estado inicial i.
#-Las tasas = {g_1,g_2,g_3,...,g_N}
#-Las probabilidades de transición P_ij con i,j en {1,2,3,...,N}
#---------------------------------------------------------#
estados <- c(1,2,3)
estado_inicial <- 1 
tasas <- c(0.2,0.4,3.14)     #Tasas de salida. 
P <- matrix(c(0.0, 0.5, 0.5, #Matriz asociada a la cadena de saltos.
              0.7, 0.0, 0.3, 
              0.7, 0.3, 0.0), nrow =3 , byrow = TRUE)

#¿Cuánto tiempo durará nuestra simulación?
tiempo_maximo <- 10

tiempo_actual <- 0 #Iniciamos en t=0
estado_actual <- estado_inicial #Aquí comienza nuestro estado actual.

#Guardamos nuestra trayectoria
tiempos_salto <- c(0) 
trayectoria   <- c(estado_actual) #Aquí iré guardando el correspondiente estado de la cadena.

#A continuación, un ciclo while
while(tiempo_actual < tiempo_maximo){
  i <- which(estados == estado_actual) #Analizo en que estado estoy.
  
  #¿Qué pasa si alguna tasa es 0?
  # Si g_i = 0, el proceso ya no abandona ese estado.
  # En paabras: el tiempo de espera en ese estado es infinito,
  if(tasas[i] == 0){
    break #Terminamos con el bucle.
  }
  else{
    #---------------------------------------------------------#
    #Paso 2. Tiempo exponencial
    #Simulamos un T_i~Exp(g_i)
    #Es el tiempo en el que la cadena permanecerá el dicho estado.
    #---------------------------------------------------------#
    tiempo_de_espera_i <- rexp(1, rate = tasas[i])
    tiempo_actualizado <- tiempo_actual + tiempo_de_espera_i
    
    #¿Qué pasa si en el siguiente salto se rebasa el límite temporal?
    #Terminamos la simulación.
    if(tiempo_actualizado > tiempo_maximo){
      break
    }
    else{
      #---------------------------------------------------------#
      #Paso 3.
      #Cuando suene nuestro reloj exponencial, elegimos un nuevo estado k
      #en {1,2,3,...,N}
      #con probabilidad P_ik con k en {1,2,3,...,N}, donde i esla fila de P
      #---------------------------------------------------------#
      nuevo_estado_k <- sample(estados, size = 1, prob = P[i,])
      
      #Actualizamos el tiempo y el estado.
      tiempo_actual <- tiempo_actualizado
      estado_actual <- nuevo_estado_k
      
      #Guardamos el salto.
      tiempos_salto <- c(tiempos_salto,tiempo_actual)
      trayectoria   <- c(trayectoria, estado_actual)
      
      #---------------------------------------------------------#
      #Paso 4 y 5.
      #Desde el nuevo estado k, simulamos otro tiempo T_k~Exp(g_k)
      #y luego elegimos otro estado l con probabilidad P_kl con 
      #l en {1,2,3,...,N}
      #El while se encarga de hacer esta magia.
    }
  }
}
tiempos_finales <- c(tiempos_salto,tiempo_maximo)#Considero el tiempo final para cerrar con el intervalo.

#---------------------------------------------------------#
#Imprimimos nuestra trayectoria.
#---------------------------------------------------------#

cat("Simulación de la trayectoria:\n")
for (k in 1:length(trayectoria)) {
  cat("Desde t = ", round(tiempos_salto[k], 3),
      " a t = ", round(tiempos_finales[k + 1], 3),
      " estamos en el estado ", trayectoria[k], "\n", sep = "")
}

#---------------------------------------------------------#
#Visualizamos nuestra trayectoria.
#---------------------------------------------------------#

plot(x=c(0,tiempo_maximo), y=c(min(estados),max(estados)), 
     type = "n",
     xlab = "Tiempo",
     ylab = "Estados",
     main = "Trayectoria de una Cadena de Markov a Tiempo Continuo",
     yaxt = "n")

axis(2, at = estados)

for(k in 1:length(trayectoria)){ #Sup. que tiene una longitud de m.
  #Para poder dibujar segmentos horizontales.
  #Funciones constantes por trozos
  segments(x0 = tiempos_salto[k], #comienzo del intervalo.
           y0 = trayectoria[k], #estado en dicho intervalo
           x1 = tiempos_finales[k+1], #final del intervalo
           y1 = trayectoria[k],
           lwd =2)
  #Para poder dibujar una línea punteada horizontal. 
  #Nos ayuda a visualizar el salto instantáneo entre un estado y el siguiente.
  if(k<length(trayectoria)){
    segments(x0 = tiempos_finales[k+1],
             y0 = trayectoria[k],
             x1 = tiempos_finales[k+1],
             y1 = trayectoria[k+1],
             lty =2)
  }
}










