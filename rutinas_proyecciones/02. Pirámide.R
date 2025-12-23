
rm(list = ls())

library(rio)
library(glue)
library(tidyverse)
library(pyramid)


index <- list.files("bases/ribd/")

for(i in 1:length(index)){
  
  source("rutinas_proyecciones/funciones/pyramidf.R")
  #
  # lectura de los datos de proyecciones
  #
  base <- read_rds("Tratamiento_pp_vrs2/productos/td_pp_jun21-dic23_vrs2.rds")
  
  #
  
  # Base de personas
  base <- base%>%
    mutate_if(is.factor,as.character)%>% 
    mutate(edad =edad,
           sexo=sexo) %>% 
    select(edad,sexo,poblacion=abr_23) %>% # cambiar el mes
    mutate(poblacion=as.numeric(poblacion))
  
  base <-base%>% 
    mutate(sexo=factor(sexo,
                       levels = 1:2,
                       labels = c("Hombres", "Mujeres"))) 
  
  #
  
  Hombres <- base%>% 
    filter(sexo=="Hombres")%>%
    group_by(edad) %>%
    summarise(Hombres=sum(poblacion))
  
  #
  Mujeres <- base%>% 
    filter(sexo=="Mujeres")%>% 
    group_by(edad) %>%
    summarise(Mujeres=sum(poblacion))
  
  
  # base viviendas panel ABC
  
  Pop_proyectada <- left_join(Hombres, Mujeres, by = "edad") %>% 
    select(Hombres, Mujeres,edad)
  
  Pop_proyectada <-data.frame(Pop_proyectada) %>% 
    filter(edad<=98)
  
  
  
  ################################
  
  # Base de personas
  base_fexp <- readRDS(paste0("./bases/tratadas/personas_fexp/personas_fexp_cal_",
                              index[i],".rds"))
  #
  
  
  poblacion <-xtabs(fexp_cal_upm~edad+sexo, data = base_fexp)
  
  
  poblacion <- as.matrix.data.frame(poblacion)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames(poblacion) <- tabla_nom 
  #
  
  poblacion_enemdu <- as.data.frame(poblacion)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_enemdu <- cbind(poblacion,edad)
  
  #####################################
  poblacion_enemdu  <-data.frame(poblacion_enemdu )
  
  
  #######################################
  poblacion_n <-xtabs(t_a~edad+sexo, data = base_fexp)
  
  
  poblacion_n <- as.matrix.data.frame(poblacion_n)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames( poblacion_n) <- tabla_nom 
  #
  
  poblacion_n <- as.data.frame( poblacion_n)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_n <- cbind( poblacion_n,edad)
  
  #####################################
  poblacion_n  <-data.frame(poblacion_n)
  
  ####################################
  base_urb <- base_fexp %>% 
    filter(area==1)
  
  poblacion_urbe <-xtabs(fexp_cal_upm~edad+sexo, data = base_urb)
  
  
  poblacion_urbe <- as.matrix.data.frame(poblacion_urbe)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames(poblacion_urbe) <- tabla_nom 
  #
  
  poblacion_enemdu_urb <- as.data.frame(poblacion_urbe)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_enemdu_urb <- cbind(poblacion_urbe,edad)
  
  ##############
  poblacion_urb <-xtabs(t_a~edad+sexo, data = base_urb)
  
  
  poblacion_urb <- as.matrix.data.frame(poblacion_urb)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames( poblacion_urb) <- tabla_nom 
  #
  
  poblacion_urb <- as.data.frame( poblacion_urb)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_urb <- cbind( poblacion_urb,edad)
  
  #####################################
  poblacion_urb  <-data.frame(poblacion_urb)
  
  # ########
  
  
  #
  
  base_rur <- base_fexp %>% 
    filter(area==2)
  
  
  poblacion_rure <-xtabs(fexp_cal_upm~edad+sexo, data = base_rur)
  
  
  poblacion_rure <- as.matrix.data.frame(poblacion_rure)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames(poblacion_rure) <- tabla_nom 
  #
  
  poblacion_enemdu_rure <- as.data.frame(poblacion_rure)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_enemdu_rur <- cbind(poblacion_rure,edad)
  
  #####
  poblacion_rur <-xtabs(t_a~edad+sexo, data = base_rur)
  
  
  poblacion_rur <- as.matrix.data.frame(poblacion_rur)
  tabla_nom  <- c("Hombres", "Mujeres")
  colnames( poblacion_urb) <- tabla_nom 
  #
  
  poblacion_rur <- as.data.frame(poblacion_rur)
  
  edad  <- summarise(group_by(base_fexp,edad))%>%
    mutate(edad=as.numeric(edad))
  
  poblacion_rur <- cbind(poblacion_rur,edad)
  
  #####################################
  poblacion_rur  <-data.frame(poblacion_rur)
  
  
  
  # ########
  
  saveRDS(Pop_proyectada, paste0("resultados/Pop_proyectada.rds"))
  saveRDS(poblacion_enemdu, paste0("resultados/poblacion_enemdu.rds"))
  saveRDS(poblacion_enemdu_urb, paste0("resultados/poblacion_enemdu_urb.rds"))
  saveRDS(poblacion_enemdu_rur, paste0("resultados/poblacion_enemdu_rur.rds"))
  saveRDS(poblacion_n, paste0("resultados/poblacion_n.rds"))
  saveRDS(poblacion_urb, paste0("resultados/poblacion_urb.rds"))
  saveRDS(poblacion_rur, paste0("resultados/poblacion_rur.rds"))
  
  
  # ESTIMACIÓN DE LA POBLACIÓN ECUADOR
  plot(c(0,100), c(0,100), type="n", frame=FALSE, axes=FALSE, xlab="Población en millones", ylab="", 
       main="ESTIMACIÓN DE LA POBLACIÓN ECUADOR ENERO 2023")
  ########
  pyramidgv (Pop_proyectada, frame=c(10, 80, 0, 100), Clab="Edad", Lcol="midnightblue", Rcol="darkred",
           Cstep=5, Laxis=0:4*40000, AxisFM="d")
    
  pyramidgv (poblacion_enemdu, frame=c(10, 80, 0, 100), Clab="", Lcol="deepskyblue", Rcol="deeppink",
           Ldens=10, Rdens=10, Cstep=5, Laxis=0:4*40000, AxisFM="d")
  
  legend("right",  fill=c("midnightblue","darkred","deepskyblue","deeppink"), density=c(NA,NA,NA,NA), bty = "n",
         legend=c("Población Proyectada Hombres", "Población Proyectada Mujeres", "ENEMDU Hombres", "ENEMDU Mujeres"), cex=0.5,x = "topright")
  
  readline(prompt="Presiona [enter] para continuar.")
  
}


par(mfrow = c(1,2))


plot(c(0,100), c(0,100), type="n", frame=T, axes=T, xlab="Población en millones aréa urbana", ylab="", 
     main=" ")

########
pyramidgv (poblacion_enemdu_urb, frame=c(10, 80, 0, 100), Clab="Edad", Lcol="midnightblue", Rcol="darkred",
           Cstep=5, Laxis=0:4*40000, AxisFM="d")

pyramidgv (poblacion_urb, frame=c(10, 80, 0, 100), Clab="", Lcol="deepskyblue", Rcol="deeppink",
           Ldens=10, Rdens=10, Cstep=5, Laxis=0:4*70, AxisFM="d")


plot(c(0,100), c(0,100), type="n", frame=T, axes=T, xlab="Población en millones aréa rural", ylab="", 
     main=" ")
########
pyramidgv (poblacion_enemdu_rur, frame=c(10, 80, 0, 100), Clab="Edad", Lcol="midnightblue", Rcol="darkred",
           Cstep=5, Laxis=0:4*40000, AxisFM="d")

pyramidgv (poblacion_rur, frame=c(10, 80, 0, 100), Clab="", Lcol="deepskyblue", Rcol="deeppink",
           Ldens=10, Rdens=10, Cstep=5, Laxis=0:4*70, AxisFM="d")

