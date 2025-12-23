



rm(list = ls())

# Libreria
library(openxlsx)
library(readr)
library(haven)
library(rio)
library(dplyr)
library(foreign)
library(tidyverse)

index <- list.files("bases/ribd/")
i=1
#for(i in 1:length(index)){
  
  # base base_viviendaiendas
  base= read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                  use.value.labels = F,
                  to.data.frame = T)
  
  count(base)
  
  
  base <- base %>% filter(hogar==1)
  
  
  ### creacion de variable 
  base <- base %>% mutate(
    # creación de las regiones naturares
    rnatura = ifelse(prov=="01" | prov=="02" | prov=="03" |
                       prov=="04" | prov=="05" | prov=="06"|
                       prov=="10" | prov=="11"| prov=="17" |
                       prov=="18" | prov=="23", "1",
                     ifelse(prov=="07" |prov=="08" | prov=="09" | prov=="12" |
                              prov=="13" | prov=="24", "2",
                            ifelse(prov=="14" | prov=="15" | prov=="16" |
                                     prov=="19" | prov=="21" | prov=="22", "3",
                                   ifelse(prov=="20", "4", NA))))) %>% 
    #  creación de los 12 dominio
    mutate(dominio = ifelse(ciudad=="170150" & area==1,"01",
                            ifelse(ciudad=="090150" & area==1,"02",
                                   ifelse(ciudad=="010150" & area==1,"03",
                                          ifelse(ciudad=="070150" & area==1,"04",
                                                 ifelse(ciudad=="180150" & area==1,"05",
                                                        ifelse(rnatura=="1" & !(ciudad %in% c("010150", "170150", "180150")) & area==1,"06",
                                                               ifelse(rnatura=="2" & !(ciudad %in% c("070150", "090150")) & area==1,"07",
                                                                      ifelse(rnatura=="3" & area==1,"08",
                                                                             ifelse(rnatura=="1" & area==2,"09",
                                                                                    ifelse(rnatura=="2" & area==2,"10",
                                                                                           ifelse(rnatura=="3" & area==2,"11",
                                                                                                  ifelse(rnatura=="4","12", NA))))))))))))) %>% 
    # Creación de las viviendas de reemplazo
    mutate(reemplazo = ifelse(vivienda >= 8, 1, 0))
  
  print(table(base$rnatura, useNA = "ifany"))
  print(table(base$dominio, useNA = "ifany"))
  print(table(base$rgnl, useNA = "ifany"))
  
  table(base$reemplazo,useNA = "ifany")
  
  # Viviendas sin reemplazo
  vv_originales <- base %>%  filter(reemplazo==0)
  count(vv_originales)
  
  # vivienda con reemplazo
  vv_r <- base %>%  filter(reemplazo==1)
  count(vv_r)
  
  #-------------------------------  Dominio   -----------------------------------#
  # resumen por dominios
  dom <- table(vv_originales$resumen, vv_originales$dominio)
  
  # total de cada dominio
  t_dom <- table(vv_originales$dominio)
  
  # unión de tablas
  vorig_dom <- data.frame(rbind(dom, t_dom))
  
  # total de cada novedad
  vorig_dom <- vorig_dom %>% mutate(Total = X01 + X02 + X03 + X04 + X05 + X06 + X07 + X08 + X09 + X10 + X11 + X12)
  
  # nombres
  nombres <- c("Completa","Rechazo", "Nadie en casa", "viv. temporal", "viv desocupada", 
               "viv construccion", "Viv destruida", "Negocio", "Otra razón", "Total")
  
  nms_5cid <- c("Quito", "Guayaquil", "Cuenca", "Machala", "Ambato", "Resto Sierra Urbano", 
                "Resto Costa Urbano", "Amazonia urbano", "Sieraa rural", "Costa rural", 
                "Amazonia rural", "Region insular", "Total")
  
  rownames(vorig_dom) <- nombres
  colnames(vorig_dom) <- nms_5cid
  
  
  # vivienda de reemplazo
  vv_rmp <- table(vv_r$resumen, vv_r$dominio)
  
  # total de cada dominio
  t_rmp <- table(vv_r$dominio)
  
  # unión de tablas
  vrmp_dom <- data.frame(rbind(vv_rmp, t_rmp)) 
  
  # total de cada novedad
  vrmp_dom <- vrmp_dom %>% mutate(Total = X01 + X02 + X03 + X04 + X05 + X06 + X07 + X08 + X09 + X10 + X11 + X12)
  
  # nombres
  rownames(vrmp_dom) <- nombres
  colnames(vrmp_dom) <- nms_5cid
  
  
  #-------------------------------  Regional  -----------------------------------#
  # resumen por cada region
  rgl <- table(vv_originales$resumen, vv_originales$rgnl)
  
  # total de cada dominio
  t_rgl <- table(vv_originales$rgnl)
  
  # unión de tablas
  vorig_rgl <- data.frame(rbind(rgl, t_rgl))
  
  # total de cada novedad
  vorig_rgl <- vorig_rgl %>% mutate(Total = X1 + X2 + X3 + X4)
  
  # nombres
  nms_rgl <- c("Norte", "Litoral", "Centro", "Sur", "Total")
  
  rownames(vorig_rgl) <- nombres
  colnames(vorig_rgl) <- nms_rgl
  
  
  # vivienda de reemplazo
  vv_rmp <- table(vv_r$resumen, vv_r$rgnl)
  
  # total de cada dominio
  t_rmp <- table(vv_r$rgnl)
  
  # unión de tablas
  vrmp_rgl <- data.frame(rbind(vv_rmp, t_rmp)) 
  
  # total de cada novedad
  vrmp_rgl <- vrmp_rgl %>% mutate(Total = X1 + X2 + X3 + X4)
  
  # nombres
  rownames(vrmp_rgl) <- nombres
  colnames(vrmp_rgl) <- nms_rgl
  
  
  
  #-----------------------------  Region natural  -------------------------------#
  # resumen por cada por cada region natural
  rn <- table(vv_originales$resumen, vv_originales$rnatura)
  
  # total de cada region natural
  t_rn <- table(vv_originales$rnatura)
  
  # unión de tablas
  vorig_rn <- data.frame(rbind(rn, t_rn)) 
  
  # total de cada novedad
  vorig_rn <- vorig_rn %>% mutate(Total = X1 + X2 + X3 + X4)
  
  # nombres
  nms_rn <- c("Sierra", "Costa", "Amazonia", "Insular", "Total")
  
  rownames(vorig_rn) <- nombres
  colnames(vorig_rn) <- nms_rn
  
  # vivienda de reemplazo
  vv_rmp <- table(vv_r$resumen, vv_r$rnatura)
  
  # total de cada region natural
  t_rmp <- table(vv_r$rnatura)
  
  # unión de tablas
  vrmp_rn <- data.frame(rbind(vv_rmp, t_rmp))
  
  # total de cada novedad
  vrmp_rn <- vrmp_rn %>% mutate(Total = X1 + X2 + X3 + X4)
  
  # nombres
  rownames(vrmp_rn) <- nombres
  colnames(vrmp_rn) <- nms_rn
  
  #
  Resultados <- createWorkbook()
  
  # Add some sheets to the workbook
  addWorksheet(Resultados, "vorig_dom")
  addWorksheet(Resultados, "vrmp_dom")
  addWorksheet(Resultados, "vorig_rgl")
  addWorksheet(Resultados, "vrmp_rgl")
  addWorksheet(Resultados, "vorig_rn")
  addWorksheet(Resultados, "vrmp_rn")
  
  # Write the data to the sheets
  
  writeData(Resultados, "vorig_dom", x = vorig_dom,row.names = T)
  writeData(Resultados, "vrmp_dom", x = vrmp_dom,row.names = T)
  writeData(Resultados, "vorig_rgl", x = vorig_rgl,row.names = T)
  writeData(Resultados, "vrmp_rgl", x = vrmp_rgl,row.names = T)
  writeData(Resultados, "vorig_rn", x = vorig_rn,row.names = T)
  writeData(Resultados, "vrmp_rn", x = vrmp_rn,row.names = T)
  #
  saveWorkbook(Resultados,overwrite =T,paste0("cobertura/Resultados/4.vivienda_cobertura_enemdu_", index[i], ".xlsx"))
#
  




