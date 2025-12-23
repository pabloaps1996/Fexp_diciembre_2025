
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
  
  #  base de Marco de UPM
  mmm <- list.files(paste0("bases/marco upm/", substr(index[i], 1, 4),"/" ))
  marco_upm <- readRDS(paste0("bases/marco upm/", substr(index[i], 1, 4),"/", mmm ))
  
  marco_upm %>% count()
  
  
  #
  base1 = readRDS(paste0("bases/ribd/", index[i], "/muestra_diciembre.rds")) %>%
    rename_all(tolower)%>% 
    rename(id_upm=id_conglomerado) 
  
  
  # unión de bases
  muestra <- left_join(x = base1, 
                       y = marco_upm, 
                       by = "id_upm")
  
  apoyo <- muestra %>% select(Provincia=provin, nprovin) 
  apoyo <- apoyo %>%  group_by(Provincia) %>% 
    summarise(nprovin=first(nprovin))
  
  
  #  a nivel de estratos
  t2 <- data.frame(table(muestra$provin, muestra$est))
  colnames(t2) <- c("Provincia", "Estrato", "Muestra")
  t2 <- t2 %>% 
    mutate(Estrato =  ifelse(Estrato == "1", "Alto", 
                             ifelse(Estrato == "2", "Medio",
                                    ifelse(Estrato == "3", "Bajo", "Sin clasificar"))),
           Original = (Muestra/10)*7,
           Reemplazo  = (Muestra/10)*3)
  
  
  # base viviendas
  base_vivienda = read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                            use.value.labels = F,
                            to.data.frame = T)%>% 
    rename(id_upm = "id_conglomerado") %>% select(-area)
  
  count(base_vivienda)
  
  base_vivienda <- base_vivienda  %>% filter(hogar==1)
  count(base_vivienda)
  
  
  
  # unión de bases
  base <- left_join(x = base_vivienda, 
                    y = marco_upm, 
                    by = "id_upm")
  count(base)
  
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
  
  
  # a nivel de provincia, estratos y originales
  reemplazo <- base %>% filter(reemplazo==1 & resumen==1)
  ap4<- data.frame(table(reemplazo$prov, reemplazo$est))
  colnames(ap4) <- c("Provincia", "Estrato", "Reemplazo_efectiva")
  base_str_reem <- ap4 %>% select(Reemplazo_efectiva)
  
  
  provi <-reemplazo$prov
  
  t2  <- filter(t2, Provincia   %in% provi)
  
  base <- filter(base, prov  %in% provi)
  
  
  
  ## a nivel de provincia y estratos
  base_prv_str <- data.frame(table(base$prov, base$est)) 
  
  colnames(base_prv_str) <- c("Provincia", "Estrato", "Investigadas")
  base_prv_str <- base_prv_str %>% select(Investigadas)
  
  # a nivel de provincia, estratos y efectivas
  efectivas <- base %>% filter(resumen==1)
  ap2<- data.frame(table(efectivas$prov, efectivas$est))
  colnames(ap2) <- c("Provincia", "Estrato", "Efectivas")
  base_efe_str <- ap2 %>% select(Efectivas)
  
  # a nivel de provincia, estratos y originales
  original <- base %>% filter(reemplazo==0 & resumen==1)
  ap3<- data.frame(table(original$prov, original$est))
  colnames(ap3) <- c("Provincia", "Estrato", "Original_efectiva")
  base_str_ori <- ap3 %>% select(Original_efectiva)
  
  
  
  
  
  
  
  prov_str <- cbind(t2, base_prv_str, base_efe_str, base_str_ori, base_str_reem ) %>% 
    filter(Muestra !=0) %>% 
    mutate(prop_inv = round((Investigadas/Muestra)*100,digit=2), # proporcion de viv investigadas por submuestreo
           prop_efe = round((Efectivas/Muestra)*100,digit=2), # proporcioón de viv efect por submuestro
           prop_efe_inv = round((Efectivas/Investigadas)*100,digit=2),
           prop_or_efec = round((Original_efectiva/Original)*100,digit=2),
           prop_or_remp = round((Reemplazo_efectiva/Reemplazo)*100,digit=2),
           tot_investigadas  = round((Efectivas/Original)*100,digit=2))
  
  
  prov_str <- left_join(apoyo,prov_str, "Provincia") 
  
  
  export(prov_str, overwrite =T, paste0("cobertura/Resultados/2.proporcion_prov_str_efect_", index[i], ".xlsx"))
  saveRDS(prov_str, paste0("resultados/2.proporcion_prov_str_efect_",index[i],".rds"))

  readline(prompt="Presiona [enter] para continuar.")
  


