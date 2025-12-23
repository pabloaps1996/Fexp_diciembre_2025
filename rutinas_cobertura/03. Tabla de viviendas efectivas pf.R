
rm(list = ls())

# Libreria
library(readr)
library(haven)
library(rio)
library(dplyr)
library(foreign)
library(tidyverse)

index <- list.files("bases/ribd/")
i=1

# base base_viviendaiendas
base_vivienda= read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                         use.value.labels = F,
                         to.data.frame = T)

base = readRDS(paste0("bases/ribd/", index[i], "/muestra_diciembre.rds")) %>%
  rename_all(tolower)


names(base_vivienda)<-tolower(names(base_vivienda))


base_vivienda <-base_vivienda%>%
  mutate(ciudad=str_trim(ciudad,side = "both"),
         ciudad=str_pad(ciudad,6,"left",pad ="0"),
         vivienda=str_trim(vivienda,side = "both"),
         id_conglomerado=str_trim(id_conglomerado,side = "both"),
         vivienda=str_pad(vivienda,2,"left",pad ="0"),
         id_upm=str_pad(id_conglomerado,12,"left",pad ="0"),
         hogar=str_trim(hogar,side = "both"),
         id_hog=paste0(id_upm,vivienda,hogar),
         dupli=duplicated(id_hog),
         prov=str_trim(prov,side = "both"),
         prov=as.character(prov),
         prov=str_pad(prov,2,"left",pad ="0"),
         provin=prov) %>%
  filter(resumen==1) %>%
  filter(hogar==1)

n_distinct(base_vivienda$id_hog)
table(base_vivienda$hogar, useNA = "ifany")
table(base_vivienda$dupli, useNA = "ifany")
table(base_vivienda$provin, useNA = "ifany")

# creacion variable rnatura
base_vivienda <- base_vivienda %>%
  # filter(resumen==1)%>%
  mutate(provin=str_pad(provin,2,"left","0"),
         rnatura=ifelse(provin=="01" | provin=="02" | provin=="03" | provin=="04" | provin=="05" 
                        | provin=="06"| provin=="10" | provin=="11"| provin=="17" | provin=="18" | provin=="23","1",
                        ifelse(provin=="07" |provin=="08" | provin=="09" | provin=="12" | provin=="13" | provin=="24" | provin=="90","2",
                               ifelse(provin=="14" | provin=="15" | provin=="16" | provin=="19" | provin=="21" | provin=="22","3",
                                      ifelse(provin=="20","4","p")))))

table(base_vivienda$rnatura, useNA = "ifany")

# creación variable ndominio
base_vivienda <-base_vivienda %>%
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
                                                                                                ifelse(rnatura=="4","12",NA)))))))))))))

table(base_vivienda$dominio, useNA = "ifany")

#  base de Marco de UPM
mmm <- list.files(paste0("bases/marco upm/", substr(index[i], 1, 4),"/" ))

marco_upm <- readRDS(paste0("bases/marco upm/", substr(index[i], 1, 4),"/", mmm ))


marco_upm <- select(marco_upm , id_conglomerado=id_upm,estrato=est,estrato1=estrato)

base_viviendaiendas <- left_join(base_vivienda,marco_upm , by="id_conglomerado")
table(base_viviendaiendas$estrato, useNA = "ifany")

base <- left_join(base,marco_upm , by="id_conglomerado")
table(base$estrato, useNA = "ifany")

# Tabla del numero de base_viviendaiendas por dominio y por estrato
tabla <- as.data.frame.matrix(table(base_viviendaiendas$dominio,base_viviendaiendas$estrato)) 

colnames(tabla) <- c("Alto", "Medio", "Bajo","Sin clasificar")

tabla$Total = rowSums (tabla[ , 1:4])

apoyo1 <-tabla%>%
  summarise_all(sum)
tabla <- rbind(tabla,apoyo1)


# Tabla del numero de base_viviendaiendas por dominio y por estrato
tabla1 <- as.data.frame.matrix(table(base$dominio,base$estrato)) 

colnames(tabla1) <- c("Alto", "Medio", "Bajo","Sin clasificar")

tabla1$Total = rowSums (tabla1[ , 1:4])


apoyo <-tabla1%>%
  summarise_all(sum)

nombres <- c("13")
rownames( apoyo ) <- nombres

tabla1 <- rbind(tabla1,apoyo)

tabla1 <- (tabla1/10) 

tabla1 <- (tabla1*7) 

export(tabla, overwrite =T, paste0("cobertura/Resultados/3.tabla_efectiva_", index[i], ".xlsx"))
export(tabla, "./PPT/3.tabla_efectiva.xlsx")
apoyo2 <- round(((tabla1/9016)*100),digits = 2)
apoyo3 <- round(((tabla/9016)*100),digits = 2)
apoyo4 <- apoyo2 -apoyo3



resultados <- apoyo4%>% 
  mutate(grupos= as.character(seq(1, 13)))


#creación variable ngrupos
resultados <- mutate(resultados,ngrupos = ifelse(grupos=="1","Quito",
                                                 ifelse(grupos=="2","Guayaquil",
                                                        ifelse(grupos=="3","Cuenca",
                                                               ifelse(grupos=="4","Machala",
                                                                      ifelse(grupos=="5","Ambato",
                                                                             ifelse(grupos=="6","Resto Sierra Urbano",
                                                                                    ifelse(grupos=="7","Resto Costa Urbano",
                                                                                           ifelse(grupos=="8","Amazonia Urbano",
                                                                                                  ifelse(grupos=="9","Sierra Rural",
                                                                                                         ifelse(grupos=="10","Costa Rural",
                                                                                                                ifelse(grupos=="11","Amazonia Rural",
                                                                                                                       ifelse(grupos=="12","Región Insular",
                                                                                                                              ifelse(grupos=="13","Total",NA))))))))))))))
resultados <- as.data.frame.matrix(  resultados)

resultados <- resultados %>%
  select("Dominio"="ngrupos")

resultados <- cbind(resultados,apoyo2,apoyo3,apoyo4)



saveRDS(resultados, paste0("resultados/Estimacion_cobertura.rds"))

readline(prompt="Presiona [enter] para continuar.")



