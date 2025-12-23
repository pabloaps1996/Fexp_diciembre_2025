
rm(list = ls())

# Libreria
library(dplyr)
library(foreign)
library(stringr)
library(readxl)
library(fastDummies)
library(rio)
library(readr)
library(haven)
library(tidyverse)


index <- list.files("bases/ribd/")
i=1
for(i in 1:length(index)){
  
  # base base_viviendaiendas
  base <- read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                    use.value.labels = F,
                    to.data.frame = T)
  
  
  Cobertura <- base%>%
    mutate(id_conglomerado=str_pad(id_conglomerado,12,pad ="0"))%>%
    rename_all(tolower)%>%
    mutate(ciudad=paste0(prov,cant,parr))
  
  # total personas en la muestra
  apoyo <- summarise(group_by(Cobertura, id_conglomerado),
                     totper=sum(numpers))
  
  # Construcción de la variable resumen
  
  Cobertura <- Cobertura %>%
    filter(hogar<=1)%>% 
    mutate(resumen=factor(resumen,
                          levels = 1:13,
                          labels = c("tcomp", "trecha", "tnadie", "ttemp",
                                     "tdeso", "tcons", "tdest", "tnego",
                                     "totras", "tnc", "tnapa", "tnequi", "tninv"))) %>%  
    dummy_columns(select_columns = "resumen")
  
  
  Cobertura <- Cobertura %>%
    mutate(# creacion variable rnatura
      rnatura = ifelse(prov=="01" | prov=="02" | prov=="03" |
                         prov=="04" | prov=="05" | prov=="06"|
                         prov=="10" | prov=="11"| prov=="17" |
                         prov=="18" | prov=="23", "1",
                       ifelse(prov=="07" |prov=="08" | prov=="09" | prov=="12" |
                                prov=="13" | prov=="24"| prov=="90", "2",
                              ifelse(prov=="14" | prov=="15" | prov=="16" |
                                       prov=="19" | prov=="21" | prov=="22", "3",
                                     ifelse(prov=="20", "4", NA))))) %>% 
    # creación variable ndominio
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
                                                                                                  ifelse(rnatura=="4","12", NA)))))))))))))
  
  
  print(table(Cobertura$rnatura, useNA = "ifany"))
  print(table(Cobertura$dominio, useNA = "ifany"))
  print(table(Cobertura$rgnl, useNA = "ifany"))
  
  # Agrupar el total de Viviendas de diferentes características por UMP
  
  Cobertura <- summarise(group_by(Cobertura, id_conglomerado),
                         rnatura=first(rnatura),
                         dominio=first(dominio),
                         rgnl=first(rgnl),
                         tcomp=sum(resumen_tcomp))
  
  
  apply(is.na(Cobertura), 2, sum)
  
  
  #
  dominio<-as.data.frame.matrix(table(Cobertura$tcomp,Cobertura$dominio)) 
  dominio$total = rowSums (dominio[ , 1:12])
  
  #
  rgnl <- as.data.frame.matrix(table(Cobertura$tcomp,Cobertura$rgnl)) 
  rgnl$total = rowSums ( rgnl[ , 1:4])
  #

  
  rnatura<- as.data.frame.matrix(table(Cobertura$tcomp,Cobertura$rnatura))
  #rnatura$total = colSums (rnatura[ , 1:4])

  rnatura$total = rowSums (rnatura[ , 1:4])
  
  #
  Resultados <- createWorkbook()
  
  # Add some sheets to the workbook
  addWorksheet(Resultados, "dominio")
  addWorksheet(Resultados, "rgnl")
  addWorksheet(Resultados, "rnatura")
  
  # Write the data to the sheets
  
  writeData(Resultados, "dominio", x = dominio,row.names = T)
  writeData(Resultados, "rgnl", x = rgnl,row.names = T)
  writeData(Resultados, "rnatura", x = rnatura,row.names = T)
  
  #
  saveWorkbook(Resultados,overwrite =T,paste0("cobertura/Resultados/5.upm_cobertura_enemdu_", index[i], ".xlsx"))
  #
  readline(prompt="Presiona [enter] para continuar.")
  
}

