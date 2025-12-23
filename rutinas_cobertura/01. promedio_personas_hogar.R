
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
  #
  
  
  base = readRDS(paste0("bases/ribd/", index[i], "/muestra_diciembre.rds")) %>%
    rename_all(tolower)%>% 
    rename(id_upm=id_conglomerado) %>% 
    mutate(id_hog=paste0(id_upm, panel, vivienda, hogar),
           numper = as.numeric(numper))
  
  
  ##########
  base1 <-base %>% 
    group_by(id_hog)%>% 
    summarise(provin = first(provin),
              area = first(area),
              numpers = mean(numper, na.rm=T))
  
  ##########
  
  pro_numpers <- base1 %>% 
    group_by(provin) %>% 
    summarise(
      total = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  ##########
  pro_numpers1 <- base1 %>% 
    filter(area ==1)%>% 
    group_by(provin) %>% 
    summarise(
      urbana = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  ##########
  pro_numpers2 <- base1 %>% 
    filter(area ==2)%>% 
    group_by(provin) %>% 
    summarise(
      rural = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  pro_numpers <- pro_numpers %>% 
    full_join(pro_numpers1,
              by = c("provin"))
  ###################################
  pro_numpers <- pro_numpers %>% 
    full_join(pro_numpers2,
              by = c("provin"))
  
  rm(pro_numpers1,pro_numpers2, base1, base)
  
  # base viviendas
  base_vivienda = read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                       use.value.labels = F,
                       to.data.frame = T)%>% 
    rename(id_upm = "id_conglomerado") %>% 
    mutate(id_upm = str_pad(str_trim(id_upm, side = "both"), 12, side = "left", pad ="0"),
           panelm = str_pad(str_trim(panelm, side = "both"), 3, side = "left", pad ="0"),
           vivienda = str_pad(str_trim(vivienda, side = "both"), 2, side = "left", pad ="0"),
           hogar = str_pad(str_trim(hogar, side = "both"), 2, side = "left", pad ="0"),
           id_hog=paste0(id_upm, panelm, vivienda, hogar),
           numper = as.numeric(numpers))
  
  
  
  
  ##########
  base1 <-base_vivienda %>% 
    group_by(id_hog)%>% 
    summarise(provin = first(prov),
              area = first(area),
              numpers = mean(numper, na.rm=T))
  
  
  
  ##########
  
  pro_campo <- base1 %>% 
    group_by(provin) %>% 
    summarise(
      total_c = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  ##########
  pro_campo1 <- base1 %>% 
    filter(area ==1)%>% 
    group_by(provin) %>% 
    summarise(
      urbana_c = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  
  ##########
  pro_campo2 <- base1 %>% 
    filter(area ==2)%>% 
    group_by(provin) %>% 
    summarise(
      rural_c = mean(numpers,na.rm = T))%>% 
    arrange(provin)
  
  
  ###################################
  pro_numpers <- pro_numpers %>% 
    full_join(pro_campo,
              by = c("provin"))
  
  
  ###################################
  pro_numpers <- pro_numpers %>% 
    full_join(pro_campo1,
              by = c("provin"))
  
  
  ###################################
  pro_numpers <- pro_numpers %>% 
    full_join(pro_campo2,
              by = c("provin"))%>% 
    mutate(dif1=((urbana/urbana_c)/urbana),
           dif2=((rural/rural_c)/rural),
           dif3=(total/total_c)/total)%>% 
    select(urbana,urbana_c,dif1,rural,rural_c,dif2,total,total_c,dif3)
  
  
  names(pro_numpers)
  
  rm(pro_campo,pro_campo1,pro_campo2,base1,base_vivienda)
  
export(pro_numpers, overwrite =T, paste0("cobertura/Resultados/1.pro_numpers_", index[i], ".xlsx"))
  
  
  readline(prompt="Presiona [enter] para continuar.")
  

