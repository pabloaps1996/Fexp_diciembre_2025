# Factores de expansion ENEMDU paneles nuevos 
# mayo ## 212
memory.profile()

rm(list=ls())
#
library(tidyverse)
library(magrittr)
library(rio)

index <- list.files("bases/ribd/")
i=1



#  1. base de Marco de UPM

## marco de viviendas 2022

marco_viv <- import("D:/resp_ppenafiel/respaldos2/Nuev/NuevaEnemdu/Marcos finales/Viviendas/marco2010_actualizado_precenso22.rds")


marco_viv<- marco_viv|>
  mutate(man =  str_pad(str_trim(man, side = "both"), 4, "left", "0" ),
         n_edif =  str_pad(str_trim(n_edif, side = "both"), 4, "left", "0" ),
         n_viv = str_pad(str_trim(n_viv, side = "both"), 4, "left", "0" ),
         id_viv = paste0(pro,can,par,zon,sec,man,
                         n_edif,n_viv))


marco_upm <- marco_viv %>%  
             group_by(id_upm) %>%  
             summarise(viv = n_distinct(id_viv))


muestra_actualizada_1 <-  readRDS("D:/resp_ppenafiel/respaldos2/Fexp puntuales/2025/12_Diciembre/p2/Fexp_ENEMDU_UPM_Diciembre_2025//bases/ribd/202512/muestra_diciembre.rds") %>%  
                          filter(cartografia == "PRECENSO-2022") %>%  
                          group_by(id_upm = id_conglomerado) %>%  
                          summarise(n =n())
                          


aux<- muestra_actualizada_1 %>% 
      left_join(marco_upm, by = "id_upm") %>% select(-n)


export(aux, "./bases/actualizadas/aux_viv_actu_l.rds") 
