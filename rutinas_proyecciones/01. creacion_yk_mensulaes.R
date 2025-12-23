#
rm(list=ls())
#
# librerias
#
library(rio)
library(glue)
library(tidyverse)

index <- list.files("Tratamiento_pp_vrs2/")
i=1
  #for(i in 1:length(index)){
  
#
# funcion
#
  dir()
  #
  source("rutinas_proyecciones/funciones/tot_pob.R")
  #
# lectura de los datos de proyecciones
#
base <- read_rds("Tratamiento_pp_vrs2/productos/td_pp_jul23-jun24_vrs2_NUEVAS_ULTIMAS.rds")
#base <- read_rds("productos/td_pp_ago-dic23.rds")
#
# nombres con los meses y años 
#
nombres <- colnames(base[14])
#
meses <- c("01", "02", "03", "04", "05",  "06", "07", "08", "09", "10", "11", "12")
anios <- str_pad(as.character(2022:2024), 4, "left", "0")

comb <- expand.grid(anios=anios, meses=meses)
comb_v <- paste0(comb$anios, comb$meses)
comb_v <- comb_v[order(as.numeric(comb_v))]
comb_v <- comb_v[25]
#
# proyecciones poblacionales mensuales
#
for (i in 1:length(nombres)) {

  loli <- tot_pob(bp = base,
                  dominio = "dom12",
                  si.area = T,
                  si.sexo = T,
                  gedad = c(0, 14, 15, 100),
                  #gedad = c(0, 14,15, 24,25, 34,35, 64,65, 100),
                  anio = nombres[i]) %>% 
    rename(dominio=dom12, p02=sexo) 
     # colnames(loli)[5]<- comb_v[i]

  if(i == 1){
    proyeccion <- loli[1:5]
  }
  else{
    loli <- loli[5]
    proyeccion <- cbind(proyeccion,loli)

  }
}
# proyecciones por área
base1 <- proyeccion %>% group_by(dominio, p02) %>% summarise(ene_24= sum(ene_24)) 


# 2 GRUPOS DE EDAD
pp <-proyeccion  %>% spread(p02, ene_24)
names(pp) <- c("dominio", "area","gedad", "X1",  "X2")
menor_15 <- pp %>% filter(gedad==1) %>%  select(-gedad)

mayor_15 <- pp %>% filter(gedad==2) %>%  select(-gedad)

# 5 grupos de edad
pp <-proyeccion  %>% spread(gedad, ene_24)
names(pp) <- c("dominio", "area","p02", "X1",  "X2", "X3", "X4", "X5")
hombres <- pp %>% filter(p02==1) %>%  select(-p02)
colnames(hombres) <- c("dominio", "area","menor_15_h","mayor_15_h")
mujeres <- pp %>% filter(p02==2)%>%  select(-p02)
colnames(mujeres) <- c("dominio", "area","menor_15_m","mayor_15_m")

pp21_23 <- left_join(hombres, mujeres, by=c("dominio", "area"))

pp21_23 <- pp21_23 %>%  select(dominio, area,menor_15_h, menor_15_m,mayor_15_h,mayor_15_m)

pp21_23 <- pp21_23 %>% mutate( nacional = "00",
                               dominio = ifelse(dominio=="01","QUITO",
                                                ifelse(dominio=="02","GUAYAQUIL",
                                                       ifelse(dominio=="03", "CUENCA",
                                                              ifelse(dominio=="04","MACHALA",
                                                                     ifelse(dominio=="05", "AMBATO", 
                                                                            ifelse(dominio=="06", "RESTO SIERRA URBANO",
                                                                                   ifelse(dominio=="07", "RESTO COSTA URBANO" , 
                                                                                          ifelse(dominio=="08","AMAZONIA URBANO" , 
                                                                                                 ifelse(dominio=="09", "SIERRA RURAL", 
                                                                                                        ifelse(dominio=="10","COSTA RURAL" ,
                                                                                                               ifelse(dominio=="11", "AMAZONIA RURAL",
                                                                                                                      ifelse(dominio=="12" & area =="1", 
                                                                                                                             "INSULAR URBANO","INSULAR RURAL"))))))))))))) %>% 
  select(nacional, 1:length(pp21_23))

n <- c(1,2,3,4,5,6,7,8,9,10,11,12,13)
pp21_23 <- cbind(pp21_23,n)

#################################################

pp21_23 <- pp21_23 %>%  
  select(dominio = n, ndominio = dominio,menor_15_h, 
         menor_15_m,mayor_15_h,mayor_15_m)

yk <- pp21_23 %>%
  mutate(dominio =str_pad(dominio,2,"left",pad ="0"),
         area = ifelse(dominio =="01"| dominio =="02"| dominio =="03" |
                         dominio =="04"| dominio =="05"| dominio =="06"|
                         dominio =="07"| dominio =="08","1",
                       ifelse(dominio =="09"| dominio =="10"| dominio =="11","2","1")))%>%
  mutate(area = ifelse(dominio =="13","2",area))%>%
  group_by(area) %>%
  summarise(menor_15_h = sum(menor_15_h),
            menor_15_m = sum(menor_15_m),
            mayor_15_h = sum(mayor_15_h),
            mayor_15_m = sum(mayor_15_m)) %>%
  gather(conjunto, ykn, -area) %>%
  mutate(gedad=ifelse(substr(conjunto, 1, 5)=="menor", 1, 2),
         p02=ifelse(substr(conjunto, 10, 10)=="h", 1, 2),
         dominio ="00") %>% 
  select(dominio, area, p02, gedad,ykn)%>% 
  ungroup()


###########

export(pp21_23,overwrite =T, "./proyecciones/202401/PROY_ENE2024.xlsx")
saveRDS(yk, paste0("./proyecciones/202401/yk.rds"))

sum(base$ene_24)
sum(yk$ykn)


