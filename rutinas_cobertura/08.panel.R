

rm(list = ls
   ())

# Libreria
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
base_vivienda= read.spss(file = paste0("bases/ribd/", index[i], "/Viviendas_Dies.sav"),
                         use.value.labels = F,
                         to.data.frame = T)%>%  
  mutate(resumen=as.numeric(resumen))

base_vivienda <-  base_vivienda%>%
  filter(hogar==1) 

table(base_vivienda$panelm)
class(base_vivienda$panelm)
#  base de Marco de UPM
mmm <- list.files(paste0("bases/marco upm/", substr(index[i], 1, 4),"/" ))

marco_upm <- readRDS(paste0("bases/marco upm/", substr(index[i], 1, 4),"/", mmm ))


marco_upm<-   marco_upm %>% 
  select(id_conglomerado=id_upm)


base_vivienda <-left_join(base_vivienda,marco_upm,by=c("id_conglomerado"))


base_vivienda <-  base_vivienda %>%
  select(resumen,panelm,rgnl,prov)

base_vivienda <-  base_vivienda %>%
  select(resumen,panelm,rgnl,prov)


# base_vivienda  <-  base_vivienda  %>%  filter(!est=="9")
# 
# table(  base_vivienda$est)


# 



viv<-   base_vivienda %>%
  mutate(resumen=ifelse(resumen==1,"Efectiva",
                        ifelse(resumen==2,"Rechazo",
                               ifelse(resumen==3,"Nadie en casa",
                                      ifelse(resumen==4,"Viv. Temporal",
                                             ifelse(resumen==5,"Viv. Desocupada",
                                                    ifelse(resumen==6,"Viv. Construcción",
                                                           ifelse(resumen==7,"Viv. Inhabitable",
                                                                  ifelse(resumen==8,"Viv. Convertida en Negocio",
                                                                         ifelse(resumen==9,"Otra Razón","Total"))))))))))

#NACIONAL#####################################
# re<-viv %>% group_by(resumen, prov ) %>%
#   summarise(n=n()) ### para el nacional

# re<-re%>%  pivot_wider(names_from = c(resumen),values_from = n)%>%
#   mutate_if(is.numeric, ~replace(., is.na(.), 0L))
############################################







#NACIONAL################################################
# re<- re %>%
#   mutate(Total=as.integer(rowSums(across(where(is.numeric)))),
#          TRE=(Efectiva/(Total)),
#          TNR=(Rechazo/(Total)),
#          TNE=((`Viv. Temporal`+`Viv. Desocupada`+`Viv. Construcción`+`Viv. Inhabitable`+`Viv. Convertida en Negocio`+`Otra Razón`)/(Total)),
#          TED=(`Nadie en casa`/(Total))) %>%
#   select(TRE,TNR,TNE,TED, Efectiva, Total)
# 
# 
#   export(re, "./PPT/data2.xlsx")
# #########################################################


#ESTRATO#####################################
re<-viv %>% group_by(resumen, prov,panelm) %>%
  summarise(n=n())

re<-re%>%  pivot_wider(names_from = c(resumen),values_from = n)%>%
  mutate_if(is.numeric, ~replace(., is.na(.), 0L))

############################################


#ESTRATO#################################################
re<- re %>%
  mutate(Total=as.integer(rowSums(across(where(is.numeric)))),
         TRE=(Efectiva/(Total)),
         TNR=(Rechazo/(Total)),
         TNE=((`Viv. Temporal`+`Viv. Desocupada`+`Viv. Construcción`+`Viv. Inhabitable`+`Viv. Convertida en Negocio`+`Otra Razón`)/(Total)),
         TED=(`Nadie en casa`/(Total)),
         panelm=ifelse(panelm=="063","e31",
                       ifelse(panelm=="055","f31",
                              ifelse(panelm=="056","g32",
                                     ifelse(panelm=="047","h31","NA"        
                                     ))))) %>%
  select(prov,TNE,TRE,TNR,TED,panelm)

########################################################


tabla<-gather(data = re, key = "tasas", value = "porc", 2:5)%>%
  mutate(prov=ifelse(prov=="01","AZUAY",
                     ifelse(prov=="02","BOLIVAR",
                            ifelse(prov=="03","CAÑAR",
                                   ifelse(prov=="04","CARCHI",
                                          ifelse(prov=="05","COTOPAXI",
                                                 ifelse(prov=="06","CHIMBORAZO",
                                                        ifelse(prov=="07","EL ORO",
                                                               ifelse(prov=="08","ESMERALDAS",
                                                                      ifelse(prov=="09","GUAYAS",
                                                                             ifelse(prov==10,"IMBABURA",
                                                                                    ifelse(prov==11,"LOJA",
                                                                                           ifelse(prov==12,"LOS RIOS",
                                                                                                  ifelse(prov==13,"MANABI",
                                                                                                         ifelse(prov==14,"MORONA SANTIAGO",
                                                                                                                ifelse(prov==15,"NAPO",
                                                                                                                       ifelse(prov==16,"PASTAZA",
                                                                                                                              ifelse(prov==17,"PICHINCHA",
                                                                                                                                     ifelse(prov==18,"TUNGURAHUA",
                                                                                                                                            ifelse(prov==19,"ZAMORA CHINCHIPE",
                                                                                                                                                   ifelse(prov==20,"GALAPAGOS",
                                                                                                                                                          ifelse(prov==21,"SUCUMBIOS",
                                                                                                                                                                 ifelse(prov==22,"ORELLANA",
                                                                                                                                                                        ifelse(prov==23,"SANTO DOMINGO DE LOS TSACHILAS",
                                                                                                                                                                               ifelse(prov==24,"SANTA ELENA","NA")))))))))))))))))))))))))




#  
# 
tabla1<- tabla %>% mutate(tasas= factor(tasas, c("TED", "TNR", "TRE","TNE")))  
# 
# ###
# 
p<-ggplot(tabla1, aes(x = prov, y=porc, fill=tasas) ) +
  geom_bar(width = 0.9, stat="identity", position = 'stack')+
  geom_hline(yintercept = 0.20,linetype = 8,size = 1)+
  ylim(c(0,1))+
  labs(x="Provincias") +
  labs(y= "Porcentajes")+
  scale_fill_discrete(name = "Tasas de conformidad") +
  scale_fill_manual( values = c("#f7b668","red","#5AA354","#5d8aa8"))+
  theme(axis.text.x = element_text(angle = -45, vjust = 1, hjust=-0.3)) +
  #theme_linedraw(base_size = 11) +
  # theme(legend.position = "left") +
  facet_grid(~"TASAS DE CONFORMIDAD A NIVEL DE PROVINCIA")+
  facet_wrap(~ panelm) +
  coord_flip()+
  labs( title = "TASAS DE CONFORMIDAD POR PROVINCIA",
          subtitle = "ENEMDU FEBRERO 2025 Periodo 3",
        caption = "Dirección de Infraestructura Estadística y Muestreo (DINEM)")




p + theme(axis.text = element_text(size=8))



