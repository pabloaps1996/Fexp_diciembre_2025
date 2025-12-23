  ## Creación solo yk 
  
  library(rio)
  library(tidyverse)
  library(readxl)
  ###############################################################################
  
  
    base <- read_excel("proyecciones/202512/Proy_diciembre2025_rev2010.xlsx") %>%  
                        filter(!is.na(ndominio))


proyec<- base %>%  
         group_by(ndominio) %>%
         summarise_all(sum) %>%  
         select(-h,-m, -TOTAL) %>% 
         mutate(ndominio = case_when(ndominio == "GALAPAGOS RURAL" ~ "INSULAR RURAL", 
                                     ndominio == "GALAPAGOS URBANO" ~ "INSULAR URBANO", 
                                     T ~ ndominio))


dom<- import("./proyecciones/202410/PROY_Oct2024.xlsx")[1:2] 


pp21_23<- left_join(dom, proyec, by = "ndominio")



###############################################################################

#pp21_23<- import("./proyecciones/202409/PROY_Sep2024.xlsx")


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


sum(yk$ykn)
export(yk,overwrite =T, "./proyecciones/202512/yk.xlsx")
export(yk,overwrite =T, "./proyecciones/202512/yk.rds")



