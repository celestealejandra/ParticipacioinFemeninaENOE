##############################################################
##La participación laboral femenina en México ENOE 2024 T3   #
##############################################################
# Minería de Datos y visualización

# Autor : Celeste A. Díaz
# Fecha de creación: 01/10/2025
# Última modificación: 01/10/2025
# Fuente de datos: Korean Labor and Income Panel Survey (KLIPS)

#Librerias -----
library(ggplot2)
library(tidyverse)
library(janitor)
library(readxl)
library(esquisse)
library(haven)
library(sjlabelled)
library(pollster)
## remotes::install_github("aniuxa/renoe")
##no sirve arrow ni mice :(

#Base de datos -----------
viv <- read_dta("ENOE/Base de datos/enoe_2024_trim3_dta/ENOE_VIVT324.dta")
hog <- read_dta("ENOE/Base de datos/enoe_2024_trim3_dta/ENOE_HOGT324.dta")
sdem <- read_dta("ENOE/Base de datos/enoe_2024_trim3_dta/ENOE_SDEMT324.dta")
cue1 <- read_dta("ENOE/Base de datos/enoe_2024_trim3_dta/ENOE_COE1T324.dta")
cue2 <- read_dta("ENOE/Base de datos/enoe_2024_trim3_dta/ENOE_COE2T324.dta")

#Fusión -----------------
##Cuestionario ------
coe <- cue1 %>% dplyr::inner_join(cue2)

##Llaves ------
idviv <- c("tipo", "mes_cal", "cd_a", "ent", "con", "v_sel")
idhog <- c(idviv, "n_hog", "h_mud")
idsdem <- c(idhog, "n_ren")

##Inner Joins -------
enoe0 <- viv %>% 
  inner_join(hog, by = idviv)
enoe0 <- enoe0 %>% 
  select(-ends_with(".y")) %>% 
  rename_at(vars(ends_with(".x")), ~ stringr::str_remove(.x, ".x"))

enoe0 <- enoe0 %>% 
  filter(r_def == 0)

sdem <- sdem %>% 
  filter(r_def == 0) %>%  
  filter(!c_res == 2)

enoe1 <- enoe0 %>% 
  dplyr::left_join(sdem, by = idhog) %>%  
  dplyr::select(-ends_with(".y"))  %>% 
  dplyr::rename_at(vars(ends_with(".x")), ~ stringr::str_remove(.x, ".x"))

coe <- coe %>%   
  dplyr::rename_at(vars(p1, p3, p4_1, p4_2), ~ paste0(.x, "coe") ) |>  
  dplyr::select(-ends_with(".y")) %>% 
  dplyr::rename_at(vars(ends_with(".x")), ~ stringr::str_remove(.x, ".x"))

enoet324 <- enoe1 %>% 
  left_join(coe)

rm(viv, hog, cue1, cue2, coe, enoe0, enoe1, idhog, idviv, idsdem, sdem)
names(enoet324)

#Tasa de participación femenina ----
enoet324|> 
  filter(eda>=15 & eda<=98) |>
  filter(clase1 == 1) |> 
  group_by(clase2) |> 
  summarise(total = sum(fac_tri)) |>
  ungroup() |> 
  mutate(prop = total/sum(total)*100)

grupo_etarios <- seq(15,95,10)

enoet324$clase2 #oucupación
enoet324$sex #setso
enoet324$fac_tri #factor trimestral 

enoet324 %>% 
  filter(eda>=15 & eda<=98) %>%
  filter(sex==2) %>% 
  group_by(clase2) %>% 
  summarise(total = sum(fac_tri)) %>% 
  ungroup() %>% 
  mutate(prop = total/sum(total))

#Tasa de Ocupación femenina 45%

# Definir grupos etarios
grupo_etarios <- seq(15, 95, 10)

enoet324 %>% 
  filter(eda >= 15 & eda <= 98) %>%
  filter(sex == 2) %>% 
  mutate(grupo_edad10 = cut(
    eda,
    breaks = c(grupo_etarios, 98),  # incluir el lim sup
    right = FALSE,
    include.lowest = TRUE
  )) %>% 
  group_by(grupo_edad10, clase2) %>% 
  summarise(total = sum(fac_tri), .groups = "drop") %>% 
  group_by(grupo_edad10) %>% 
  mutate(prop = total / sum(total)) %>% 
  ungroup() %>% 
  filter(clase2 == 1) %>% 
  ggplot( aes(x= grupo_edad10, y = prop, group = 1))+
  geom_line()+
  geom_point() +
  labs(
    title = "Tasas de Ocupación femenina y  Grupo etario (10 años), ENOE 2024 T3", 
    x = "Tasa de Ocupación",
    y = "Grupo de edad", 
    caption = "Elaboración propia con información de ENOE 2024, Trimestre 3"
  )+
  theme_minimal()

grupo_etarios <- seq(15, 95, 10)

enoet324 %>% 
  filter(eda >= 15 & eda <= 98) %>%
  mutate(grupo_edad10 = cut(
    eda,
    breaks = c(grupo_etarios, 98),  
    right = FALSE,
    include.lowest = TRUE
  )) %>% 
  group_by(sex, grupo_edad10, clase2) %>% 
  summarise(total = sum(fac_tri), .groups = "drop") %>% 
  group_by(sex, grupo_edad10) %>% 
  mutate(prop = total / sum(total) * 100) %>% 
  ungroup() %>% 
  filter(clase2 == 1) %>%   # solo ocupados
  ggplot(aes(x = grupo_edad10, y = prop, group = 1)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 50, linewidth=0.5, color = "red")+
  labs(
    title = "Tasas de Ocupación por sexo y grupo etario (10 años), ENOE 2024 T3", 
    x = "Grupo de edad",
    y = "Tasa de Ocupación (%)", 
    caption = "Elaboración propia con información de ENOE 2024, Trimestre 3"
  ) +
  theme_minimal() +
  facet_wrap(
    ~ sex, 
    labeller = as_labeller(c(
      "1" = "Hombres", 
      "2" = "Mujeres"
    ))
  )

##Número de hijos y nivel educativo ----------------
### Hijos ----
enoet324 %>% 
  filter(n_hij !=99) %>%
  select(n_hij) %>% 
  summary() #hay q recodificar esta mae

enoet324 %>% 
  filter(eda >= 15 & eda <= 98, sex == 2, n_hij != 99) %>%  
  mutate(
    grupo_edad10 = cut(
      eda,
      breaks = c(grupo_etarios, 98),  
      right = FALSE,
      include.lowest = TRUE
    ),
    n_hij_cat = ifelse(n_hij >= 6, "6+", as.character(n_hij))
  ) %>% 
  group_by(grupo_edad10, n_hij_cat, clase2) %>% 
  summarise(total = sum(fac_tri), .groups = "drop") %>% 
  group_by(n_hij_cat, grupo_edad10) %>% 
  mutate(prop = total / sum(total) * 100) %>% 
  ungroup() %>% 
  filter(clase2 == 1) %>% 
  mutate(n_hij_cat = factor(n_hij_cat, levels = c("0","1","2","3","4","5","6+"))) %>% 
  ggplot(aes(x = grupo_edad10, y = prop, color = n_hij_cat, group = n_hij_cat)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Tasa de ocupación femenina por número de hijos y grupo de edad",
    x = "Grupo de edad",
    y = "Tasa de ocupación (%)",
    color = "Número de hijos",
    caption = "Elaboración propia con ENOE 2024 T3"
  ) +
  theme_minimal()

#Educación ----

enoet324$cs_p13_1
enoet324 %>% 
  filter(eda >= 15 & eda <= 98, sex == 2, cs_p13_1 != 99) %>%  # quito no sabe
  mutate(
    grupo_edad10 = cut(
      eda,
      breaks = c(grupo_etarios, 98),  
      right = FALSE,
      include.lowest = TRUE
    ),
    educat = case_when(
      cs_p13_1 %in% c(0, 1) ~ "Menor que primaria",
      cs_p13_1 == 2 ~ "Primaria",
      cs_p13_1 == 3 ~ "Secundaria",
      cs_p13_1 == 4 ~ "Prepa/Bachiller",
      cs_p13_1 >= 5 ~ "Superior"
    )
  ) %>% 
  group_by(grupo_edad10, educat, clase2) %>% 
  summarise(total = sum(fac_tri), .groups = "drop") %>% 
  group_by(educat, grupo_edad10) %>% 
  mutate(prop = total / sum(total) * 100) %>% 
  ungroup() %>% 
  filter(clase2 == 1) %>% 
  mutate(educat = factor(
    educat,
    levels = c("Menor que primaria", "Primaria", "Secundaria", "Prepa/Bachiller", "Superior")
  )) %>% 
  ggplot(aes(x = grupo_edad10, y = prop, color = educat, group = educat)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Tasa de ocupación femenina por nivel educativo y grupo de edad",
    x = "Grupo de edad",
    y = "Tasa de ocupación (%)",
    color = "Logro Educativo",
    caption = "Elaboración propia con ENOE 2024 T3"
  ) +
  theme_minimal()


library(dplyr)
library(ggplot2)

 enoet324 %>% 
  filter(eda >= 15 & eda <= 98, sex == 2, cs_p13_1 != 99, n_hij != 99) %>% 
  mutate(
    n_hij_cat = ifelse(n_hij >= 6, "6+", as.character(n_hij)), educat = case_when(
      cs_p13_1 %in% c(0, 1) ~ "Menor que primaria",
      cs_p13_1 == 2 ~ "Primaria",
      cs_p13_1 == 3 ~ "Secundaria",
      cs_p13_1 == 4 ~ "Prepa/Bachiller",
      cs_p13_1 >= 5 ~ "Superior")) %>% 
  group_by(n_hij_cat, educat, clase2) %>% 
  summarise(total = sum(fac_tri), .groups = "drop") %>% 
  group_by(n_hij_cat, educat) %>% 
  mutate(prop = total / sum(total) * 100) %>% 
  ungroup() %>% 
  filter(clase2 == 1) %>% 
  mutate(
    n_hij_cat = factor(n_hij_cat, levels = c("0","1","2","3","4","5","6+")),
    educat = factor(educat, levels = c("Menor que primaria","Primaria","Secundaria","Prepa/Bachiller","Superior"))
  ) %>% 
ggplot(aes(x = n_hij_cat, y = prop, fill = educat)) +
  geom_col(position = "dodge") +
  labs(
    title = "Tasa de ocupación femenina por número de hijos y nivel educativo",
    x = "Número de hijos",
    y = "Tasa de ocupación (%)",
    fill = "Nivel educativo",
    caption = "Elaboración propia con ENOE 2024 T3"
  ) +
  theme_minimal()
 
 
 
