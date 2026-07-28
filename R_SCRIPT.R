#### R script 

##### PRIMARY HEALTH CARE CAPACITY AND ACCESS TO BREAST CANCER CARE: EVIDENCE FROM BRAZIL’S UNIVERSAL HEALTH SYSTEM

setwd("C:/Users/alana/OneDrive/Área de Trabalho/NOVO_Artigo_tese/Teste")

options(scipen = 999)

library(readxl)

dados = read_xlsx("panel_C50_casos.xlsx", sheet = "final")

dados$gasto <- as.numeric(dados$gasto)

#save(dados, file="dataset.Rda")

str(dados)

library(dplyr)

dados %>%
  group_by(ANO_DIAGN) %>%
  summarise(count = n())


### DESCRITIVES  

## 1-North, 2 - NorthEast, 5-Midwest, 4-South, 3-Southeast

dados %>%
  group_by(ANO_DIAGN, Regiao) %>%
  summarise(count = n()) %>%
  print(n=1000)



### Graph 1

diag = dados %>%
  group_by(ANO_DIAGN, Regiao) %>%
  summarise(diag = mean(casos, na.rm = TRUE))


library(ggplot2)

Fig1 <- ggplot(diag,
               aes(x = factor(ANO_DIAGN),
                   y = diag,
                   fill = factor(Regiao))) +
  
  geom_col(position = position_dodge(width = 0.9),
           width = 0.8,
           color = "black") +
  
  geom_text(aes(label = sprintf("%.1f", diag)),
            position = position_dodge(width = 0.9),
            vjust = -0.25,
            size = 2.8) +
  
  labs(
    x = "Year",
    y = "Reported breast cancer cases per 100,000 women",
    fill = "Region"
  ) +
  
  scale_fill_manual(
    values = c(
      "1" = "#D55E00",  # North
      "2" = "#E69F00",  # Northeast
      "3" = "#009E73",  # Southeast
      "4" = "#0072B2",  # South
      "5" = "#CC79A7"   # Central-West
    ),
    labels = c(
      "North",
      "Northeast",
      "Southeast",
      "South",
      "Central-West"
    )
  ) +
  
  scale_x_discrete(labels = 2015:2023) +
  
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  
  theme_minimal() +
  
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    legend.title = element_text(face = "bold")
  )

Fig1

### Graph 2 

library(dplyr)
library(ggplot2)
library(ggrepel)


graph2 <- dados %>%
  group_by(ANO_DIAGN, Regiao) %>%
  summarise(
    media = mean(media_dias, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Regiao = factor(
      Regiao,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "North",
        "Northeast",
        "Southeast",
        "South",
        "Central-West"
      )
    )
  )


labels <- graph2 %>%
  filter(ANO_DIAGN %in% c(2015, 2023))

Fig2 <- ggplot(
  graph2,
  aes(
    x = ANO_DIAGN,
    y = media,
    color = Regiao,
    shape = Regiao,
    group = Regiao
  )
) +
  
  # Linhas
  geom_line(linewidth = 0.9) +
  
  # Pontos
  geom_point(size = 3) +
  
  # Valores apenas em 2015 e 2023
  geom_label_repel(
    data = labels,
    aes(label = sprintf("%.1f", media)),
    fill = "white",
    label.size = 0.2,
    size = 4,
    show.legend = FALSE,
    max.overlaps = Inf
  ) +
  
  # Todos os anos
  scale_x_continuous(
    breaks = 2015:2023,
    limits = c(2015, 2023),
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  
  # Cores
  scale_color_manual(
    values = c(
      "North" = "#D55E00",        # laranja-avermelhado
      "Northeast" = "#E69F00",    # amarelo-ouro
      "Southeast" = "#009E73",    # verde
      "South" = "#0072B2",        # azul
      "Central-West" = "#CC79A7"  # magenta
    )
  ) +
  # Símbolos
  scale_shape_manual(
    values = c(
      "North" = 16,
      "Northeast" = 17,
      "Southeast" = 15,
      "South" = 18,
      "Central-West" = 8
    )
  ) +
  
  labs(
    x = "Year",
    y = "Mean time (days)",
    color = "Region",
    shape = "Region"
  ) +
  scale_y_continuous(
    breaks = seq(0, 200, by = 25)
  )+
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 11),
    
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    plot.margin = margin(10, 20, 10, 10)
  )

Fig2
#ggsave("Figure_1.jpg", plot = Fig1, device = "jpg")

### Table 1

##### Brazil

library(plm)
library(lmtest)
library(car)
library(sandwich)
library(fixest)
library(clubSandwich)

### PANDEMIC 2020-2021
#dados = dados %>%
# filter(ANO_DIAGN != c(2020, 2021))

fixed <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = dados, #weights = ~pop_mul,
  cluster = ~MUN_RESID)



summary(fixed)


############################################################################
#############################3
#### North

North = dados %>%
  filter(Regiao == 1)

library(fixest)


model_North <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul|
    MUN_RESID + ANO_DIAGN,
  data = North,# weights = ~pop_mul, 
  cluster = ~MUN_RESID
)

summary(model_North)



##################################################################################3
###############################
#### NorthEast 

East = dados %>%
  filter(Regiao == 2)

model_East <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc  + pop_mul|
    MUN_RESID + ANO_DIAGN,
  data = East, #weights = ~pop_mul, 
  cluster = ~MUN_RESID
)

summary(model_East)



##################################################################################3
###############################
#### Southeast

Southeast = dados %>%
  filter(Regiao == 3)

model_Southeast <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = Southeast, #weights = ~pop_mul, 
  cluster = ~MUN_RESID
)

summary(model_Southeast)



#################################################################################3
###############################
#### South

South = dados %>%
  filter(Regiao == 4)


model_South <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = South, #weights = ~pop_mul, 
  cluster = ~MUN_RESID
)

summary(model_South)




#################################################################################3
###############################
#### Central

Central = dados %>%
  filter(Regiao == 5)

model_Central <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = Central, #weights = ~pop_mul, 
  cluster = ~MUN_RESID
)

summary(model_Central)



##################### 
## Table 2

#### Brazil 



fixed = feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = dados, #weights = ~pop_mul, 
  cluster = ~MUN_RESID)

summary(fixed)

############################################################################
#############################3
#### North

North = dados %>%
  filter(Regiao == 1)

fixed_North = feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = North, #weights = ~pop_mul, 
  cluster = ~MUN_RESID)


summary(fixed_North)


##################################################################################3
###############################
#### NorthEast 

East = dados %>%
  filter(Regiao == 2)

fixed_East <- feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = East, #weights = ~pop_mul, 
  cluster = ~MUN_RESID)

summary(fixed_East)


##################################################################################3
###############################
#### Southeast

Southeast = dados %>%
  filter(Regiao == 3)

fixed_Southeast <-  feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = Southeast, #weights = ~pop_mul, 
  cluster = ~MUN_RESID)

summary(fixed_Southeast)



#################################################################################3
###############################
#### South

South = dados %>%
  filter(Regiao == 4)

fixed_South <- feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul|
    MUN_RESID + ANO_DIAGN,
  data = South, #weights = ~pop_mul,
  cluster = ~MUN_RESID)


summary(fixed_South)


#################################################################################3
###############################
#### Central

Central = dados %>%
  filter(Regiao == 5)

fixed_Central <- feols(
  media_dias ~ ESF + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc  + pop_mul|
    MUN_RESID + ANO_DIAGN,
  data = Central, #weights = ~pop_mul, 
  cluster = ~MUN_RESID)
summary(fixed_Central)
