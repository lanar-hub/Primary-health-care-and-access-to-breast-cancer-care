#### R script 

##### PRIMARY HEALTH CARE CAPACITY AND ACCESS TO BREAST CANCER CARE: EVIDENCE FROM BRAZIL’S UNIVERSAL HEALTH SYSTEM


#### Data ====
setwd("C:/Users/alana/OneDrive/Documentos/Pos-doutorado/ARTIGO_IJHPM/SUBMISSAO1/Submissao_WILEY/REVISAO1/REVISAO 2")

options(scipen = 999)

library(readxl)

dados = read_xlsx("SUPPLEMENTARY_DATASET.xlsx", sheet = "Panel_3585")

dados$gasto <- as.numeric(dados$gasto)

#save(dados, file="dataset.Rda")

str(dados)

library(dplyr)

### DESCRITIVES YEAR (TABLE A.1) ====
dados %>%
  group_by(ANO_DIAGN) %>%
  summarise(count = n())


#######  DESCRITIVES  (TABLE A.1) 

## 1-North, 2 - NorthEast, 5-Midwest, 4-South, 3-Southeast

dados %>%
  group_by(ANO_DIAGN, Regiao) %>%
  summarise(count = n()) %>%
  print(n=1000)


##### PANEL 5570: Comparison of Included and Excluded Brazilian Municipalities: TABLE A.2 =====
library(readxl)
library(dplyr)
library(purrr)

# 1.
painel <- read_excel("SUPPLEMENTARY_DATASET.xlsx", sheet = "Panel_5570")

vars_cov <- c("pop_mul", "pop_total", "pib_pc", "gasto", "ESF",
              "leitos", "medicos", "enfermeiros", "mamografos")

# 2. 
base_municipal <- painel %>%
  group_by(MUN_RESID, Included_Regressao, No_Painel_Oncologia) %>%
  summarise(across(all_of(vars_cov), ~mean(.x, na.rm = TRUE)), .groups = "drop")

# 3. Rodar teste t de Welch 
check_table_a2 <- map_dfr(vars_cov, function(v) {
  inc  <- base_municipal %>% filter(Included_Regressao == 1) %>% pull(!!sym(v))
  exc  <- base_municipal %>% filter(Included_Regressao == 0) %>% pull(!!sym(v))
  sing <- base_municipal %>% filter(Included_Regressao == 0, No_Painel_Oncologia == 1) %>% pull(!!sym(v))
  zero <- base_municipal %>% filter(Included_Regressao == 0, No_Painel_Oncologia == 0) %>% pull(!!sym(v))
  
  tt <- t.test(inc, exc, var.equal = FALSE)
  
  tibble(
    Variavel        = v,
    Inc_Mean        = round(mean(inc, na.rm = TRUE), 2),
    Inc_SD          = round(sd(inc, na.rm = TRUE), 2),
    Exc_Mean        = round(mean(exc, na.rm = TRUE), 2),
    Exc_SD          = round(sd(exc, na.rm = TRUE), 2),
    Difference      = round(mean(inc, na.rm = TRUE) - mean(exc, na.rm = TRUE), 2),
    p_value         = round(tt$p.value, 4),
    Excl_Singletons = round(mean(sing, na.rm = TRUE), 2),
    Excl_ZeroCases  = round(mean(zero, na.rm = TRUE), 2)
  )
})

print(check_table_a2, width = Inf)


#### TABLE A.3 Included and Excluded  =====

mun_painel <- painel %>%
  distinct(MUN_RESID, Regiao, Regiao_Nome, Included_Regressao, No_Painel_Oncologia)

# 2. 
n_inc_tot  <- sum(mun_painel$Included_Regressao == 1)
n_exc_tot  <- sum(mun_painel$Included_Regressao == 0)
n_sing_tot <- sum(mun_painel$Included_Regressao == 0 & mun_painel$No_Painel_Oncologia == 1)
n_zero_tot <- sum(mun_painel$Included_Regressao == 0 & mun_painel$No_Painel_Oncologia == 0)

check_table_a3 <- mun_painel %>%
  group_by(Regiao, Regiao_Nome) %>%
  summarise(
    Total           = n(),
    Included        = sum(Included_Regressao == 1),
    Excluded        = sum(Included_Regressao == 0),
    Excl_Singletons = sum(Included_Regressao == 0 & No_Painel_Oncologia == 1),
    Excl_ZeroCases  = sum(Included_Regressao == 0 & No_Painel_Oncologia == 0),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    Inc_Pct       = round(Included / n_inc_tot * 100, 2),
    Exc_Pct       = round(Excluded / n_exc_tot * 100, 2),
    Diff_pp       = round(Inc_Pct - Exc_Pct, 2),
    p_valor_z     = round(prop.test(c(Included, Excluded), c(n_inc_tot, n_exc_tot), correct = FALSE)$p.value, 4),
    Excl_Sing_Pct = round(Excl_Singletons / n_sing_tot * 100, 2),
    Excl_Zero_Pct = round(Excl_ZeroCases / n_zero_tot * 100, 2)
  ) %>%
  ungroup()

print(check_table_a3, width = Inf)

# 3. CHI Squared test 
chisq.test(table(mun_painel$Regiao_Nome, mun_painel$Included_Regressao))

######### TABLE A.4 CORRELATION MATRIX ======

library(readxl)
library(dplyr)

# 1. Carregar base (tratando "..." do SIOPS/IBGE como NA)
df <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_3585",
  na = c("", "NA", "...")
)

# 2. Reconstruir a amostra analítica final (N = 16.659; 3.585 municípios)
covs <- c("ESF", "gasto", "leitos", "medicos", "enfermeiros", "mamografos", "pib_pc", "pop_mul")

df_clean <- df %>%
  filter(if_all(all_of(c("casos", "media_dias", covs)), ~ !is.na(.))) %>%
  group_by(MUN_RESID) %>%
  filter(n() > 1) %>% # Remove singletons de efeitos fixos
  ungroup() %>%
  mutate(
    gasto_k      = gasto / 1000,
    pib_k        = pib_pc / 1000,
    pop_mul_100k = pop_mul / 100000
  )

vars_modelo <- c("ESF", "gasto_k", "leitos", "medicos", "enfermeiros", "mamografos", "pib_k", "pop_mul_100k")

# 3. Matriz de correlação de Pearson (arredondada para 3 casas decimais)
cor_matrix <- cor(df_clean[, vars_modelo], use = "complete.obs", method = "pearson")
print(round(cor_matrix, 3))

# 4. Cálculo do VIF (sem depender de pacotes externos, via 1 / (1 - R²))
calc_vif <- function(data, vars) {
  sapply(vars, function(v) {
    rhs <- paste(setdiff(vars, v), collapse = " + ")
    r2  <- summary(lm(as.formula(paste(v, "~", rhs)), data = data))$r.squared
    1 / (1 - r2)
  })
}

vif_valores <- calc_vif(df_clean, vars_modelo)
print(round(vif_valores, 2))


### Figure 1  ====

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

### Figure 2 ======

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



##########  Table 1 (Comment 7 - Descriptives) ===== 

library(dplyr)
library(tidyr)
library(fixest)

# 1. GARANTIR EXATAMENTE A AMOSTRA ANALÍTICA DO MODELO BASELINE (N = 16,659)

mod_base <- feols(
  log(casos) ~ ESF + gasto + leitos + medicos + enfermeiros + mamografos + pib_pc + pop_mul | MUN_RESID + ANO_DIAGN,
  data = dados,
  cluster = ~MUN_RESID
)

df_amostra <- dados[obs(mod_base), ]

# 2. FUNÇÃO PARA CALCULAR DISTRIBUIÇÃO E DECOMPOSIÇÃO BETWEEN / WITHIN

calc_desc_within <- function(df, var_name, label_name) {
  tmp <- df %>%
    select(MUN_RESID, val = all_of(var_name)) %>%
    filter(!is.na(val)) %>%
    group_by(MUN_RESID) %>%
    mutate(
      mean_mun   = mean(val),
      within_dev = val - mean_mun,
      mudou      = (max(val) - min(val)) > 0
    ) %>%
    ungroup()
  
  between_vals <- tmp %>% distinct(MUN_RESID, mean_mun) %>% pull(mean_mun)
  mudou_vals   <- tmp %>% distinct(MUN_RESID, mudou) %>% pull(mudou)
  
  tibble(
    Variavel     = label_name,
    N_obs        = nrow(tmp),
    N_mun        = n_distinct(tmp$MUN_RESID),
    Mean         = round(mean(tmp$val), 2),
    SD_Overall   = round(sd(tmp$val), 2),
    SD_Between   = round(sd(between_vals), 2),
    SD_Within    = round(sd(tmp$within_dev), 2),
    Median       = round(median(tmp$val), 2),
    P25          = round(quantile(tmp$val, 0.25), 2),
    P75          = round(quantile(tmp$val, 0.75), 2),
    Min          = round(min(tmp$val), 2),
    Max          = round(max(tmp$val), 2),
    Pct_Mudou    = round(mean(mudou_vals) * 100, 2)
  )
}


# 3. GERAR A TABELA DESCRITIVA COMPLETA (EXPOSIÇÃO + DESFECHOS + CONTROLES)

vars_lista <- list(
  "ESF"         = "ESF teams per 100k pop.",
  "casos"       = "Surgical notification rate (per 100k women)",
  "media_dias"  = "Waiting time to surgery (days)",
  "gasto"       = "Per capita public health expenditure (BRL)",
  "leitos"      = "Hospital beds (per 1k pop.)",
  "medicos"     = "Physicians (per 100k pop.)",
  "enfermeiros" = "Nurses (per 100k pop.)",
  "mamografos"  = "Mammography units (per 100k pop.)",
  "pib_pc"      = "GDP per capita (BRL)",
  "pop_mul"     = "Female population"
)

tabela_descritiva <- bind_rows(
  lapply(names(vars_lista), function(v) calc_desc_within(df_amostra, v, vars_lista[[v]]))
)

# Exibir tabela completa no console
print(as.data.frame(tabela_descritiva), row.names = FALSE)


#### TABLE 2 MAINS RESULTS ==========

library(readxl)
library(dplyr)
library(fixest)

# 0. Carregar dados tratando "..." como NA e reescalonar controles
dados <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_3585",
  na = c("", "NA", "...")
) %>%
  mutate(
    gasto_k      = gasto / 1000,
    pib_k        = pib_pc / 1000,
    pop_mul_100k = pop_mul / 100000
  )

nomes <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")
amostras <- c(list(dados), lapply(1:5, function(r) dados %>% filter(Regiao == r)))


# PAINEL A: Log da taxa de casos cirúrgicos por 100 mil mulheres (OLS)

fml_a_base <- log(casos) ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k | MUN_RESID + ANO_DIAGN

fml_a_sd <- log(casos) ~ ESF_sd + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k | MUN_RESID + ANO_DIAGN

estimar_painel_a <- function(df) {
  # 1. Estima modelo base para identificar a amostra exata (sem NAs e sem singletons)
  mod_base <- feols(fml_a_base, data = df, cluster = ~MUN_RESID)
  df_est <- df[obs(mod_base), ] %>%
    mutate(ESF_sd = as.numeric(scale(ESF)))
  
  # 2. Reestima com ESF padronizada na amostra analítica exata
  mod_sd <- feols(fml_a_sd, data = df_est, cluster = ~MUN_RESID)
  list(mod_base = mod_base, mod_sd = mod_sd, df_est = df_est)
}

res_a <- lapply(amostras, estimar_painel_a)
modelos_a_sd <- lapply(res_a, `[[`, "mod_sd")

etable(
  modelos_a_sd,
  headers     = nomes,
  keep        = "ESF_sd",
  digits      = "r4",
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

resumo_painel_a <- mapply(function(obj, nome) {
  b  <- coef(obj$mod_sd)["ESF_sd"]
  se <- se(obj$mod_sd)["ESF_sd"]
  p  <- pvalue(obj$mod_sd)["ESF_sd"]
  df_est <- obj$df_est
  
  pct_exato <- (exp(b) - 1) * 100
  mean_casos <- mean(df_est$casos)
  abs_casos <- mean_casos * (pct_exato / 100)
  
  data.frame(
    Region         = nome,
    N              = nrow(df_est),
    SD_ESF         = round(sd(df_est$ESF), 2),
    Coef_1SD       = round(b, 4),
    SE_1SD         = round(se, 4),
    P_Value        = round(p, 4),
    Pct_Change     = round(pct_exato, 2),
    Mean_Cases     = round(mean_casos, 2),
    Abs_Cases_100k = round(abs_casos, 2)
  )
}, res_a, nomes, SIMPLIFY = FALSE) %>% bind_rows()

print(resumo_painel_a)

# PAINEL B: Tempo médio de espera até a cirurgia em dias (WLS ponderado por count)

fml_b_base <- media_dias ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k | MUN_RESID + ANO_DIAGN

fml_b_sd <- media_dias ~ ESF_sd + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k | MUN_RESID + ANO_DIAGN

estimar_painel_b <- function(df) {
  mod_base <- feols(fml_b_base, data = df, weights = ~count, cluster = ~MUN_RESID)
  df_est <- df[obs(mod_base), ] %>%
    mutate(ESF_sd = as.numeric(scale(ESF)))
  
  mod_sd <- feols(fml_b_sd, data = df_est, weights = ~count, cluster = ~MUN_RESID)
  list(mod_base = mod_base, mod_sd = mod_sd, df_est = df_est)
}

res_b <- lapply(amostras, estimar_painel_b)

resumo_painel_b <- mapply(function(obj, nome) {
  b  <- coef(obj$mod_sd)["ESF_sd"]
  se <- se(obj$mod_sd)["ESF_sd"]
  p  <- pvalue(obj$mod_sd)["ESF_sd"]
  df_est <- obj$df_est
  
  mean_dias <- mean(df_est$media_dias)
  rel_pct   <- (b / mean_dias) * 100
  
  data.frame(
    Region       = nome,
    N            = nrow(df_est),
    SD_ESF       = round(sd(df_est$ESF), 2),
    Coef_1SD_Day = round(b, 2),
    SE_1SD_Day   = round(se, 2),
    P_Value      = round(p, 4),
    Mean_Days    = round(mean_dias, 2),
    Rel_Pct      = round(rel_pct, 2)
  )
}, res_b, nomes, SIMPLIFY = FALSE) %>% bind_rows()

print(resumo_painel_b)


#### TABLE 2 - WALD TESTS =====

# 1. Painel A: Taxa de notificação cirúrgica (log(casos)) com interação ESF x Região
mod_inter_A <- feols(
  log(casos) ~ ESF * i(Regiao, ref = 4) + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = dados,
  cluster = ~MUN_RESID
)

# Teste conjunto (Wald test) para a interação ESF x Região no Painel A
wald(mod_inter_A, "ESF:Regiao")

# 2. Painel B: Tempo médio de espera (media_dias) com interação ESF x Região (ponderado por count)
mod_inter_B <- feols(
  media_dias ~ ESF * i(Regiao, ref = 4) + gasto + leitos + medicos +
    enfermeiros + mamografos + pib_pc + pop_mul |
    MUN_RESID + ANO_DIAGN,
  data = dados,
  weights = ~count,
  cluster = ~MUN_RESID
)

# Teste conjunto (Wald test) para a interação ESF x Região no Painel B
wald(mod_inter_B, "ESF:Regiao")



##### Table A.5 - Complete results ====

library(plm)
library(lmtest)
library(car)
library(sandwich)
library(fixest)
library(clubSandwich)
library(dplyr)

# 1. Carregar os dados (tratando "..." como NA para evitar coerção de texto em 'gasto')
dados <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_3585",
  na = c("", "NA", "...")
) %>%
  mutate(
    gasto_k      = gasto / 1000,
    pib_k        = pib_pc / 1000,
    pop_mul_100k = pop_mul / 100000
  )

# 2. Definir a fórmula padrão (covariáveis já reescalonadas antes da estimação)
fml_ols <- log(casos) ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k |
  MUN_RESID + ANO_DIAGN

# 3. Estimar Brasil + 5 macrorregiões (2015–2023 completo)
nomes_modelos <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")

modelos_brasil_regioes <- c(
  list(feols(fml_ols, data = dados, cluster = ~MUN_RESID)),
  lapply(1:5, function(r) {
    feols(fml_ols, data = dados %>% filter(Regiao == r), cluster = ~MUN_RESID)
  })
)
names(modelos_brasil_regioes) <- nomes_modelos

# 4. Exibir tabela comparativa no console com p-valores exatos entre parênteses
etable(
  modelos_brasil_regioes,
  headers     = nomes_modelos,
  coefstat    = "pvalue",
  digits      = "r4",
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

# 5. Extrair tabela completa com Coeficiente, EP, estatística t, p-valor exato e significância
tabela_completa <- bind_rows(
  lapply(names(modelos_brasil_regioes), function(nome) {
    ct <- as.data.frame(coeftable(modelos_brasil_regioes[[nome]]))
    ct$Modelo   <- nome
    ct$Variavel <- rownames(ct)
    rownames(ct) <- NULL
    ct %>%
      select(
        Modelo,
        Variavel,
        Coeficiente = Estimate,
        Erro_Padrao = `Std. Error`,
        Estat_t     = `t value`,
        P_Valor     = `Pr(>|t|)`
      ) %>%
      mutate(
        Sig = case_when(
          P_Valor < 0.01 ~ "***",
          P_Valor < 0.05 ~ "**",
          P_Valor < 0.10 ~ "*",
          TRUE           ~ ""
        ),
        Coeficiente = round(Coeficiente, 4),
        Erro_Padrao = round(Erro_Padrao, 4),
        Estat_t     = round(Estat_t, 3),
        P_Valor     = round(P_Valor, 4)
      )
  })
)

# 6. Imprimir todas as estimativas sem erro (sem usar n = Inf em data.frame)
print(tabela_completa)

# 7. Resumo apenas para a variável principal (ESF)
print(tabela_completa %>% filter(Variavel == "ESF"))

### Table A.6 =====

library(readxl)
library(dplyr)
library(fixest)

# 1. Carregar dados e reescalonar covariáveis (mesma escala da Table A.5)
dados <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_3585",
  na = c("", "NA", "...")
) %>%
  mutate(
    gasto_k      = gasto / 1000,
    pib_k        = pib_pc / 1000,
    pop_mul_100k = pop_mul / 100000
  )

# 2. Fórmula do tempo de espera até a cirurgia (WLS ponderado por count)
fml_dias <- media_dias ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k |
  MUN_RESID + ANO_DIAGN

nomes_modelos <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")

# Função auxiliar para rodar Brasil + 5 regiões na ordem exata das colunas
rodar_brasil_regioes <- function(df) {
  mods <- c(
    list(feols(fml_dias, data = df, weights = ~count, cluster = ~MUN_RESID)),
    lapply(1:5, function(r) {
      feols(fml_dias, data = df %>% filter(Regiao == r), weights = ~count, cluster = ~MUN_RESID)
    })
  )
  names(mods) <- nomes_modelos
  mods
}

# 3. ESTIMAR MODELOS (2015–2023 completo) E EXIBIR P-VALORES NO CONSOLE
modelos_dias_todos <- rodar_brasil_regioes(dados)

etable(
  modelos_dias_todos,
  headers     = nomes_modelos,
  coefstat    = "pvalue",
  digits      = "r4",
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

# 4. EXTRAIR TABELA COMPLETA (COEFICIENTE, EP, ESTATÍSTICA t E P-VALOR EXATO)

tabela_completa_a6 <- bind_rows(
  lapply(names(modelos_dias_todos), function(nome) {
    ct <- as.data.frame(coeftable(modelos_dias_todos[[nome]]))
    ct$Modelo   <- nome
    ct$Variavel <- rownames(ct)
    rownames(ct) <- NULL
    ct %>%
      select(
        Modelo,
        Variavel,
        Coeficiente = Estimate,
        Erro_Padrao = `Std. Error`,
        Estat_t     = `t value`,
        P_Valor     = `Pr(>|t|)`
      ) %>%
      mutate(
        Sig = case_when(
          P_Valor < 0.01 ~ "***",
          P_Valor < 0.05 ~ "**",
          P_Valor < 0.10 ~ "*",
          TRUE           ~ ""
        ),
        P_Colchetes = ifelse(
          P_Valor < 0.0001,
          "[<0.0001]",
          sprintf("[%.4f]", P_Valor)
        ),
        Coeficiente = round(Coeficiente, 4),
        Erro_Padrao = round(Erro_Padrao, 4),
        Estat_t     = round(Estat_t, 3),
        P_Valor     = round(P_Valor, 4)
      )
  })
)

print(tabela_completa_a6)


# 5. GERAR LINHAS EM LATEX COM EP ENTRE PARÊNTESES E P-VALOR ENTRE COLCHETES

rotulos_vars <- c(
  ESF          = "ESF teams per 100k pop.",
  gasto_k      = "Health expenditure per capita (BRL 1,000)",
  leitos       = "Hospital beds per 1,000 pop.",
  medicos      = "Physicians per 100k pop.",
  enfermeiros  = "Nurses per 100k pop.",
  mamografos   = "Mammography units per 100k pop.",
  pib_k        = "GDP per capita (BRL 1,000)",
  pop_mul_100k = "Female population (100,000 women)"
)

cat("\n% --- Linhas LaTeX para Table A.6 ---\n")
for (v in names(rotulos_vars)) {
  sub_v <- tabela_completa_a6 %>%
    filter(Variavel == v) %>%
    slice(match(nomes_modelos, Modelo))
  
  coef_tex <- ifelse(
    sub_v$Sig == "",
    sprintf("$%.4f$", sub_v$Coeficiente),
    sprintf("$%.4f^{%s}$", sub_v$Coeficiente, sub_v$Sig)
  )
  se_tex <- sprintf("$(%.4f)$", sub_v$Erro_Padrao)
  p_tex  <- sprintf("$%s$", sub_v$P_Colchetes)
  
  cat(rotulos_vars[v], "&", paste(coef_tex, collapse = " & "), "\\\\\n")
  cat(" &", paste(se_tex, collapse = " & "), "\\\\\n")
  cat(" &", paste(p_tex, collapse = " & "), "\\\\\n")
}




### TABLE A.7 =====
##### COVID PANDEMIC 

library(readxl)
library(dplyr)
library(fixest)


# 0. CARREGAR DADOS, REESCALONAR COVARIÁVEIS E EXCLUIR 2020–2021

dados <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_3585",
  na = c("", "NA", "...")
) %>%
  mutate(
    gasto_k      = gasto / 1000,
    pib_k        = pib_pc / 1000,
    pop_mul_100k = pop_mul / 100000
  )

# Filtrar excluindo os anos da pandemia (2020 e 2021)
dados_sem_pandemia <- dados %>%
  filter(!ANO_DIAGN %in% c(2020, 2021))

nomes_modelos <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")

rotulos_vars <- c(
  ESF          = "ESF teams per 100k pop.",
  gasto_k      = "Health expenditure per capita (BRL 1,000)",
  leitos       = "Hospital beds per 1,000 pop.",
  medicos      = "Physicians per 100k pop.",
  enfermeiros  = "Nurses per 100k pop.",
  mamografos   = "Mammography units per 100k pop.",
  pib_k        = "GDP per capita (BRL 1,000)",
  pop_mul_100k = "Female population (100,000 women)"
)


# FUNÇÕES AUXILIARES PARA ESTIMAÇÃO, P-VALORES EXATOS E TABELA LATEX COMPLETA

rodar_brasil_regioes <- function(df, fml, usar_pesos = FALSE) {
  estimar <- function(sub_df) {
    if (usar_pesos) {
      feols(fml, data = sub_df, weights = ~count, cluster = ~MUN_RESID)
    } else {
      feols(fml, data = sub_df, cluster = ~MUN_RESID)
    }
  }
  
  mods <- c(
    list(estimar(df)),
    lapply(1:5, function(r) estimar(df %>% filter(Regiao == r)))
  )
  names(mods) <- nomes_modelos
  mods
}

extrair_resultados_completos <- function(lista_modelos) {
  bind_rows(
    lapply(names(lista_modelos), function(nome) {
      ct <- as.data.frame(coeftable(lista_modelos[[nome]]))
      ct$Modelo   <- nome
      ct$Variavel <- rownames(ct)
      rownames(ct) <- NULL
      
      ct %>%
        select(
          Modelo,
          Variavel,
          Coeficiente = Estimate,
          Erro_Padrao = `Std. Error`,
          Estat_t     = `t value`,
          P_Valor     = `Pr(>|t|)`
        ) %>%
        mutate(
          Sig = case_when(
            P_Valor < 0.01 ~ "***",
            P_Valor < 0.05 ~ "**",
            P_Valor < 0.10 ~ "*",
            TRUE           ~ ""
          ),
          P_Colchetes = ifelse(
            P_Valor < 0.0001,
            "[<0.0001]",
            sprintf("[%.4f]", P_Valor)
          ),
          Coeficiente = round(Coeficiente, 4),
          Erro_Padrao = round(Erro_Padrao, 4),
          Estat_t     = round(Estat_t, 3),
          P_Valor     = round(P_Valor, 4)
        )
    })
  )
}


# 1. TABLE A.7: CASOS CIRÚRGICOS EM LOG (OLS, EXCLUINDO 2020–2021)

fml_casos <- log(casos) ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k |
  MUN_RESID + ANO_DIAGN

modelos_casos_sem_pandemia <- rodar_brasil_regioes(
  dados_sem_pandemia,
  fml = fml_casos,
  usar_pesos = FALSE
)

etable(
  modelos_casos_sem_pandemia,
  headers     = nomes_modelos,
  coefstat    = "pvalue",
  digits      = "r4",
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

tabela_completa_a7 <- extrair_resultados_completos(modelos_casos_sem_pandemia)
print(tabela_completa_a7)



### TABLE A.8 (excluded 2020–2021)  =====

fml_dias <- media_dias ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k + pop_mul_100k |
  MUN_RESID + ANO_DIAGN

modelos_dias_sem_pandemia <- rodar_brasil_regioes(
  dados_sem_pandemia,
  fml = fml_dias,
  usar_pesos = TRUE
)

etable(
  modelos_dias_sem_pandemia,
  headers     = nomes_modelos,
  coefstat    = "pvalue",
  digits      = "r4",
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

tabela_completa_a8 <- extrair_resultados_completos(modelos_dias_sem_pandemia)
print(tabela_completa_a8)



# TABLE A.9: =============

# 1. PREPARAÇÃO DAS VARIÁVEIS DE ESTADO (UF) E TEMPO NUMÉRICO
dados <- dados %>%
  mutate(
    UF      = substr(as.character(MUN_RESID), 1, 2),
    ano_num = as.numeric(as.character(ANO_DIAGN))
  )

# 2. DEFINIR OS NOMES EXATOS DAS VARIÁVEIS DEPENDENTES EM 'dados'
var_panelA <- "log(casos)"    # Outcome 1: Taxa de notificação cirúrgica (log)
var_panelB <- "media_dias"    # Outcome 2: Tempo de espera em dias (ajuste o nome se necessário)

controles <- "ESF + gasto + leitos + medicos + enfermeiros + mamografos + pib_pc + pop_mul"

# 3. ESTIMAR AS 4 ESPECIFICAÇÕES PARA O BRASIL (PANEL A E PANEL B)
especificacoes <- list(
  "Baseline"            = "MUN_RESID + ANO_DIAGN",
  "Region x Year FE"    = "MUN_RESID + Regiao^ANO_DIAGN",
  "State x Year FE"     = "MUN_RESID + UF^ANO_DIAGN",
  "State Linear Trends" = "MUN_RESID + ANO_DIAGN + UF[ano_num]"
)

mods_A <- lapply(especificacoes, function(fe) {
  feols(
    as.formula(paste(var_panelA, "~", controles, "|", fe)),
    data    = dados,
    cluster = ~MUN_RESID
  )
})

mods_B <- lapply(especificacoes, function(fe) {
  feols(
    as.formula(paste(var_panelB, "~", controles, "|", fe)),
    data    = dados,
    weights = ~count,
    cluster = ~MUN_RESID
  )
})

# 4. CONFERÊNCIA RÁPIDA DOS BETAS E P-VALORES EXATOS NO CONSOLE
cat("\n=== COMPARAÇÃO DOS BETAS E P-VALORES: PANEL A (NOTIFICAÇÕES) ===\n")
etable(
  mods_A,
  headers     = names(especificacoes),
  keep        = "ESF",
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

cat("\n=== COMPARAÇÃO DOS BETAS E P-VALORES: PANEL B (TEMPO DE ESPERA) ===\n")
etable(
  mods_B,
  headers     = names(especificacoes),
  keep        = "ESF",
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

# 5. FUNÇÃO PARA EXTRAIR RESULTADOS EXATOS (COEF, SE, T, P-VALOR E MUNICÍPIOS)
extrair_panel_a9 <- function(lista_modelos, nome_panel) {
  bind_rows(
    lapply(names(lista_modelos), function(spec) {
      m  <- lista_modelos[[spec]]
      ct <- as.data.frame(coeftable(m))
      tibble(
        Panel          = nome_panel,
        Especificacao  = spec,
        Variavel       = rownames(ct),
        Coeficiente    = ct[, 1],
        Erro_Padrao    = ct[, 2],
        Estat_t        = ct[, 3],
        P_Valor_Exato  = ct[, 4],
        Observacoes    = nobs(m),
        Municipios     = as.integer(m$fixef_sizes["MUN_RESID"]),
        R2             = as.numeric(r2(m, "r2")),
        Within_R2      = as.numeric(r2(m, "wr2"))
      ) %>%
        mutate(
          Sig = case_when(
            P_Valor_Exato < 0.01 ~ "***",
            P_Valor_Exato < 0.05 ~ "**",
            P_Valor_Exato < 0.10 ~ "*",
            TRUE                 ~ ""
          ),
          P_Colchetes = ifelse(
            P_Valor_Exato < 0.0001,
            "[<0.0001]",
            sprintf("[%.4f]", P_Valor_Exato)
          ),
          Coeficiente   = round(Coeficiente, 4),
          Erro_Padrao   = round(Erro_Padrao, 4),
          Estat_t       = round(Estat_t, 3),
          P_Valor_Exato = round(P_Valor_Exato, 4),
          R2            = round(R2, 3),
          Within_R2     = round(Within_R2, 3)
        )
    })
  )
}

res_a9_completo <- bind_rows(
  extrair_panel_a9(mods_A, "Panel A: Notification Rates"),
  extrair_panel_a9(mods_B, "Panel B: Waiting Times")
)

cat("\n=== RESUMO EXATO PARA A VARIABLE 'ESF' (PANELS A E B) ===\n")
print(res_a9_completo %>% filter(Variavel == "ESF"))

# 6. GERAR CÓDIGO LATEX DA TABLE A.9 COM P-VALORES EXATOS EM COLCHETES
gerar_latex_table_a9 <- function(mods_A, mods_B, res_df) {
  formatar_bloco_esf <- function(panel_nome, mods_lista) {
    sub <- res_df %>%
      filter(Panel == panel_nome, Variavel == "ESF") %>%
      slice(match(names(especificacoes), Especificacao))
    
    coef_tex <- ifelse(
      sub$Sig == "",
      sprintf("$%.4f$", sub$Coeficiente),
      sprintf("$%.4f^{%s}$", sub$Coeficiente, sub$Sig)
    )
    se_tex  <- sprintf("$(%.4f)$", sub$Erro_Padrao)
    p_tex   <- sprintf("$%s$", sub$P_Colchetes)
    obs_tex <- sapply(mods_lista, function(m) format(nobs(m), big.mark = ",", trim = TRUE))
    mun_tex <- sapply(mods_lista, function(m) format(as.integer(m$fixef_sizes["MUN_RESID"]), big.mark = ",", trim = TRUE))
    r2_tex  <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "r2"))))
    wr2_tex <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "wr2"))))
    
    cat("ESF teams per 100k pop. &", paste(coef_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(se_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(p_tex, collapse = " & "), "\\\\\n")
    cat("Observations &", paste(obs_tex, collapse = " & "), "\\\\\n")
    cat("Municipalities &", paste(mun_tex, collapse = " & "), "\\\\\n")
    cat("$R^2$ &", paste(r2_tex, collapse = " & "), "\\\\\n")
    cat("Within $R^2$ &", paste(wr2_tex, collapse = " & "), "\\\\\n")
  }
  
  cat("\n% ======================================================================\n")
  cat("% TABLE A.9 EM LATEX (COM P-VALORES EXATOS EM COLCHETES)\n")
  cat("% ======================================================================\n")
  cat("\\begin{table}[H]\n")
  cat("\\centering\n")
  cat("\\caption{Robustness to Region-Year, State-Year, and State-Specific Linear Trends: Brazil (2015--2023)}\n")
  cat("\\label{tab:robustness_trends}\n")
  cat("\\resizebox{\\textwidth}{!}{%\n")
  cat("\\begin{tabular}{lcccc}\n")
  cat("\\toprule\n")
  cat(" & \\textbf{Baseline} & \\textbf{Region $\\times$ Year FE} & \\textbf{State $\\times$ Year FE} & \\textbf{State Linear Trends} \\\\\n")
  cat(" & (1) & (2) & (3) & (4) \\\\\n")
  cat("\\midrule\n")
  cat("\\multicolumn{5}{l}{\\textit{Panel A: Log Surgical Breast Cancer Notification Rate}} \\\\\n")
  cat("\\midrule\n")
  formatar_bloco_esf("Panel A: Notification Rates", mods_A)
  cat("\\midrule\n")
  cat("\\multicolumn{5}{l}{\\textit{Panel B: Diagnosis-to-Surgery Waiting Time (Days)}} \\\\\n")
  cat("\\midrule\n")
  formatar_bloco_esf("Panel B: Waiting Times", mods_B)
  cat("\\midrule\n")
  cat("Time-varying controls & Yes & Yes & Yes & Yes \\\\\n")
  cat("Municipality fixed effects & Yes & Yes & Yes & Yes \\\\\n")
  cat("Year fixed effects & Yes & Yes & Yes & Yes \\\\\n")
  cat("Region $\\times$ Year fixed effects & No & Yes & No & No \\\\\n")
  cat("State $\\times$ Year fixed effects & No & No & Yes & No \\\\\n")
  cat("State-specific linear trends & No & No & No & Yes \\\\\n")
  cat("\\bottomrule\n")
  cat("\\end{tabular}%\n")
  cat("}\n")
  cat("\\begin{minipage}{\\textwidth}\n")
  cat("\\vspace{0.2cm}\n")
  cat("\\footnotesize \\textit{Notes:} Panel A reports two-way fixed-effects OLS estimates for the natural logarithm of the surgical breast cancer notification rate per 100,000 women, and Panel B reports weighted least-squares (WLS) estimates for municipality-year average diagnosis-to-surgery waiting times in days (weighted by surgical case counts). All specifications include the full set of time-varying municipal health-system and socioeconomic controls. Standard errors clustered at the municipality level are reported in parentheses, and exact $p$-values are reported in square brackets. $^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$.\n")
  cat("\\end{minipage}\n")
  cat("\\end{table}\n")
}

gerar_latex_table_a9(mods_A, mods_B, res_a9_completo)

### TABLE A.10 ==============
library(dplyr)
library(fixest)

# 1. PREPARAÇÃO DOS DADOS

dados <- dados %>%
  mutate(
    UF      = substr(as.character(MUN_RESID), 1, 2),
    ano_num = as.numeric(as.character(ANO_DIAGN))
  )

outcomes <- c(
  notificacoes = "log(casos)",
  tempo_espera = "media_dias"
)

controles <- "gasto + leitos + medicos + enfermeiros + mamografos + pib_pc + pop_mul"
headers_regioes <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")


# 2. FUNÇÃO MESTRE PARA ESTIMAR BRASIL + 5 REGIÕES (OLS NO PAINEL A / WLS NO B)

estimar_painel_regional <- function(
    dep_var,
    spec = c("region_year", "state_year", "state_trends"),
    padronizar = FALSE,
    usar_pesos = FALSE
) {
  spec <- match.arg(spec)
  var_esf <- if (padronizar) "ESF_sd" else "ESF"
  
  rodar_subamostra <- function(df, is_brazil = FALSE) {
    if (padronizar) {
      df <- df %>% mutate(ESF_sd = as.numeric(scale(ESF)))
    }
    
    fe_part <- switch(
      spec,
      "region_year"  = if (is_brazil) "MUN_RESID + Regiao^ANO_DIAGN" else "MUN_RESID + ANO_DIAGN",
      "state_year"   = "MUN_RESID + UF^ANO_DIAGN",
      "state_trends" = "MUN_RESID + ANO_DIAGN + UF[ano_num]"
    )
    
    fml <- as.formula(paste(dep_var, "~", var_esf, "+", controles, "|", fe_part))
    
    if (usar_pesos) {
      feols(fml, data = df, weights = ~count, cluster = ~MUN_RESID)
    } else {
      feols(fml, data = df, cluster = ~MUN_RESID)
    }
  }
  
  mods <- c(
    list(rodar_subamostra(dados, is_brazil = TRUE)),
    lapply(1:5, function(r) rodar_subamostra(dados %>% filter(Regiao == r), is_brazil = FALSE))
  )
  names(mods) <- headers_regioes
  mods
}


# 3. RODAR TODAS AS COMBINAÇÕES DE UMA VEZ

especificacoes <- c("region_year", "state_year", "state_trends")
resultados <- list()

for (out_nome in names(outcomes)) {
  resultados[[out_nome]] <- list()
  aplicar_peso <- (out_nome == "tempo_espera")
  
  for (sp in especificacoes) {
    resultados[[out_nome]][[sp]] <- list(
      unitario = estimar_painel_regional(
        outcomes[[out_nome]],
        spec       = sp,
        padronizar = FALSE,
        usar_pesos = aplicar_peso
      ),
      sd = estimar_painel_regional(
        outcomes[[out_nome]],
        spec       = sp,
        padronizar = TRUE,
        usar_pesos = aplicar_peso
      )
    )
  }
}


# 4. VISUALIZAR RESULTADOS E P-VALORES EXATOS NO CONSOLE (TABLE A.10)

cat("\n=== PAINEL A (TABLE A.10): NOTIFICAÇÕES - STATE x YEAR FE ===\n")
etable(
  resultados$notificacoes$state_year$unitario,
  headers     = headers_regioes,
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

cat("\n=== PAINEL B (TABLE A.10): TEMPO DE ESPERA (WLS) - STATE x YEAR FE ===\n")
etable(
  resultados$tempo_espera$state_year$unitario,
  headers     = headers_regioes,
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)


# 5. EXTRAIR DATA FRAME COM P-VALORES EXATOS E NÚMERO DE MUNICÍPIOS

extrair_resultados_a10 <- function(lista_modelos, nome_panel, var_interesse = "ESF") {
  bind_rows(
    lapply(names(lista_modelos), function(reg) {
      m  <- lista_modelos[[reg]]
      ct <- as.data.frame(coeftable(m))
      tibble(
        Panel         = nome_panel,
        Regiao        = reg,
        Variavel      = rownames(ct),
        Coeficiente   = ct[, 1],
        Erro_Padrao   = ct[, 2],
        Estat_t       = ct[, 3],
        P_Valor_Exato = ct[, 4],
        Observacoes   = nobs(m),
        Municipios    = as.integer(m$fixef_sizes["MUN_RESID"]),
        R2            = as.numeric(r2(m, "r2")),
        Within_R2     = as.numeric(r2(m, "wr2"))
      ) %>%
        filter(Variavel == var_interesse) %>%
        mutate(
          Sig = case_when(
            P_Valor_Exato < 0.01 ~ "***",
            P_Valor_Exato < 0.05 ~ "**",
            P_Valor_Exato < 0.10 ~ "*",
            TRUE                 ~ ""
          ),
          P_Colchetes = ifelse(
            P_Valor_Exato < 0.0001,
            "[<0.0001]",
            sprintf("[%.4f]", P_Valor_Exato)
          ),
          Coeficiente   = round(Coeficiente, 4),
          Erro_Padrao   = round(Erro_Padrao, 4),
          Estat_t       = round(Estat_t, 3),
          P_Valor_Exato = round(P_Valor_Exato, 4),
          R2            = round(R2, 3),
          Within_R2     = round(Within_R2, 3)
        )
    })
  )
}

res_a10_completo <- bind_rows(
  extrair_resultados_a10(resultados$notificacoes$state_year$unitario, "Panel A: Notification Rates", "ESF"),
  extrair_resultados_a10(resultados$tempo_espera$state_year$unitario, "Panel B: Waiting Times", "ESF"),
  extrair_resultados_a10(resultados$notificacoes$state_year$sd,       "Panel A (1-SD): Notification Rates", "ESF_sd"),
  extrair_resultados_a10(resultados$tempo_espera$state_year$sd,       "Panel B (1-SD): Waiting Times", "ESF_sd")
)

cat("\n=== RESUMO EXATO DA TABLE A.10 (UNITÁRIO E PADRONIZADO 1-SD) ===\n")
print(res_a10_completo, n = Inf)


# 6. GERAR CÓDIGO LATEX COMPLETO DA TABLE A.10 COM P-VALORES EXATOS

gerar_latex_table_a10 <- function(mods_A, mods_B, res_df) {
  formatar_bloco_a10 <- function(panel_nome, mods_lista) {
    sub <- res_df %>%
      filter(Panel == panel_nome) %>%
      slice(match(headers_regioes, Regiao))
    
    coef_tex <- ifelse(
      sub$Sig == "",
      sprintf("$%.4f$", sub$Coeficiente),
      sprintf("$%.4f^{%s}$", sub$Coeficiente, sub$Sig)
    )
    se_tex  <- sprintf("$(%.4f)$", sub$Erro_Padrao)
    p_tex   <- sprintf("$%s$", sub$P_Colchetes)
    obs_tex <- sapply(mods_lista, function(m) format(nobs(m), big.mark = ",", trim = TRUE))
    mun_tex <- sapply(mods_lista, function(m) format(as.integer(m$fixef_sizes["MUN_RESID"]), big.mark = ",", trim = TRUE))
    r2_tex  <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "r2"))))
    wr2_tex <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "wr2"))))
    
    cat("ESF teams per 100k pop. &", paste(coef_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(se_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(p_tex, collapse = " & "), "\\\\\n")
    cat("Observations &", paste(obs_tex, collapse = " & "), "\\\\\n")
    cat("Municipalities &", paste(mun_tex, collapse = " & "), "\\\\\n")
    cat("$R^2$ &", paste(r2_tex, collapse = " & "), "\\\\\n")
    cat("Within $R^2$ &", paste(wr2_tex, collapse = " & "), "\\\\\n")
  }
  
  cat("\n% ======================================================================\n")
  cat("% TABLE A.10 EM LATEX (STATE x YEAR FE COM P-VALORES EXATOS)\n")
  cat("% ======================================================================\n")
  cat("\\begin{table}[H]\n")
  cat("\\centering\n")
  cat("\\caption{Regional Robustness with State-by-Year Fixed Effects: Brazil and Macro-Regions (2015--2023)}\n")
  cat("\\label{tab:regional_state_year}\n")
  cat("\\resizebox{\\textwidth}{!}{%\n")
  cat("\\begin{tabular}{lcccccc}\n")
  cat("\\toprule\n")
  cat(" & \\textbf{Brazil} & \\textbf{North} & \\textbf{Northeast} & \\textbf{Southeast} & \\textbf{South} & \\textbf{Central-West} \\\\\n")
  cat(" & (1) & (2) & (3) & (4) & (5) & (6) \\\\\n")
  cat("\\midrule\n")
  cat("\\multicolumn{7}{l}{\\textit{Panel A: Log Surgical Breast Cancer Notification Rate}} \\\\\n")
  cat("\\midrule\n")
  formatar_bloco_a10("Panel A: Notification Rates", mods_A)
  cat("\\midrule\n")
  cat("\\multicolumn{7}{l}{\\textit{Panel B: Diagnosis-to-Surgery Waiting Time (Days)}} \\\\\n")
  cat("\\midrule\n")
  formatar_bloco_a10("Panel B: Waiting Times", mods_B)
  cat("\\midrule\n")
  cat("Time-varying controls & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("Municipality fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("State $\\times$ Year fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("\\bottomrule\n")
  cat("\\end{tabular}%\n")
  cat("}\n")
  cat("\\begin{minipage}{\\textwidth}\n")
  cat("\\vspace{0.2cm}\n")
  cat("\\footnotesize \\textit{Notes:} Panel A reports OLS fixed-effects estimates for the natural logarithm of the surgical breast cancer notification rate per 100,000 women, and Panel B reports weighted least-squares (WLS) estimates for municipality-year average diagnosis-to-surgery waiting times in days (weighted by surgical case counts). All specifications include municipality fixed effects, state-by-year fixed effects, and the full set of time-varying municipal controls. Standard errors clustered at the municipality level are reported in parentheses, and exact $p$-values are reported in square brackets. $^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$.\n")
  cat("\\end{minipage}\n")
  cat("\\end{table}\n")
}

gerar_latex_table_a10(
  resultados$notificacoes$state_year$unitario,
  resultados$tempo_espera$state_year$unitario,
  res_a10_completo
)
#cat("\n=== PAINEL B (TABLE A.9, COL. 4): TEMPO DE ESPERA (WLS) - STATE LINEAR TRENDS ===\n")
#etable(resultados$tempo_espera$state_trends$unitario, headers = headers_regioes, digits = "r4", tex = FALSE)



#
############ TABLE A.11 - PPML 5570 ========
library(readxl)
library(dplyr)
library(fixest)


# 0. CARREGAR DADOS E REESCALONAR COVARIÁVEIS MONETÁRIAS (BRL 1,000)

dados_5570 <- read_excel(
  "SUPPLEMENTARY_DATASET.xlsx",
  sheet = "Panel_5570",
  na = c("", "NA", "...")
) %>%
  mutate(
    gasto_k = gasto / 1000,
    pib_k   = pib_pc / 1000
  )

#### TABLE 11.B (3585) 

#dados_3585 <- read_excel(
 # "SUPPLEMENTARY_DATASET.xlsx",
#  sheet = "Panel_3585",
 # na = c("", "NA", "...")
#) %>%
 # mutate(
  #  gasto_k = gasto / 1000,
   # pib_k   = pib_pc / 1000
  #)

### PANDEMIC 2020-2021 (opcional)
# dados_5570 <- dados_5570 %>%
#   filter(!ANO_DIAGN %in% c(2020, 2021))

nomes_modelos <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")

rotulos_vars <- c(
  ESF         = "ESF teams per 100k pop.",
  gasto_k     = "Health expenditure per capita (BRL 1,000)",
  leitos      = "Hospital beds per 1,000 pop.",
  medicos     = "Physicians per 100k pop.",
  enfermeiros = "Nurses per 100k pop.",
  mamografos  = "Mammography units per 100k pop.",
  pib_k       = "GDP per capita (BRL 1,000)"
)


# 1. FUNÇÕES AUXILIARES: ESTIMAÇÃO PPML, P-VALORES EXATOS E SAÍDA LATEX

fml_ppml <- count ~ ESF + gasto_k + leitos + medicos +
  enfermeiros + mamografos + pib_k |
  MUN_RESID + ANO_DIAGN

rodar_ppml_brasil_regioes <- function(df) {
  mods <- c(
    list(fepois(fml_ppml, offset = ~log(pop_mul), data = df, cluster = ~MUN_RESID)),
    lapply(1:5, function(r) {
      fepois(fml_ppml, offset = ~log(pop_mul), data = df %>% filter(Regiao == r), cluster = ~MUN_RESID)
    })
  )
  names(mods) <- nomes_modelos
  mods
}

extrair_resultados_ppml <- function(lista_modelos) {
  bind_rows(
    lapply(names(lista_modelos), function(nome) {
      ct <- as.data.frame(coeftable(lista_modelos[[nome]]))
      tibble(
        Modelo      = nome,
        Variavel    = rownames(ct),
        Coeficiente = ct[, 1],
        Erro_Padrao = ct[, 2],
        Estat_z     = ct[, 3],
        P_Valor     = ct[, 4]
      ) %>%
        mutate(
          Sig = case_when(
            P_Valor < 0.01 ~ "***",
            P_Valor < 0.05 ~ "**",
            P_Valor < 0.10 ~ "*",
            TRUE           ~ ""
          ),
          P_Colchetes = ifelse(
            P_Valor < 0.0001,
            "[<0.0001]",
            sprintf("[%.4f]", P_Valor)
          ),
          Coeficiente = round(Coeficiente, 4),
          Erro_Padrao = round(Erro_Padrao, 4),
          Estat_z     = round(Estat_z, 3),
          P_Valor     = round(P_Valor, 4)
        )
    })
  )
}

gerar_latex_table_a11 <- function(lista_modelos, tabela_res) {
  cat("\n% ======================================================================\n")
  cat("% TABLE A.11 COMPLETA EM LATEX (PPML COM P-VALORES EXATOS E MUNICÍPIOS)\n")
  cat("% ======================================================================\n")
  cat("\\begin{table}[H]\n")
  cat("\\centering\n")
  cat("\\caption{Sensitivity Analysis: Full-Panel PPML Fixed-Effects Models of Surgical Breast Cancer Notification Counts Across Brazil and Macro-Regions (2015--2023)}\n")
  cat("\\label{tab:ppml_notification_regions}\n")
  cat("\\resizebox{\\textwidth}{!}{%\n")
  cat("\\begin{tabular}{lcccccc}\n")
  cat("\\toprule\n")
  cat(" & \\textbf{Brazil} & \\textbf{North} & \\textbf{Northeast} & \\textbf{Southeast} & \\textbf{South} & \\textbf{Central-West} \\\\\n")
  cat(" & (1) & (2) & (3) & (4) & (5) & (6) \\\\\n")
  cat("\\midrule\n")
  
  for (v in names(rotulos_vars)) {
    sub_v <- tabela_res %>%
      filter(Variavel == v) %>%
      slice(match(nomes_modelos, Modelo))
    
    coef_tex <- ifelse(
      sub_v$Sig == "",
      sprintf("$%.4f$", sub_v$Coeficiente),
      sprintf("$%.4f^{%s}$", sub_v$Coeficiente, sub_v$Sig)
    )
    se_tex <- sprintf("$(%.4f)$", sub_v$Erro_Padrao)
    p_tex  <- sprintf("$%s$", sub_v$P_Colchetes)
    
    cat(rotulos_vars[v], "&", paste(coef_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(se_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(p_tex, collapse = " & "), "\\\\\n")
  }
  
  obs_tex  <- sapply(lista_modelos, function(m) format(nobs(m), big.mark = ",", trim = TRUE))
  mun_tex  <- sapply(lista_modelos, function(m) format(as.integer(m$fixef_sizes["MUN_RESID"]), big.mark = ",", trim = TRUE))
  cor2_tex <- sapply(lista_modelos, function(m) sprintf("%.3f", as.numeric(r2(m, "cor2"))))
  pr2_tex  <- sapply(lista_modelos, function(m) sprintf("%.3f", as.numeric(r2(m, "pr2"))))
  bic_tex  <- sapply(lista_modelos, function(m) format(round(BIC(m), 1), big.mark = ",", nsmall = 1, trim = TRUE))
  
  cat("\\midrule\n")
  cat("Municipality fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("Year fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("\\midrule\n")
  cat("Observations &", paste(obs_tex, collapse = " & "), "\\\\\n")
  cat("Municipalities &", paste(mun_tex, collapse = " & "), "\\\\\n")
  cat("Squared correlation &", paste(cor2_tex, collapse = " & "), "\\\\\n")
  cat("Pseudo $R^2$ &", paste(pr2_tex, collapse = " & "), "\\\\\n")
  cat("BIC &", paste(bic_tex, collapse = " & "), "\\\\\n")
  cat("\\bottomrule\n")
  cat("\\end{tabular}%\n")
  cat("}\n")
  cat("\\begin{minipage}{\\textwidth}\n")
  cat("\\vspace{0.2cm}\n")
  cat("\\footnotesize \\textit{Notes:} This table reports Poisson Pseudo-Maximum Likelihood (PPML) two-way fixed-effects estimates on the full balanced panel of Brazilian municipalities (2015--2023), using raw surgical breast cancer case counts (\\texttt{count}) as the dependent variable and $\\log(\\texttt{pop\\_mul})$ as the population exposure offset. Column (1) reports estimates for Brazil (after dropping all-zero municipalities due to fixed-effect separation and observations with missing covariates), and Columns (2)--(6) report stratified estimates by Brazilian macro-region. Monetary covariates are scaled in thousands of Brazilian Reais (BRL 1,000). Standard errors clustered at the municipality level are reported in parentheses, and exact $p$-values are reported in square brackets. $^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$.\n")
  cat("\\end{minipage}\n")
  cat("\\end{table}\n")
}


# 2. PAINEL COMPLETO (2015–2023) - BRASIL E MACRORREGIÕES

library(fixest)
modelos_ppml_todos <- rodar_ppml_brasil_regioes(dados_5570)

etable(
  modelos_ppml_todos,
  headers     = nomes_modelos,
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)

tabela_completa_a11 <- extrair_resultados_ppml(modelos_ppml_todos)
print(tabela_completa_a11)

# Gerar código LaTeX completo da Table A.11 no console
gerar_latex_table_a11(modelos_ppml_todos, tabela_completa_a11)




#### TABLE A.12 ========================

setwd("C:/Users/alana/OneDrive/Documentos/Pos-doutorado/ARTIGO_IJHPM/SUBMISSAO1/Submissao_WILEY/REVISAO1/REVISAO 2")

load("espera.Rda")


library(dplyr)

# 1. Criar as variáveis 'tempo' (numérica em dias) e 'regiao' (1 a 5)
espera <- espera %>%
  mutate(
    # Converter fatores de data para Date (dd/mm/yyyy) e calcular diferença em dias
    dt_diag_num = as.Date(as.character(DT_DIAG), format = "%d/%m/%Y"),
    dt_trat_num = as.Date(as.character(DT_TRAT), format = "%d/%m/%Y"),
    tempo       = as.numeric(dt_trat_num - dt_diag_num),
    
    # Extrair o 1º dígito do código IBGE da UF de residência:
    # 1 = North, 2 = Northeast, 3 = Southeast, 4 = South, 5 = Central-West
    regiao      = as.integer(substr(as.character(UF_RESID), 1, 1))
  ) %>%
  select(-dt_diag_num, -dt_trat_num)

# 2. Conferência: verificar se 'tempo' bate exatamente com 'TEMPO_TRAT'
# (No PAINEL-Oncologia, TEMPO_TRAT possui códigos especiais como "99999" ou "09999" para sem tratamento;
#  quando DT_TRAT não é NA, os valores numéricos devem ser idênticos)
espera %>%
  filter(!is.na(tempo)) %>%
  mutate(tempo_trat_orig = as.numeric(as.character(TEMPO_TRAT))) %>%
  summarise(
    total_validos = n(),
    identicos     = sum(tempo == tempo_trat_orig, na.rm = TRUE),
    diferentes    = sum(tempo != tempo_trat_orig, na.rm = TRUE)
  ) %>%
  print()

# 3. Conferir a distribuição de 'regiao'
table(espera$regiao, useNA = "ifany")

library(readxl)

dad_munic = read_xlsx("SUPPLEMENTARY_DATASET.xlsx", sheet = "PANEL_PROP")

dad_munic$gasto <- as.numeric(dad_munic$gasto)


dad_munic <- dad_munic %>%
  mutate(
    ANO_DIAG = as.integer(as.character(ANO_DIAGN))
  )

# Fórmula com prop_60dias como variável dependente
fml_prop60 <- prop_60dias ~ ESF + gasto + leitos + medicos +
  enfermeiros + mamografos + pib_pc + pop_mul |
  MUN_RESID + ANO_DIAG

# Função auxiliar para rodar Brasil + 5 regiões na ordem exata das colunas (com pesos)
rodar_brasil_regioes <- function(df) {
  c(
    list(feols(fml_prop60, data = df, weights = ~count, cluster = ~MUN_RESID)),
    lapply(1:5, function(r) {
      feols(fml_prop60, data = df %>% filter(Regiao == r), weights = ~count, cluster = ~MUN_RESID)
    })
  )
}


# 1. TODOS OS ANOS (2015–2023, incluindo 2020 e 2021)

modelos_prop60_todos <- rodar_brasil_regioes(dad_munic)

library(fixest)
etable(
  modelos_prop60_todos,
  headers = c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West"),
  digits = 4,
  tex = FALSE)



library(dplyr)

# 1. Filtrar exatamente os 16.659 município-anos da amostra final (sem singletons/NAs)
amostra_final <- dad_munic[obs(modelos_prop60_todos[[1]]), c("MUN_RESID", "ANO_DIAG", "Regiao")] %>%
  mutate(MUN_RESID = as.character(MUN_RESID))

# 2. Mediana e IQR no nível dos pacientes dentro da amostra analítica
espera_analitica <- espera %>%
  mutate(
    ANO_DIAG  = as.integer(as.character(ANO_DIAGN)),
    cid_str   = trimws(as.character(DIAG_DETH)),
    MUN_RESID = as.character(MUN_RESID)
  ) %>%
  filter(
    grepl("^C50", cid_str),
    as.character(SEXO) == "F",
    as.character(TRATAMENTO) == "1",
    ANO_DIAG >= 2015 & ANO_DIAG <= 2023,
    !is.na(tempo)
  ) %>%
  inner_join(amostra_final, by = c("MUN_RESID", "ANO_DIAG"))

# 3. Resumo Brasil e por Região (Mediana, Q1, Q3 e IQR)
resumo_iqr <- bind_rows(
  espera_analitica %>%
    summarise(
      Region     = "Brazil",
      N_patients = n(),
      Median     = median(tempo),
      Q25        = quantile(tempo, 0.25),
      Q75        = quantile(tempo, 0.75),
      IQR        = IQR(tempo),
      Share_60d  = mean(tempo <= 60) * 100
    ),
  espera_analitica %>%
    group_by(Regiao) %>%
    summarise(
      N_patients = n(),
      Median     = median(tempo),
      Q25        = quantile(tempo, 0.25),
      Q75        = quantile(tempo, 0.75),
      IQR        = IQR(tempo),
      Share_60d  = mean(tempo <= 60) * 100,
      .groups    = "drop"
    ) %>%
    mutate(Region = c("North", "Northeast", "Southeast", "South", "Central-West")[Regiao]) %>%
    select(-Regiao)
)

print(resumo_iqr)





##### TABLE A.13 ================

library(dplyr)
library(fixest)


# 1. REESCALONAMENTO DAS COVARIÁVEIS (MESMO PADRÃO DAS TABLES A.5–A.8 E A.11)

# Cria um novo objeto para evitar reescalonamento duplicado caso o script seja rodado novamente
dad_munic_a13 <- dad_munic %>%
  mutate(
    ANO_DIAG     = as.integer(as.character(ANO_DIAG)),
    gasto_1k     = as.numeric(gasto) / 1000,       # BRL 1,000
    pib_pc_1k    = as.numeric(pib_pc) / 1000,      # BRL 1,000
    pop_mul_100k = as.numeric(pop_mul) / 100000    # 100,000 women
  )


# 2. ESPECIFICAÇÃO E ESTIMAÇÃO DO MODELO COMPLETO (BRASIL + 5 MACRORREGIÕES)

fml_prop60 <- prop_60dias ~ ESF + gasto_1k + leitos + medicos +
  enfermeiros + mamografos + pib_pc_1k + pop_mul_100k |
  MUN_RESID + ANO_DIAG

headers_regioes <- c("Brazil", "North", "Northeast", "Southeast", "South", "Central-West")

rodar_brasil_regioes <- function(df) {
  mods <- c(
    list(feols(fml_prop60, data = df, weights = ~count, cluster = ~MUN_RESID)),
    lapply(1:5, function(r) {
      feols(fml_prop60, data = df %>% filter(Regiao == r), weights = ~count, cluster = ~MUN_RESID)
    })
  )
  names(mods) <- headers_regioes
  mods
}

modelos_prop60_todos <- rodar_brasil_regioes(dad_munic_a13)


# 3. CONFERÊNCIA NO CONSOLE (TODAS AS VARIÁVEIS + P-VALORES EXATOS)

cat("\n=== TABLE A.13 COMPLETA (REESCALONADA): PROPORÇÃO DE CIRURGIAS <= 60 DIAS ===\n")
etable(
  modelos_prop60_todos,
  headers     = headers_regioes,
  coefstat    = "pvalue",
  digits      = "r4",
  fixef_sizes = TRUE,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex         = FALSE
)


# 4. EXTRAIR DATA FRAME COM TODOS OS REGRESSORES E P-VALORES EXATOS

extrair_modelo_completo_a13 <- function(lista_modelos) {
  bind_rows(
    lapply(names(lista_modelos), function(reg) {
      m  <- lista_modelos[[reg]]
      ct <- as.data.frame(coeftable(m))
      
      tibble(
        Regiao        = reg,
        Variavel      = rownames(ct),
        Coeficiente   = ct[, 1],
        Erro_Padrao   = ct[, 2],
        Estat_t       = ct[, 3],
        P_Valor_Exato = ct[, 4],
        Observacoes   = nobs(m),
        Municipios    = as.integer(m$fixef_sizes["MUN_RESID"]),
        R2            = as.numeric(r2(m, "r2")),
        Within_R2     = as.numeric(r2(m, "wr2"))
      ) %>%
        mutate(
          Sig = case_when(
            P_Valor_Exato < 0.01 ~ "***",
            P_Valor_Exato < 0.05 ~ "**",
            P_Valor_Exato < 0.10 ~ "*",
            TRUE                 ~ ""
          ),
          P_Colchetes = ifelse(
            P_Valor_Exato < 0.0001,
            "[<0.0001]",
            sprintf("[%.4f]", P_Valor_Exato)
          ),
          Coeficiente   = round(Coeficiente, 4),
          Coeficiente   = ifelse(Coeficiente == 0, 0, Coeficiente), # evita "-0.0000"
          Erro_Padrao   = round(Erro_Padrao, 4),
          Estat_t       = round(Estat_t, 3),
          P_Valor_Exato = round(P_Valor_Exato, 4),
          R2            = round(R2, 3),
          Within_R2     = round(Within_R2, 3)
        )
    })
  )
}

res_a13_completo <- extrair_modelo_completo_a13(modelos_prop60_todos)

cat("\n=== TABELA DE RESULTADOS COMPLETOS (COEF, SE, T, P-VALOR) ===\n")
print(res_a13_completo, n = Inf, width = Inf)


# 5. GERAR CÓDIGO LATEX DA TABLE A.13 PADRONIZADA COM AS TABLES A.5–A.8

gerar_latex_table_a13_completa <- function(mods_lista, res_df) {
  vars_ordem <- c(
    "ESF", "gasto_1k", "leitos", "medicos",
    "enfermeiros", "mamografos", "pib_pc_1k", "pop_mul_100k"
  )
  
  labels_vars <- c(
    ESF          = "ESF teams per 100k pop.",
    gasto_1k     = "Health expenditure per capita (BRL 1,000)",
    leitos       = "Hospital beds per 1,000 pop.",
    medicos      = "Physicians per 100k pop.",
    enfermeiros  = "Nurses per 100k pop.",
    mamografos   = "Mammography units per 100k pop.",
    pib_pc_1k    = "GDP per capita (BRL 1,000)",
    pop_mul_100k = "Female population (100,000 women)"
  )
  
  obs_tex <- sapply(mods_lista, function(m) format(nobs(m), big.mark = ",", trim = TRUE))
  mun_tex <- sapply(mods_lista, function(m) format(as.integer(m$fixef_sizes["MUN_RESID"]), big.mark = ",", trim = TRUE))
  r2_tex  <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "r2"))))
  wr2_tex <- sapply(mods_lista, function(m) sprintf("%.3f", as.numeric(r2(m, "wr2"))))
  
  cat("\n% ======================================================================\n")
  cat("% TABLE A.13 COMPLETA EM LATEX (REESCALONADA E PADRONIZADA)\n")
  cat("% ======================================================================\n")
  cat("\\begin{table}[H]\n")
  cat("\\centering\n")
  cat("\\scriptsize\n")
  cat("\\renewcommand{\\arraystretch}{0.95}\n")
  cat("\\caption{Association of ESF Supply with the Proportion of Breast Cancer Surgeries Initiated Within 60 Days across Brazil and Macro-Regions (2015--2023)}\n")
  cat("\\label{tab:prop_60days_regions_full}\n")
  cat("\\begin{tabular}{lcccccc}\n")
  cat("\\toprule\n")
  cat("Variables & Brazil & North & Northeast & Southeast & South & Central-West \\\\\n")
  cat(" & (1) & (2) & (3) & (4) & (5) & (6) \\\\\n")
  cat("\\midrule\n")
  cat("\\multicolumn{7}{l}{\\textit{\\textbf{Dependent variable: Proportion of surgical cases treated within 60 days}}} \\\\\n")
  
  for (v in vars_ordem) {
    sub <- res_df %>%
      filter(Variavel == v) %>%
      slice(match(headers_regioes, Regiao))
    
    coef_tex <- ifelse(
      sub$Sig == "",
      sprintf("$%.4f$", sub$Coeficiente),
      sprintf("$%.4f^{%s}$", sub$Coeficiente, sub$Sig)
    )
    se_tex <- sprintf("$(%.4f)$", sub$Erro_Padrao)
    p_tex  <- sprintf("$%s$", sub$P_Colchetes)
    
    cat(labels_vars[[v]], "&", paste(coef_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(se_tex, collapse = " & "), "\\\\\n")
    cat(" &", paste(p_tex, collapse = " & "), "\\\\\n")
  }
  
  cat("\\midrule\n")
  cat("Municipality fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("Year fixed effects & Yes & Yes & Yes & Yes & Yes & Yes \\\\\n")
  cat("Observations &", paste(obs_tex, collapse = " & "), "\\\\\n")
  cat("Municipalities &", paste(mun_tex, collapse = " & "), "\\\\\n")
  cat("$R^2$ &", paste(r2_tex, collapse = " & "), "\\\\\n")
  cat("Within $R^2$ &", paste(wr2_tex, collapse = " & "), "\\\\\n")
  cat("\\bottomrule\n")
  cat("\\end{tabular}\n")
  cat("\\begin{minipage}{0.95\\textwidth}\n")
  cat("\\vspace{0.2cm}\n")
  cat("\\footnotesize \\textit{Notes:} This table reports the full two-way fixed-effects weighted least-squares (WLS) estimates for the municipality-year proportion of surgical breast cancer cases initiated within the 60-day statutory threshold (Federal Law No. 12,732/2012) across Brazil and its five macro-regions (2015--2023). Municipality-year observations are weighted by the number of surgical cases (analytic weights). Monetary covariates are scaled in thousands of Brazilian Reais (BRL 1,000), and female population is scaled in units of 100,000 women. Standard errors clustered at the municipality level are reported in parentheses, and exact $p$-values are reported in square brackets. $^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$.\n")
  cat("\\end{minipage}\n")
  cat("\\end{table}\n")
}

gerar_latex_table_a13_completa(modelos_prop60_todos, res_a13_completo)
