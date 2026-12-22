### Pacotes ----

library(rbcb)
library(GetBCBData)
library(sidrar)
library(zoo)
library(dplyr)
library(lubridate)
library(tidyr)
library(rmarkdown)
library(ggplot2)
library(writexl)

### Extração ----

# 1. Definir os códigos 
codigos_sgs <- c(13762, 4144, 4390, 433, 4382, 1211)

# 2. Extrair os dados brutos todos juntos
dados_brutos <- gbcbd_get_series(id = codigos_sgs,
                                 first.date = "2010-01-01",
                                 last.date = "2025-12-31")

# 2.1 Criar a tabela do deflator filtrando apenas a série 1211
deflator_anual <- dados_brutos %>%
  filter(id.num == 1211) %>%
  mutate(
    ano = format(ref.date, "%Y"),
    deflator_ano = value,
    # Converte a inflação anual do deflator numa taxa equivalente mensal
    taxa_mensalizada.def = (1 + value / 100)^(1/12) - 1 
  ) %>%
  select(ano, deflator_ano, taxa_mensalizada.def)

# 3. Criação da régua mensal integrada com o Deflator
datas_mensais <- data.frame(
  ref.date = seq(
    from = floor_date(as.Date("2010-01-01"), "month"), 
    to = as.Date("2025-12-31"), 
    by = "month"
  )
) %>%
  mutate(ano = format(ref.date, "%Y")) %>%
  # Junta a taxa mensalizada do deflator baseada no ano correspondente
  left_join(deflator_anual, by = "ano") %>%
  select(-ano) # Remove a coluna ano para manter a régua limpa

### Limpeza e Cruzamento ----

dados_consolidados <- dados_brutos %>%
 
  filter(id.num != 1211) %>% 
  select(ref.date, id.num, value) %>%
  pivot_wider(names_from = id.num, values_from = value) %>%
  arrange(ref.date) %>%
  rename(
    dbgg      = `13762`,
    primario  = `4144`,
    selic     = `4390`,
    ipca      = `433`,
    pib_12m   = `4382`
  ) %>%
  
 
  left_join(datas_mensais, by = "ref.date") %>%
  mutate(cresc.pib = (pib_12m / lag(pib_12m)) - 1)

### Decomposição ----

decomposicao <- dados_consolidados %>%
  mutate(
    # 1. Desanualização da Selic e IPCA
    ipca_mensal = ipca/100,
    selic_mensal = selic/100,
    
    
    # 2. ACUMULADAS EM 12 MESES (O Padrão-Ouro Macroeconômico)
    ipca_acum_12m = (rollapply(1 + ipca_mensal, width = 12, FUN = prod, fill = NA, align = "right") - 1) * 100,
    selic_acum_12m = (rollapply(1 + selic_mensal, width = 12, FUN = prod, fill = NA, align = "right") - 1) * 100,
    
    # 3. ANUALIZADAS PONTUAIS (Para análise de choque em mês específico)
    ipca_anualizado = ((1 + ipca_mensal)^12 - 1) * 100,
    selic_anualizada = ((1 + selic_mensal)^12 - 1) * 100,
    
    # 4. SÉRIE AUXILIAR DO CRESCIMENTO DO PIB ACUMULADO EM 12 MESES (YEAR-OVER-YEAR)
    
    var_pib_12m = (pib_12m / lag(pib_12m, n = 12) - 1) * 100,
    
    # 5. Cálculos da dinâmica da dívida
    var_divida     = dbgg - lag(dbgg),
    primario_perc  = (primario/pib_12m) * 100,
    
    # Variáveis Nominais
    juros_nom      = (selic_mensal / (1 + cresc.pib)) * lag(dbgg), # Juros Nominais (fórmula exata)
    efeito_pib.nom = -(cresc.pib / (1 + cresc.pib)) * lag(dbgg),   # Efeito PIB
    
    # Variáveis Reais - IPCA
    selic_real_mensal = ((1 + selic_mensal) / (1 + ipca_mensal)) - 1, 
    cresc_real_ipca  = ((1 + cresc.pib) / (1 + ipca_mensal)) - 1,
    juros_reais.ipca  = (selic_real_mensal / (1 + cresc_real_ipca)) * lag(dbgg), #Juros Reais calculados sobre o IPCA
  
    correcao_monetaria.ipca = juros_nom - juros_reais.ipca,
    efeito_pib.real.ipca = -(cresc_real_ipca / (1 + cresc.pib)) * lag(dbgg), #Efeito PIB real calculado sobre o IPCA
    efeito_inflacao_pib.ipca = efeito_pib.nom - efeito_pib.real.ipca,
    
    # Variáveis Reais - Deflator
   
    selic_real_def         = ((1 + selic_mensal) / (1 + taxa_mensalizada.def)) - 1,
    cresc_real_def          = ((1 + cresc.pib) / (1 + taxa_mensalizada.def)) - 1,
    juros_reais.def          = (selic_real_def / (1 + cresc_real_def)) * lag(dbgg),
    
    correcao_monetaria.def = juros_nom - juros_reais.def,
    efeito_pib.real.def     = -(cresc_real_def / (1 + cresc.pib)) * lag(dbgg),
    

    efeito_inflacao_pib.def = efeito_pib.nom - efeito_pib.real.def, 
    
    # 3. Cálculo do resíduo (ajuste patrimonial/estatístico)
    aj_estatistico = var_divida - (primario_perc + juros_nom + efeito_pib.nom),
    
    aj_estatistico_ipca = var_divida - (primario_perc + juros_reais.ipca + correcao_monetaria.ipca + efeito_pib.real.ipca + efeito_inflacao_pib.ipca),
    
    aj_estatistico_def = var_divida - (primario_perc + juros_reais.def + correcao_monetaria.def + efeito_pib.real.def + efeito_inflacao_pib.def)
  ) %>%
  filter(ref.date >= "2011-01-01") %>%
  select(ref.date, var_divida, primario_perc,  
         juros_nom, efeito_pib.nom, 
         juros_reais.ipca, efeito_pib.real.ipca, correcao_monetaria.ipca, efeito_inflacao_pib.ipca,
         juros_reais.def, efeito_pib.real.def, correcao_monetaria.def, efeito_inflacao_pib.def, 
         aj_estatistico, aj_estatistico_ipca, aj_estatistico_def, selic, selic_acum_12m, selic_anualizada, 
         ipca, ipca_acum_12m, ipca_anualizado,  var_pib_12m, dbgg)

decomposicao <- decomposicao %>% mutate(ref.date = as.Date(ref.date))

### Agregado anual ----

tabela_anual <- decomposicao %>%
  mutate(ano = format(ref.date, "%Y")) %>%
  group_by(ano) %>%
  summarise(
    var_divida_ano     = sum(var_divida),
    primario_ano       = sum(primario_perc),
    
    # Nominais
    juros_nom_ano      = sum(juros_nom),
    efeito_pib.nom_ano = sum(efeito_pib.nom),
    aj_estatistico_ano = sum(aj_estatistico),
    
    
    
    # IPCA
    juros_reais_ano.ipca        = sum(juros_reais.ipca),
    correcao_monetaria_ano.ipca = sum(correcao_monetaria.ipca),
    efeito_pib.real_ano.ipca    = sum(efeito_pib.real.ipca),
    efeito_inflacao_pib_ano.ipca = sum(efeito_inflacao_pib.ipca),
    aj_estatistico_ano.ipca     = sum(aj_estatistico_ipca),
    
    # Deflator
    juros_reais_ano.def         = sum(juros_reais.def),
    correcao_monetaria_ano.def  = sum(correcao_monetaria.def),
    efeito_pib.real_ano.def     = sum(efeito_pib.real.def),
    efeito_inflacao_pib_ano.def = sum(efeito_inflacao_pib.def),
    aj_estatistico_ano.def      = sum(aj_estatistico_def),
    
    dbgg_dezembro = last(dbgg),
    
    # Taxas acumuladas no ano:
    selic_acumulada_ano   = (prod(1 + selic/100) - 1) * 100,
    ipca_acumulado_ano    = (prod(1 + ipca/100) - 1) * 100,
    cresc_pib_nominal_ano = last(var_pib_12m) 
  ) %>%
 
  left_join(deflator_anual %>% select(ano, deflator_ano), by = "ano") %>%
  mutate(
    # Cenário Deflator (Texto Principal)
    selic_real_ano.def = ((1 + selic_acumulada_ano/100) / (1 + deflator_ano/100) - 1) * 100,
    pib_real_ano.def   = ((1 + cresc_pib_nominal_ano/100) / (1 + deflator_ano/100) - 1) * 100,
    diff_r_g.def       = selic_real_ano.def - pib_real_ano.def,
    
    # Cenário IPCA (Anexo)
    selic_real_ano.ipca = ((1 + selic_acumulada_ano/100) / (1 + ipca_acumulado_ano/100) - 1) * 100,
    pib_real_ano.ipca   = ((1 + cresc_pib_nominal_ano/100) / (1 + ipca_acumulado_ano/100) - 1) * 100,
    diff_r_g.ipca       = selic_real_ano.ipca - pib_real_ano.ipca
  )

# ==============================================================================
# 0. PADRONIZAÇÃO ABNT (TEMA E ESCALA X)
# ==============================================================================
tema_abnt <- function(fonte = "sans") {
  theme_classic(base_size = 22, base_family = fonte) +
    theme(
      axis.line          = element_line(color = "black", size = 0.5),
      axis.text          = element_text(color = "black", size = 20, face = "plain"),
      axis.title         = element_text(color = "black", size = 22, face = "bold"),
      axis.title.y.right = element_text(margin = margin(l = 10), face = "bold"),
      panel.background   = element_rect(fill = "white", color = NA),
      plot.background    = element_rect(fill = "white", color = NA),
      panel.grid.major.y = element_line(color = "gray90", linetype = "dashed"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      legend.position    = "bottom",
      legend.box         = "horizontal",
      legend.title       = element_text(color = "black", face = "bold", size = 20),
      legend.text        = element_text(color = "black", face = "plain", size = 20),
      legend.background  = element_rect(fill = "white", color = NA),
      legend.key         = element_rect(fill = "white", color = NA)
    )
}

# Escala X padronizada para todos os gráficos mensais (rótulos centralizados no ano)
escala_x_abnt <- scale_x_date(
  breaks      = as.Date(paste0(2011:2025, "-07-01")),
  date_labels = "%Y",
  limits      = as.Date(c("2011-01-01", "2025-12-31")),
  expand      = expansion(mult = c(0.01, 0.01))
)

# Fator global para o eixo secundário nos gráficos 1, 2 e 3
fator <- 5

# ==============================================================================
# Gráfico 1 - Decomposição: cenário nominal
# ==============================================================================
grafico_barras_nom <- tabela_anual %>%
  select(ano, primario_ano, juros_nom_ano, efeito_pib.nom_ano, aj_estatistico_ano) %>%
  pivot_longer(cols = -ano, names_to = "componente", values_to = "valor") %>%
  mutate(
    componente = factor(
      componente,
      levels = c("juros_nom_ano", "primario_ano", "aj_estatistico_ano", "efeito_pib.nom_ano"),
      labels = c("Juros Nominais", "Resultado Primário", "Ajuste Estatístico", "Efeito PIB Nominal")
    )
  )

gráfico.1 <- ggplot(grafico_barras_nom, aes(x = ano, y = valor, fill = componente)) +
  geom_bar(stat = "identity") +
  geom_line(data = tabela_anual,
            aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
            size = 1.2, inherit.aes = FALSE) +
  geom_point(data = tabela_anual,
             aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
             size = 2, inherit.aes = FALSE) +
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  scale_y_continuous(
    limits   = c(-15, 20),
    breaks   = seq(-15, 20, by = 5),
    sec.axis = sec_axis(trans = ~ . * fator,
                        name = "Estoque da DBGG (% do PIB)",
                        breaks = seq(-100, 100, by = 25))
  ) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)", fill = "Componentes:", color = "") +
  scale_fill_manual(values = c("Juros Nominais" = "#d73027",
                               "Resultado Primário" = "#fc8d59",
                               "Ajuste Estatístico" = "#e0f3f8",
                               "Efeito PIB Nominal" = "#4575b4")) +
  scale_color_manual(values = c("Estoque da DBGG" = "black")) +
  tema_abnt()

# ==============================================================================
# Gráfico 1.1 - Decomposição: cenário nominal + Inflação
# ==============================================================================
fator_inf <- 1

grafico_decomp_inflacao <- ggplot(grafico_barras_nom, aes(x = ano, y = valor, fill = componente)) +
  geom_bar(stat = "identity") +
  geom_line(data = tabela_anual,
            aes(x = ano, y = deflator_ano / fator_inf, group = 1, color = "Deflator Anual (%)"),
            size = 1.3, inherit.aes = FALSE) +
  geom_point(data = tabela_anual,
             aes(x = ano, y = deflator_ano / fator_inf, group = 1, color = "Deflator Anual (%)"),
             size = 2.5, inherit.aes = FALSE) +
  geom_line(data = tabela_anual,
            aes(x = ano, y = ipca_acumulado_ano / fator_inf, group = 1, color = "IPCA Anual (%)"),
            size = 1.3, linetype = "dashed", inherit.aes = FALSE) +
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  scale_y_continuous(
    limits   = c(-15, 20),
    breaks   = seq(-15, 20, by = 5),
    sec.axis = sec_axis(trans = ~ . * fator_inf,
                        name = "Inflação Anual (%)",
                        breaks = seq(-15, 20, by = 5))
  ) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)", fill = "Componentes:", color = "Inflação:") +
  scale_fill_manual(values = c("Juros Nominais" = "#d73027",
                               "Resultado Primário" = "#fc8d59",
                               "Ajuste Estatístico" = "#e0f3f8",
                               "Efeito PIB Nominal" = "#4575b4")) +
  scale_color_manual(values = c("Deflator Anual (%)" = "black",
                                "IPCA Anual (%)" = "gray40")) +
  guides(
    color = guide_legend(
      override.aes = list(
        linetype = c("solid", "dashed"),
        shape    = c(16, NA)
      )
    )
  ) +
  tema_abnt() +
  theme(
    legend.box       = "vertical",
    legend.spacing.y = unit(0.1, "cm"),
    legend.margin    = margin(t = 2, b = 2)
  )

# ==============================================================================
# Gráfico 2 - Decomposição: cenário real deflator
# ==============================================================================
grafico_barras_def <- tabela_anual %>%
  select(ano, primario_ano,
         juros_reais_ano.def, correcao_monetaria_ano.def,
         efeito_pib.real_ano.def, efeito_inflacao_pib_ano.def,
         aj_estatistico_ano.def) %>%
  pivot_longer(cols = -ano, names_to = "componente", values_to = "valor") %>%
  mutate(
    componente = factor(
      componente,
      levels = c("juros_reais_ano.def", "correcao_monetaria_ano.def",
                 "primario_ano", "aj_estatistico_ano.def",
                 "efeito_inflacao_pib_ano.def", "efeito_pib.real_ano.def"),
      labels = c("Juros Reais", "Correção Monetária",
                 "Resultado Primário", "Ajuste Estatístico",
                 "Efeito Inflação", "Efeito PIB Real")
    )
  )

gráfico.2.def <- ggplot(grafico_barras_def, aes(x = ano, y = valor, fill = componente)) +
  geom_bar(stat = "identity") +
  geom_line(data = tabela_anual,
            aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
            size = 1.2, inherit.aes = FALSE) +
  geom_point(data = tabela_anual,
             aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
             size = 2, inherit.aes = FALSE) +
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  scale_y_continuous(
    limits   = c(-25, 25),
    breaks   = seq(-25, 25, by = 5),
    sec.axis = sec_axis(trans = ~ . * fator,
                        name = "Estoque da DBGG (% do PIB)",
                        breaks = seq(-100, 100, by = 25))
  ) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)", fill = "Componentes:", color = "") +
  scale_fill_manual(values = c("Juros Reais" = "#d73027",
                               "Correção Monetária" = "#f4a582",
                               "Resultado Primário" = "#fc8d59",
                               "Ajuste Estatístico" = "#e0f3f8",
                               "Efeito Inflação" = "#92c5de",
                               "Efeito PIB Real" = "#4575b4")) +
  scale_color_manual(values = c("Estoque da DBGG" = "black")) +
  tema_abnt()

# ==============================================================================
# Gráfico 3 - Decomposição: cenário real IPCA
# ==============================================================================
grafico_barras_ipca <- tabela_anual %>%
  select(ano, primario_ano,
         juros_reais_ano.ipca, correcao_monetaria_ano.ipca,
         efeito_pib.real_ano.ipca, efeito_inflacao_pib_ano.ipca,
         aj_estatistico_ano.ipca) %>%
  pivot_longer(cols = -ano, names_to = "componente", values_to = "valor") %>%
  mutate(
    componente = factor(
      componente,
      levels = c("juros_reais_ano.ipca", "correcao_monetaria_ano.ipca",
                 "primario_ano", "aj_estatistico_ano.ipca",
                 "efeito_inflacao_pib_ano.ipca", "efeito_pib.real_ano.ipca"),
      labels = c("Juros Reais", "Correção Monetária",
                 "Resultado Primário", "Ajuste Estatístico",
                 "Efeito Inflação", "Efeito PIB Real")
    )
  )

gráfico.3.ipca <- ggplot(grafico_barras_ipca, aes(x = ano, y = valor, fill = componente)) +
  geom_bar(stat = "identity") +
  geom_line(data = tabela_anual,
            aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
            size = 1.2, inherit.aes = FALSE) +
  geom_point(data = tabela_anual,
             aes(x = ano, y = dbgg_dezembro / fator, group = 1, color = "Estoque da DBGG"),
             size = 2, inherit.aes = FALSE) +
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  scale_y_continuous(
    limits   = c(-20, 25),
    breaks   = seq(-20, 25, by = 5),
    sec.axis = sec_axis(trans = ~ . * fator,
                        name = "Estoque da DBGG (% do PIB)",
                        breaks = seq(-100, 100, by = 25))
  ) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)", fill = "Componentes:", color = "") +
  scale_fill_manual(values = c("Juros Reais" = "#d73027",
                               "Correção Monetária" = "#f4a582",
                               "Resultado Primário" = "#fc8d59",
                               "Ajuste Estatístico" = "#e0f3f8",
                               "Efeito Inflação" = "#92c5de",
                               "Efeito PIB Real" = "#4575b4")) +
  scale_color_manual(values = c("Estoque da DBGG" = "black")) +
  tema_abnt()

# ==============================================================================
# Gráfico 4 - Comparação entre os efeitos PIB nominal e real (IPCA vs. deflator)
# ==============================================================================
grafico_linhas_pib <- tabela_anual %>%
  select(ano, efeito_pib.nom_ano, efeito_pib.real_ano.ipca, efeito_pib.real_ano.def) %>%
  pivot_longer(cols = -ano, names_to = "Metodologia", values_to = "valor") %>%
  mutate(
    Metodologia = factor(
      Metodologia,
      levels = c("efeito_pib.nom_ano", "efeito_pib.real_ano.ipca", "efeito_pib.real_ano.def"),
      labels = c("Nominal", "Real (IPCA)", "Real (Deflator)")
    )
  )

gráfico.4.pib <- ggplot(grafico_linhas_pib,
                        aes(x = ano, y = valor, color = Metodologia,
                            linetype = Metodologia, group = Metodologia)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.5) +
  geom_line(size = 1.1) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c("Nominal" = "#4575b4",
                                "Real (IPCA)" = "#fc8d59",
                                "Real (Deflator)" = "#d73027")) +
  scale_linetype_manual(values = c("Nominal" = "solid",
                                   "Real (IPCA)" = "dashed",
                                   "Real (Deflator)" = "solid")) +
  scale_y_continuous(breaks = seq(-15, 5, by = 5)) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)",
       color = "Metodologia:", linetype = "Metodologia:") +
  tema_abnt()

# ==============================================================================
# Gráfico 4.1 - Comparação entre os efeitos Juros nominal e real (IPCA vs. deflator)
# ==============================================================================
df_comp_juros <- tabela_anual %>%
  select(ano,
         `Nominal` = juros_nom_ano,
         `Real (IPCA)` = juros_reais_ano.ipca,
         `Real (Deflator)` = juros_reais_ano.def) %>%
  pivot_longer(cols = -ano, names_to = "metodologia", values_to = "valor") %>%
  mutate(metodologia = factor(metodologia,
                              levels = c("Nominal", "Real (IPCA)", "Real (Deflator)")))

grafico_4.1_juros <- ggplot(df_comp_juros,
                            aes(x = ano, y = valor, color = metodologia,
                                linetype = metodologia, group = metodologia)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.5) +
  geom_line(size = 1.1) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c("Nominal" = "#4575b4",
                                "Real (IPCA)" = "#fc8d59",
                                "Real (Deflator)" = "#d73027")) +
  scale_linetype_manual(values = c("Nominal" = "solid",
                                   "Real (IPCA)" = "dashed",
                                   "Real (Deflator)" = "solid")) +
  scale_y_continuous(breaks = seq(-5, 15, by = 5)) +
  labs(x = "Ano", y = "Variação (p.p. do PIB)",
       color = "Metodologia:", linetype = "Metodologia:") +
  tema_abnt()

# ==============================================================================
# Gráfico 5 - Avaliando tendências da DBGG
# ==============================================================================
dados_tendencia <- decomposicao %>%
  mutate(
    periodo_tendencia = case_when(
      year(ref.date) >= 2011 & year(ref.date) <= 2019 ~ "Tendência Pré-Choque (2011-2019)",
      year(ref.date) >= 2022 & year(ref.date) <= 2025 ~ "Tendência Pós-Choque (2022-2025)",
      TRUE ~ NA_character_
    )
  )

grafico.5.tend <- ggplot(dados_tendencia, aes(x = ref.date, y = dbgg)) +
  geom_line(color = "gray40", size = 1) +
  geom_smooth(data = filter(dados_tendencia, !is.na(periodo_tendencia)),
              aes(color = periodo_tendencia),
              method = "lm", se = FALSE, size = 1.2, linetype = "dashed") +
  scale_color_manual(values = c("Tendência Pré-Choque (2011-2019)" = "#d73027",
                                "Tendência Pós-Choque (2022-2025)" = "#4575b4")) +
  escala_x_abnt +
  scale_y_continuous(limits = c(45, 90), breaks = seq(45, 90, by = 5)) +
  labs(x = "Ano", y = "DBGG (% do PIB)", color = "Períodos de Referência:") +
  tema_abnt()

# ==============================================================================
# Gráfico 6 - Trajetória da DBGG vs. Política Monetária (Taxa Selic)
# ==============================================================================
fator_selic <- 3
base_selic  <- 45

grafico.6.selic <- ggplot(decomposicao, aes(x = ref.date)) +
  geom_line(aes(y = dbgg, color = "DBGG (% do PIB)"), size = 1.2) +
  geom_line(aes(y = (selic_anualizada * fator_selic) + base_selic,
                color = "Taxa Selic Anualizada (%)"), size = 1.2) +
  geom_line(aes(y = (selic_acum_12m * fator_selic) + base_selic,
                color = "Taxa Selic Acum. 12 meses (%)"),
            size = 1.2, linetype = "dashed") +
  escala_x_abnt +
  scale_y_continuous(
    limits   = c(45, 95),
    breaks   = seq(45, 95, by = 5),
    name     = "DBGG (% do PIB)",
    sec.axis = sec_axis(~ (. - base_selic) / fator_selic,
                        name = "Taxa Selic (%)",
                        breaks = seq(0, 16, by = 2))
  ) +
  labs(x = "Ano", color = "Indicadores:") +
  scale_color_manual(values = c("DBGG (% do PIB)" = "#4575b4",
                                "Taxa Selic Anualizada (%)" = "gray0",
                                "Taxa Selic Acum. 12 meses (%)" = "gray50")) +
  tema_abnt()

# ==============================================================================
# Gráfico 7 - Trajetória da DBGG vs. Política Fiscal (Resultado Primário)
# ==============================================================================
fator_primario <- 2
base_primario  <- 60

grafico.7.primario <- ggplot() +
  geom_rect(data = tabela_anual,
            aes(xmin = as.Date(paste0(ano, "-03-01")),
                xmax = as.Date(paste0(ano, "-10-01")),
                ymin = base_primario,
                ymax = (primario_ano * fator_primario) + base_primario,
                fill = ifelse(primario_ano > 0, "Déficit", "Superávit")),
            alpha = 0.6) +
  geom_line(data = decomposicao,
            aes(x = ref.date, y = dbgg, color = "DBGG (% do PIB)"), size = 1.2) +
  geom_hline(yintercept = base_primario, linetype = "dashed", color = "gray0", size = 0.8) +
  escala_x_abnt +
  scale_y_continuous(
    limits   = c(45, 90),
    breaks   = seq(45, 90, by = 5),
    name     = "DBGG (% do PIB)",
    sec.axis = sec_axis(~ (. - base_primario) / fator_primario,
                        name = "Resultado Primário (% do PIB)",
                        breaks = seq(-10, 15, by = 2))
  ) +
  scale_fill_manual(values = c("Superávit" = "#1a9850", "Déficit" = "#d73027")) +
  scale_color_manual(values = c("DBGG (% do PIB)" = "#4575b4")) +
  labs(x = "Ano", fill = "Resultado Fiscal:", color = "Estoque:") +
  tema_abnt()

# ==============================================================================
# Gráfico 8 - Trajetória da DBGG vs. Crescimento do PIB Nominal (Acum. 12m)
# ==============================================================================
fator_pib <- 2.5
base_pib  <- 45

grafico.8.pib <- ggplot(decomposicao, aes(x = ref.date)) +
  geom_line(aes(y = dbgg, color = "DBGG (% do PIB)"), size = 1.2) +
  geom_line(aes(y = (var_pib_12m * fator_pib) + base_pib,
                color = "Crescimento do PIB Nominal (Acum. 12m, %)"),
            size = 1.2, linetype = "dashed") +
  escala_x_abnt +
  scale_y_continuous(
    limits   = c(45, 95),
    breaks   = seq(45, 95, by = 5),
    name     = "DBGG (% do PIB)",
    sec.axis = sec_axis(~ (. - base_pib) / fator_pib,
                        name = "Crescimento do PIB Nominal (%)",
                        breaks = seq(0, 20, by = 2))
  ) +
  scale_color_manual(values = c(
    "DBGG (% do PIB)" = "#4575b4",
    "Crescimento do PIB Nominal (Acum. 12m, %)" = "gray20"
  )) +
  labs(x = "Ano", color = "Indicadores:") +
  tema_abnt()

# ==============================================================================
# Gráfico 9 - Correlação: Estoque da dívida x Juros reais (Deflator)
# ==============================================================================
grafico.9.corr <- ggplot(tabela_anual, aes(x = dbgg_dezembro, y = juros_reais_ano.def)) +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.5) +
  # Reta 1: amostra completa (mais suave, pontilhada)
  geom_smooth(
    aes(linetype = "Amostra completa"),
    method = "lm", color = "gray65", se = FALSE, linewidth = 1
  ) +
  # Reta 2: excluindo 2020 e 2021 (mais nítida, tracejada)
  geom_smooth(
    data = subset(tabela_anual, !(ano %in% c(2020, 2021))),
    aes(linetype = "Sem pandemia (2020–2021)"),
    method = "lm", color = "gray15", se = FALSE, linewidth = 1
  ) +
  # Pontos diferenciando os anos da pandemia
  geom_point(
    aes(color = ifelse(ano %in% c(2020, 2021), "Pandemia (2020–2021)", "Demais anos")),
    size = 4
  ) +
  geom_text(
    aes(
      label = ano,
      hjust = ifelse(ano == 2019, 0.85, ifelse(ano == 2018, 0.15, 0.5))
    ),
    vjust = -1.2, size = 5, fontface = "bold", color = "gray15"
  ) +
  scale_color_manual(
    name = "Período:",
    values = c("Demais anos" = "#d73027", "Pandemia (2020–2021)" = "gray65")
  ) +
  scale_linetype_manual(
    name = "Tendência linear:",
    values = c("Amostra completa" = "dashed", "Sem pandemia (2020–2021)" = "dashed")
  ) +
  scale_y_continuous(limits = c(-8, 8), breaks = seq(-8, 8, by = 2)) +
  scale_x_continuous(limits = c(50, 90), breaks = seq(50, 90, by = 10)) +
  labs(
    x = "Estoque da DBGG (% do PIB)",
    y = "Juros Reais - Deflator (p.p. do PIB)"
  ) +
  tema_abnt() +
  theme(
    legend.position   = "bottom",
    legend.box        = "vertical",
    legend.box.just   = "center",
    legend.spacing.y  = unit(0.15, "cm"),
    legend.key.width  = unit(1.2, "cm") # mostra o tracejado direito na legenda
  )

# ==============================================================================
# Gráfico 10 - Correlação: Estoque da dívida x Juros reais (IPCA)
# ==============================================================================
grafico.10.corr <- ggplot(tabela_anual, aes(x = dbgg_dezembro, y = juros_reais_ano.ipca)) +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.5) +
  geom_smooth(
    aes(linetype = "Amostra completa"),
    method = "lm", color = "gray65", se = FALSE, linewidth = 1
  ) +
  geom_smooth(
    data = subset(tabela_anual, !(ano %in% c(2020, 2021))),
    aes(linetype = "Sem pandemia (2020–2021)"),
    method = "lm", color = "gray15", se = FALSE, linewidth = 1
  ) +
  geom_point(
    aes(color = ifelse(ano %in% c(2020, 2021), "Pandemia (2020–2021)", "Demais anos")),
    size = 4
  ) +
  geom_text(
    aes(
      label = ano,
      hjust = ifelse(ano == 2019, 0.85, ifelse(ano == 2018, 0.15, 0.5))
    ),
    vjust = -1.2, size = 5, fontface = "bold", color = "gray15"
  ) +
  scale_color_manual(
    name = "Período:",
    values = c("Demais anos" = "#d73027", "Pandemia (2020–2021)" = "gray65")
  ) +
  scale_linetype_manual(
    name = "Tendência linear:",
    values = c("Amostra completa" = "dashed", "Sem pandemia (2020–2021)" = "dashed")
  ) +
  scale_y_continuous(limits = c(-6, 8), breaks = seq(-6, 8, by = 2)) +
  scale_x_continuous(limits = c(50, 90), breaks = seq(50, 90, by = 10)) +
  labs(
    x = "Estoque da DBGG (% do PIB)",
    y = "Juros Reais - IPCA (p.p. do PIB)"
  ) +
  tema_abnt() +
  theme(
    legend.position   = "bottom",
    legend.box        = "vertical",
    legend.box.just   = "center",
    legend.spacing.y  = unit(0.15, "cm"),
    legend.key.width  = unit(1.2, "cm") # mostra o tracejado direito na legenda
  )

# ==============================================================================
# Gráfico 11 - Trajetória da DBGG vs. Diferencial Juros-PIB (Deflator Implícito)
# ==============================================================================
fator_diff <- 1.5
base_diff  <- 65

grafico.11.diff.def <- ggplot() +
  geom_rect(data = tabela_anual,
            aes(xmin = as.Date(paste0(ano, "-03-01")),
                xmax = as.Date(paste0(ano, "-10-01")),
                ymin = base_diff,
                ymax = (diff_r_g.def * fator_diff) + base_diff,
                fill = ifelse(diff_r_g.def > 0, "r > gyr (β > 1)", "r < gyr (β < 1)")),
            alpha = 0.65) +
  geom_line(data = decomposicao,
            aes(x = ref.date, y = dbgg, color = "DBGG (% do PIB)"), size = 1.2) +
  geom_hline(yintercept = base_diff, linetype = "dashed", color = "gray0", size = 0.8) +
  escala_x_abnt +
  scale_y_continuous(
    limits   = c(45, 95),
    breaks   = seq(45, 95, by = 5),
    name     = "DBGG (% do PIB)",
    sec.axis = sec_axis(~ (. - base_diff) / fator_diff,
                        name = "Diferencial r - gyr (p.p.)",
                        breaks = seq(-15, 20, by = 5))
  ) +
  scale_fill_manual(values = c("r < gyr (β < 1)" = "#1a9850",
                               "r > gyr (β > 1)" = "#d73027")) +
  scale_color_manual(values = c("DBGG (% do PIB)" = "#4575b4")) +
  labs(x = "Ano", fill = "Regime:", color = "Estoque:") +
  tema_abnt()

# ==============================================================================
# Gráfico 12 - Trajetória da DBGG vs. Diferencial Juros-PIB (IPCA - Anexo)
# ==============================================================================
grafico.12.diff.ipca <- ggplot() +
  geom_rect(data = tabela_anual,
            aes(xmin = as.Date(paste0(ano, "-03-01")),
                xmax = as.Date(paste0(ano, "-10-01")),
                ymin = base_diff,
                ymax = (diff_r_g.ipca * fator_diff) + base_diff,
                fill = ifelse(diff_r_g.ipca > 0, "r > gyr (β > 1)", "r < gyr (β < 1)")),
            alpha = 0.65) +
  geom_line(data = decomposicao,
            aes(x = ref.date, y = dbgg, color = "DBGG (% do PIB)"), size = 1.2) +
  geom_hline(yintercept = base_diff, linetype = "dashed", color = "gray0", size = 0.8) +
  escala_x_abnt +
  scale_y_continuous(
    limits   = c(45, 95),
    breaks   = seq(45, 95, by = 5),
    name     = "DBGG (% do PIB)",
    sec.axis = sec_axis(~ (. - base_diff) / fator_diff,
                        name = "Diferencial r - gyr (p.p.)",
                        breaks = seq(-15, 20, by = 5))
  ) +
  scale_fill_manual(values = c("r < gyr (β < 1)" = "#1a9850",
                               "r > gyr (β > 1)" = "#d73027")) +
  scale_color_manual(values = c("DBGG (% do PIB)" = "#4575b4")) +
  labs(x = "Ano", fill = "Regime:", color = "Estoque:") +
  tema_abnt()

# ==============================================================================
# Gráfico 13 – Deflator Implícito do PIB vs. IPCA e spread (2011–2025)
# ==============================================================================

# 1. Preparação a partir de tabela_anual (já existente no script)
dados_g13 <- tabela_anual %>%
  mutate(
    ano          = as.numeric(as.character(ano)),
    spread       = deflator_ano - ipca_acumulado_ano,
    sinal_spread = factor(
      ifelse(spread >= 0, "Deflator > IPCA", "Deflator < IPCA"),
      levels = c("Deflator > IPCA", "Deflator < IPCA")
    )
  )

# Formato longo apenas para as duas séries de linha
linhas_g13 <- dados_g13 %>%
  select(ano, deflator_ano, ipca_acumulado_ano) %>%
  tidyr::pivot_longer(
    cols      = c(deflator_ano, ipca_acumulado_ano),
    names_to  = "indice",
    values_to = "valor"
  ) %>%
  mutate(
    indice = factor(
      ifelse(
        indice == "deflator_ano",
        "Deflator Implícito (% a.a.)",
        "IPCA (% a.a.)"
      ),
      levels = c("Deflator Implícito (% a.a.)", "IPCA (% a.a.)")
    )
  )

# Limites dinâmicos do eixo Y (múltiplos de 2)
lim_inf <- floor(min(c(0, dados_g13$spread, linhas_g13$valor), na.rm = TRUE) / 2) * 2
lim_sup <- ceiling(max(c(dados_g13$spread, linhas_g13$valor), na.rm = TRUE) / 2) * 2

# 2. Construção do Gráfico 13
grafico_13 <- ggplot() +
  # Barras discretas do spread (Deflator - IPCA) em p.p.
  geom_col(
    data  = dados_g13,
    aes(x = ano, y = spread, fill = sinal_spread),
    width = 0.58,
    alpha = 0.55
  ) +
  # Linha de referência no zero
  geom_hline(
    yintercept = 0,
    linetype   = "dashed",
    color      = "black",
    linewidth  = 0.5
  ) +
  # Linhas e pontos das duas taxas de inflação
  geom_line(
    data      = linhas_g13,
    aes(x = ano, y = valor, color = indice, group = indice),
    linewidth = 1.05
  ) +
  geom_point(
    data = linhas_g13,
    aes(x = ano, y = valor, color = indice),
    size = 2.1
  ) +
  # Cores alinhadas à paleta do script
  scale_color_manual(
    name   = "Índice:",
    values = c(
      "Deflator Implícito (% a.a.)" = "#4575b4",
      "IPCA (% a.a.)"               = "#d97706"
    )
  ) +
  scale_fill_manual(
    name   = "Spread (p.p.):",
    values = c(
      "Deflator > IPCA" = "#58b075",
      "Deflator < IPCA" = "#e06c65"
    )
  ) +
  scale_x_continuous(
    breaks = 2011:2025,
    expand = expansion(add = c(0.55, 0.55))
  ) +
  scale_y_continuous(
    limits = c(lim_inf, lim_sup),
    breaks = seq(lim_inf, lim_sup, by = 2),
    labels = scales::label_number(decimal.mark = ",", big.mark = ".")
  ) +
  guides(
    color = guide_legend(order = 1),
    fill  = guide_legend(order = 2)
  ) +
  labs(
    x = "Ano",
    y = "Taxa anual (%) / Spread (p.p.)"
  ) +
  tema_abnt() +
  theme(
    legend.position = "bottom",
    legend.box      = "horizontal"
  )

print(grafico_13)


### Renderizando em HTML ----

render(
  input = "C:/Users/joao.franklin/Documents/Decomposicao_DBGG_V2.Rmd",
  output_file = "Decomposicao_DBGG_Completa.Tabela.html",
  output_dir = "C:/Users/joao.franklin/Documents",
  output_format = html_document(toc = FALSE,
                                toc_float = FALSE,
                                toc_depth = 4,
                                collapsed = FALSE,
                                smooth_scroll = FALSE,
                                number_sections = FALSE
  ),
)



### Criar arquivos em Excel para as tabelas ----


# 1. Tabelas de Frequência Mensal
df_nominal_mes <- decomposicao %>% 
  select("Data" = ref.date, 
         "Variação da Dívida" = var_divida, 
         "Efeito Primário" = primario_perc, 
         "Efeito Juros" = juros_nom, 
         "Efeito PIB" = efeito_pib.nom, 
         "Resíduo Estatístico" = aj_estatistico, 
         "DBGG" = dbgg)

df_ipca_mes <- decomposicao %>% 
  select("Data" = ref.date, 
         "Variação da Dívida" = var_divida, 
         "Efeito Primário" = primario_perc, 
         "Efeito Juros" = juros_reais.ipca, 
         "Efeito PIB" = efeito_pib.real.ipca, 
         "Correção Monetária" = correcao_monetaria.ipca, 
         "Efeito Inflação" = efeito_inflacao_pib.ipca, 
         "Resíduo Estatístico" = aj_estatistico_ipca, 
         "DBGG" = dbgg)

df_deflator_mes <- decomposicao %>% 
  select("Data" = ref.date, 
         "Variação da Dívida" = var_divida, 
         "Efeito Primário" = primario_perc, 
         "Efeito Juros" = juros_reais.def, 
         "Efeito PIB" = efeito_pib.real.def, 
         "Correção Monetária" = correcao_monetaria.def, 
         "Efeito Inflação" = efeito_inflacao_pib.def, 
         "Resíduo Estatístico" = aj_estatistico_def, 
         "DBGG" = dbgg)

# 2. Tabelas de Frequência Anual
df_nominal_ano <- tabela_anual %>% 
  select("Ano" = ano, 
         "Variação da Dívida" = var_divida_ano, 
         "Efeito Primário" = primario_ano, 
         "Efeito Juros" = juros_nom_ano, 
         "Efeito PIB" = efeito_pib.nom_ano, 
         "Resíduo Estatístico" = aj_estatistico_ano, 
         "DBGG (Dezembro)" = dbgg_dezembro)

df_ipca_ano <- tabela_anual %>% 
  select("Ano" = ano, 
         "Variação da Dívida" = var_divida_ano, 
         "Efeito Primário" = primario_ano, 
         "Efeito Juros" = juros_reais_ano.ipca, 
         "Efeito PIB" = efeito_pib.real_ano.ipca, 
         "Correção Monetária" = correcao_monetaria_ano.ipca, 
         "Efeito Inflação" = efeito_inflacao_pib_ano.ipca, 
         "Resíduo Estatístico" = aj_estatistico_ano.ipca, 
         "DBGG (Dezembro)" = dbgg_dezembro)

df_deflator_ano <- tabela_anual %>% 
  select("Ano" = ano, 
         "Variação da Dívida" = var_divida_ano, 
         "Efeito Primário" = primario_ano, 
         "Efeito Juros" = juros_reais_ano.def, 
         "Efeito PIB" = efeito_pib.real_ano.def, 
         "Correção Monetária" = correcao_monetaria_ano.def, 
         "Efeito Inflação" = efeito_inflacao_pib_ano.def, 
         "Resíduo Estatístico" = aj_estatistico_ano.def, 
         "DBGG (Dezembro)" = dbgg_dezembro)


#Exportar as tabelas criadas

exportar_tabelas_tcc <- function(df_nominal_mes, df_nominal_ano, 
                                 df_ipca_mes, df_ipca_ano, 
                                 df_deflator_mes, df_deflator_ano, 
                                 nome_arquivo = "C:/Users/joao.franklin/Documents/Tabelas_Resultados_TCC.xlsx") {
  
  # A função list() cria a estrutura onde o texto entre aspas será o nome da aba
  lista_abas <- list(
    "Nominal_Mensal"   = df_nominal_mes,
    "Nominal_Anual"    = df_nominal_ano,
    "Real_IPCA_Mensal" = df_ipca_mes,
    "Real_IPCA_Anual"  = df_ipca_ano,
    "Real_Deflator_Mes"= df_deflator_mes,
    "Real_Deflator_Ano"= df_deflator_ano
  )
  
  # A função write_xlsx gera o arquivo com todas as abas de uma só vez
  write_xlsx(lista_abas, path = nome_arquivo)
  
  message("Sucesso! Arquivo '", nome_arquivo, "' gerado com 6 abas.")
}

# Executa a função que gera o arquivo Excel
exportar_tabelas_tcc(df_nominal_mes, df_nominal_ano, df_ipca_mes, df_ipca_ano, df_deflator_mes, df_deflator_ano)








