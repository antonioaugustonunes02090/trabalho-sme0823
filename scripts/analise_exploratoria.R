# ==============================================================================
# SME0823 - Analise Exploratoria Elaborada (HIV Brasil 2024)
# ==============================================================================
library(tidyverse)
library(scales)
library(patchwork)
library(spdep)
library(MASS)      # glm.nb para IRRs brutos bivariados

dir.create("output_final", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 0. Carregamento e Preparacao (mesma amostra analitica N = 5.563)
# ------------------------------------------------------------------------------
df_raw <- readRDS("data/processed/full_df.rds")

df_eda <- df_raw %>%
  mutate(
    # Extrai macrorregiao pelo 1o digito do codigo IBGE (1=N, 2=NE, 3=SE, 4=S, 5=CO)
    macro_regiao = factor(
      substr(as.character(code_ibge), 1, 1),
      levels = c("1", "2", "3", "4", "5"),
      labels = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
    ),
    rgint        = factor(rgint),
    is_regcap    = as.integer(as.character(is_regcap)),
    has_cta_sae  = as.integer(as.character(has_cta_sae)),
    has_udm_2023 = as.integer(as.character(has_udm_2023)),
    log_pop      = log(pop_total),
    rate_100k    = (new_cases_2024 / pop_total) * 1e5,
    is_zero      = (new_cases_2024 == 0),
    pop_class    = cut(
      pop_total,
      breaks = c(0, 5000, 10000, 20000, 50000, 100000, Inf),
      labels = c("< 5 mil", "5--10 mil", "10--20 mil",
                 "20--50 mil", "50--100 mil", "> 100 mil"),
      right = FALSE
    )
  ) %>%
  drop_na(
    new_cases_2024, pop_total, lit_ratio, cadun_ratio, avg_years_study,
    is_regcap, has_cta_sae, rgint
  )

cat("=== VERIFICACAO DA AMOSTRA ===\n")
cat("N municipios:", nrow(df_eda), "| N rgint:", n_distinct(df_eda$rgint), "\n")

# ------------------------------------------------------------------------------
# 1. Estatisticas Globais da Resposta, Superdispersao e Zeros
# ------------------------------------------------------------------------------
y <- df_eda$new_cases_2024
total_cases  <- sum(y)
n_zeros      <- sum(y == 0)
pct_zeros    <- mean(y == 0) * 100
mean_y       <- mean(y)
var_y        <- var(y)
vmr_y        <- var_y / mean_y
# Zeros esperados sob Poisson homogenea com mesma media
exp_zeros_pois <- exp(-mean_y) * 100
# Taxa nacional agregada por 100 mil hab.
taxa_brasil_100k <- (sum(y) / sum(df_eda$pop_total)) * 1e5
# Concentracao nos municipios mais populosos / capitais regionais
pct_cases_100k   <- sum(y[df_eda$pop_total >= 100000]) / total_cases * 100
pct_mun_100k     <- mean(df_eda$pop_total >= 100000) * 100
n_regcap         <- sum(df_eda$is_regcap == 1)
pct_regcap       <- mean(df_eda$is_regcap == 1) * 100
pct_cases_regcap <- sum(y[df_eda$is_regcap == 1]) / total_cases * 100

cat("\n=== RESUMO GLOBAL DA VARIAVEL RESPOSTA ===\n")
tibble(
  metrica = c(
    "Total de casos 2024", "Municipios com 0 casos", "% de zeros observados",
    "% zeros esperados (Poisson homogenea)", "Media", "Variancia",
    "Razao Variancia/Media (VMR)", "Taxa agregada Brasil (/100k)",
    "% municipios >100k hab", "% casos em municipios >100k hab",
    "N capitais regionais (is_regcap=1)", "% capitais regionais",
    "% casos em capitais regionais"
  ),
  valor = c(
    total_cases, n_zeros, pct_zeros, exp_zeros_pois, mean_y, var_y, vmr_y,
    taxa_brasil_100k, pct_mun_100k, pct_cases_100k, n_regcap, pct_regcap,
    pct_cases_regcap
  )
) %>% print(n = Inf)

# ------------------------------------------------------------------------------
# 2. Estatísticas Descritivas das Covariáveis Contínuas
# ------------------------------------------------------------------------------

# Especificacao das variaveis (media/dp/mediana/iiq/min/max)
eda_spec <- tribble(
  ~var,                    
  "new_cases_2024",        
  "rate_100k",             
  "pop_total",             
  "lit_ratio",             
  "cadun_ratio",           
  "avg_years_study",       
  "ubs_per_10k",           
  "aps_teams_per_10k",     
  "hiv_tests_2023_per10k"
)

# Calcula estatisticas descritivas + auditoria de NAs
tab_eda <- pmap_dfr(eda_spec, function(var) {
  v <- df_eda[[var]]
  
  tibble(
    var        = var,
    n_validos  = sum(!is.na(v)),
    n_na       = sum(is.na(v)),
    media      = mean(v, na.rm = TRUE),
    dp         = sd(v, na.rm = TRUE),
    mediana    = median(v, na.rm = TRUE),
    iiq        = IQR(v, na.rm = TRUE),
    minimo     = min(v, na.rm = TRUE),
    maximo     = max(v, na.rm = TRUE)
  )
})

cat("\n=== CONFERENCIA NUMERICA E NAs ===\n")
tab_eda %>%
  dplyr::select(var, n_validos, n_na, media, dp, mediana, iiq, minimo, maximo) %>%
  print(n = Inf, width = Inf)

write_csv(
  tab_eda %>% dplyr::select(-rotulo_tex, -linha_tex),
  "output_final/tab_eda.csv"
)

# ------------------------------------------------------------------------------
# 2. Tabela Estratificada por Porte Populacional (Tabela 2 da EDA)
# ------------------------------------------------------------------------------
tab_porte <- df_eda %>%
  group_by(pop_class) %>%
  summarise(
    n_mun         = n(),
    pct_zeros     = mean(is_zero) * 100,
    media_casos   = mean(new_cases_2024),
    taxa_100k     = (sum(new_cases_2024) / sum(pop_total)) * 1e5,
    pct_cta       = mean(has_cta_sae) * 100,
    med_cadun     = median(cadun_ratio, na.rm = TRUE),
    med_ubs_10k   = median(ubs_per_10k, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n=== TABELA 2: ESTRATIFICACAO POR PORTE POPULACIONAL ===\n")
print(tab_porte, n = Inf)

# ------------------------------------------------------------------------------
# 3. Heterogeneidade Regional (Macrorregioes, RGINT e Moran's I Bruto)
# ------------------------------------------------------------------------------
tab_regiao <- df_eda %>%
  group_by(macro_regiao) %>%
  summarise(
    n_mun       = n(),
    n_rgint     = n_distinct(rgint),
    pct_zeros   = mean(is_zero) * 100,
    taxa_100k   = (sum(new_cases_2024) / sum(pop_total)) * 1e5,
    med_lit     = median(lit_ratio),
    med_cadun   = median(cadun_ratio),
    pct_cta     = mean(has_cta_sae) * 100,
    .groups = "drop"
  )

cat("\n=== RESUMO POR MACRORREGIAO ===\n")
print(tab_regiao)

tab_rgint <- df_eda %>%
  group_by(rgint, macro_regiao) %>%
  summarise(
    n_mun     = n(),
    casos     = sum(new_cases_2024),
    pop       = sum(pop_total),
    taxa_100k = (casos / pop) * 1e5,
    pct_zeros = mean(is_zero) * 100,
    .groups = "drop"
  ) %>%
  arrange(taxa_100k)

cat("\n=== DISPERSAO ENTRE AS 133 RGINT (taxa por 100 mil hab.) ===\n")
print(summary(tab_rgint$taxa_100k))
cat("IIQ entre rgint:", IQR(tab_rgint$taxa_100k), "\n")
cat("Top 5 rgint:\n"); print(tail(tab_rgint, 5))
cat("Bottom 5 rgint:\n"); print(head(tab_rgint, 5))

# Teste I de Moran bruto na taxa municipal log1p(rate_100k) (k = 8 vizinhos)
coords <- as.matrix(df_eda[, c("longitude", "latitude")])
lw_knn <- nb2listw(knn2nb(knearneigh(coords, k = 8)), style = "W") #calculo dos pesos para o coeficiente I de moran
moran_bruto <- moran.test(log1p(df_eda$rate_100k), lw_knn) #calculo do teste I de moran sob randomização

cat("\n=== MORAN'S I BRUTO EM log1p(rate_100k) ===\n")
print(moran_bruto)

# ------------------------------------------------------------------------------
# 4. Comparacao CTA/SAE vs Sem CTA/SAE e Capitais Regionais
# ------------------------------------------------------------------------------
cat("\n=== PERFIL POR PRESENCA DE CTA/SAE ===\n")
df_eda %>%
  group_by(has_cta_sae) %>%
  summarise(
    n_mun         = n(),
    pct_mun       = n_mun/length(df_eda$new_cases_2024),
    med_pop       = median(pop_total),
    pct_zeros     = mean(is_zero) * 100,
    taxa_100k     = (sum(new_cases_2024) / sum(pop_total)) * 1e5,
    med_tests23   = median(hiv_tests_2023_per10k, na.rm = TRUE),
    med_ubs_10k   = median(ubs_per_10k, na.rm = TRUE),
    .groups = "drop"
  ) %>% print()

cat("\n=== Tabela Cruzada: UDMs x Presença de CTA/SAEs")
table(df_eda$has_cta_sae,df_eda$has_udm_2023)
cor(log(df_eda$pop_total),log1p(df_eda$ubs_per_10k))

cat("\n=== PERFIL POR CAPITAL REGIONAL (is_regcap) ===\n")
df_eda %>%
  group_by(is_regcap) %>%
  summarise(
    n_mun     = n(),
    med_pop   = median(pop_total),
    pct_zeros = mean(is_zero) * 100,
    taxa_100k = (sum(new_cases_2024) / sum(pop_total)) * 1e5,
    pct_cta   = mean(has_cta_sae) * 100,
    .groups = "drop"
  ) %>% print()

# ------------------------------------------------------------------------------
# 5. Matriz de Correlacao e Paradoxo de Simpson (cadun_ratio)
# ------------------------------------------------------------------------------
cor_vars <- df_eda %>%
  transmute(
    `log(Pop)`       = log_pop,
    `Alfabetizacao`  = lit_ratio,
    `Anos Estudo`    = avg_years_study,
    `CadUnico`       = cadun_ratio,
    `Cap. Reg.`      = is_regcap,
    `CTA/SAE`        = has_cta_sae,
    `log(UBS/10k)`   = log1p(ubs_per_10k),
    `APS/10k`        = aps_teams_per_10k,
    `log(Testes 23)` = log1p(hiv_tests_2023_per10k)
  )

cor_mat <- cor(cor_vars, use = "pairwise.complete.obs")
cat("\n=== MATRIZ DE CORRELACAO DE PEARSON ===\n")
print(round(cor_mat, 3))

# Verifica IRR bruto vs. IRR ajustado apenas por porte/regiao (Paradoxo de Simpson)
m_cadun_bruto <- glm.nb(
  new_cases_2024 ~ offset(log_pop) + scale(cadun_ratio),
  data = df_eda
)
m_cadun_estrato <- glm.nb(
  new_cases_2024 ~ offset(log_pop) + scale(cadun_ratio) +
    log_pop + macro_regiao + scale(lit_ratio),
  data = df_eda
)

cat("\n=== PARADOXO DE SIMPSON EM cadun_ratio (IRR por +1 DP) ===\n")
cat("IRR Bruto (sem ajuste):         ",
    round(exp(coef(m_cadun_bruto)["scale(cadun_ratio)"]), 3), "\n")
cat("IRR Ajustado (pop+regiao+lit):  ",
    round(exp(coef(m_cadun_estrato)["scale(cadun_ratio)"]), 3), "\n")

# IRR de cadun_ratio dentro de cada macrorregiao (mostra inversao intra-regional)
cat("\n=== IRR DE cadun_ratio POR MACRORREGIAO (controlando apenas log_pop) ===\n")
df_eda %>%
  group_by(macro_regiao) %>%
  group_modify(~ {
    fit <- glm.nb(new_cases_2024 ~ offset(log_pop) + scale(cadun_ratio) + log_pop, data = .x)
    s   <- summary(fit)$coefficients["scale(cadun_ratio)", ]
    tibble(irr = exp(s["Estimate"]), p_val = s["Pr(>|z|)"])
  }) %>% print()

# ==============================================================================
# 6. GERACAO DAS FIGURAS DE ALTA RESOLUCAO (300 DPI)
# ==============================================================================
theme_relatorio <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 11),
    plot.subtitle    = element_text(size = 9.5, color = "grey30"),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

# --- FIGURA 1: Excesso de Zeros e Escalamento Urbano por Porte Populacional ---
p1a <- ggplot(tab_porte, aes(x = pop_class, y = pct_zeros)) +
  geom_col(fill = "#2C5F8A", width = 0.72) +
  geom_text(
    aes(label = paste0(format(round(pct_zeros, 1), decimal.mark = ","), "%")),
    vjust = -0.4, size = 3.2, fontface = "bold"
  ) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(
    title = "(A) Proporcao de municipios com zero casos",
    subtitle = "Queda acentuada conforme o porte populacional",
    x = "Porte populacional do municipio",
    y = "Municipios com 0 casos (%)"
  ) +
  theme_relatorio +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# Calcula taxas agregadas por decis de populacao (ponderadas pela populacao)
df_bins <- df_eda %>%
  mutate(pop_decile = ntile(pop_total, 12)) %>%
  group_by(pop_decile) %>%
  summarise(
    pop_med   = median(pop_total),
    casos     = sum(new_cases_2024),
    pop_sum   = sum(pop_total),
    taxa_100k = (casos / pop_sum) * 1e5,
    # IC 95% aproximado de Poisson para a taxa agregada do bin
    se_taxa   = sqrt(casos) / pop_sum * 1e5,
    ic_low    = pmax(0, taxa_100k - 1.96 * se_taxa),
    ic_high   = taxa_100k + 1.96 * se_taxa,
    .groups   = "drop"
  )

p1b <- ggplot() +
  # Pontos individuais suaves ao fundo (mostram concentracao de CTA/SAE)
  geom_point(
    data = df_eda,
    aes(
      x = pop_total, y = rate_100k,
      color = factor(has_cta_sae, labels = c("Sem CTA/SAE", "Com CTA/SAE"))
    ),
    alpha = 0.16, size = 0.9
  ) +
  # Tendencia log-linear ponderada pela populacao (sem distorcao nas pontas)
  geom_smooth(
    data = df_eda,
    aes(x = pop_total, y = rate_100k, weight = pop_total),
    method = "glm", method.args = list(family = quasipoisson(link = "log")),
    color = "#B2182B", fill = "#F4A582", linewidth = 0.9, alpha = 0.25
  ) +
  # Taxas agregadas por faixas de porte (12 quantis) com IC 95%
  geom_errorbar(
    data = df_bins,
    aes(x = pop_med, ymin = ic_low, ymax = ic_high),
    width = 0.08, color = "black", linewidth = 0.6
  ) +
  geom_point(
    data = df_bins,
    aes(x = pop_med, y = taxa_100k),
    color = "black", fill = "#B2182B", shape = 21, size = 2.6, stroke = 0.7
  ) +
  scale_x_log10(
    breaks = c(1e3, 1e4, 1e5, 1e6, 1e7),
    labels = c("1 mil", "10 mil", "100 mil", "1 mi", "10 mi")
  ) +
  coord_cartesian(ylim = c(0, 35)) +
  scale_color_manual(values = c("#8C969E", "#1B7837")) +
  labs(
    title = "(B) Taxa de notificacao vs. porte populacional",
    subtitle = "Pontos vermelhos = taxa agregada por quantil de porte (IC 95%)",
    x = "Populacao total (escala log10)",
    y = "Taxa de HIV (casos / 100 mil hab.)",
    color = NULL
  ) +
  theme_relatorio

fig1 <- p1a + p1b + plot_layout(widths = c(1, 1.15))
ggsave("output_final/fig_eda_porte_zeros.png", fig1,
       width = 11.5, height = 4.6, dpi = 300)

# --- FIGURA 2: Heterogeneidade Espacial (Macrorregioes e 133 RGINT) ---
p2a <- df_eda %>%
  ggplot(aes(x = macro_regiao, y = rate_100k, fill = macro_regiao)) +
  geom_boxplot(outlier.alpha = 0.2, outlier.size = 0.8, width = 0.6) +
  stat_summary(
    data = tab_regiao,
    aes(x = macro_regiao, y = taxa_100k),
    geom = "point", shape = 23, size = 3.2, fill = "white", color = "black",
    inherit.aes = FALSE
  ) +
  coord_cartesian(ylim = c(0, 45)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "(A) Distribuicao municipal por macrorregiao",
    subtitle = "Losango branco = taxa agregada regional (/100 mil hab.)",
    x = NULL,
    y = "Taxa de HIV (casos / 100 mil hab.)"
  ) +
  theme_relatorio +
  theme(legend.position = "none")

p2b <- tab_rgint %>%
  mutate(rank_rgint = row_number()) %>%
  ggplot(aes(x = rank_rgint, y = taxa_100k, color = macro_regiao)) +
  geom_segment(aes(xend = rank_rgint, y = 0, yend = taxa_100k),
               alpha = 0.35, linewidth = 0.5) +
  geom_point(size = 1.6) +
  geom_hline(yintercept = taxa_brasil_100k, linetype = "dashed", color = "grey25") +
  scale_color_brewer(palette = "Set2") +
  labs(
    title = "(B) Taxa agregada nas 133 Regioes Intermediarias (rgint)",
    subtitle = "Linha tracejada = taxa nacional; evidencia forte variacao inter-regional",
    x = "RGINT ordenadas por taxa de notificacao (1 a 133)",
    y = "Taxa agregada (casos / 100 mil hab.)",
    color = NULL
  ) +
  theme_relatorio

fig2 <- p2a + p2b + plot_layout(widths = c(1, 1.25))
ggsave("output_final/fig_eda_espacial.png", fig2,
       width = 11.5, height = 4.6, dpi = 300)

# --- FIGURA 3: Matriz de Correlacao e Paradoxo de Simpson (CadUnico) ---
cor_df <- as.data.frame(as.table(cor_mat)) %>%
  rename(Var1 = Var1, Var2 = Var2, r = Freq) %>%
  mutate(
    i = as.integer(factor(Var1, levels = colnames(cor_mat))),
    j = as.integer(factor(Var2, levels = colnames(cor_mat)))
  ) %>%
  filter(i >= j)

p3a <- ggplot(cor_df, aes(x = Var2, y = fct_rev(Var1), fill = r)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(
    aes(label = format(round(r, 2), decimal.mark = ",")),
    size = 2.8,
    color = ifelse(abs(cor_df$r) > 0.55, "white", "grey15")
  ) +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B",
    midpoint = 0, limits = c(-1, 1), name = "r"
  ) +
  labs(
    title = "(A) Correlacoes entre covariaveis",
    subtitle = "Bloco socioeconomico e confundimento com porte",
    x = NULL, y = NULL
  ) +
  theme_relatorio +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1, size = 8.5),
    axis.text.y = element_text(size = 8.5),
    panel.grid  = element_blank()
  )

# Paradoxo de Simpson: tendencia bruta vs. estratificada por macrorregiao/porte
p3b <- df_eda %>%
  filter(rate_100k > 0) %>%
  ggplot(aes(x = cadun_ratio, y = rate_100k)) +
  geom_point(aes(color = macro_regiao), alpha = 0.18, size = 1.0) +
  geom_smooth(aes(color = macro_regiao), method = "lm", se = FALSE, linewidth = 0.9) +
  geom_smooth(method = "lm", se = FALSE, color = "black",
              linetype = "dashed", linewidth = 1.1) +
  coord_cartesian(ylim = c(0, 40)) +
  scale_color_brewer(palette = "Set2") +
  labs(
    title = "(B) Paradoxo de Simpson em cadun_ratio",
    subtitle = "Linha tracejada preta = tendencia bruta; cores = estratos regionais",
    x = "Proporcao da populacao no CadUnico (cadun_ratio)",
    y = "Taxa de HIV nos municipios positivos (/100 mil)",
    color = NULL
  ) +
  theme_relatorio

fig3 <- p3a + p3b + plot_layout(widths = c(1.1, 1.15))
ggsave("output_final/fig_eda_correlacoes_simpson.png", fig3,
       width = 12.0, height = 5.0, dpi = 300)

cat("\nFiguras salvas em output_final/ com sucesso!\n")
