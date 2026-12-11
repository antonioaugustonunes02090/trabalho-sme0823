# ==============================================================================
# SME0823 - Analise Completa de Sensibilidade e Robustez (hmodel_base)
# Parte A: Inclusao individual de indicadores adicionais do SUS (Cond. e ZI)
# Parte B: Cenarios de estresse (outliers, subamostra, agrupamento, offset, ZI)
# ==============================================================================

library(tidyverse)
library(glmmTMB)

dir.create("output_final", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 0. Carregamento e Preparacao (mesma amostra analitica N = 5.563)
# ------------------------------------------------------------------------------
df_raw <- readRDS("data/processed/full_df.rds")

df_mod <- df_raw %>%
  mutate(
    rgint        = factor(rgint),
    code_state   = if ("code_state" %in% names(.)) {
      factor(code_state)
    } else {
      factor(substr(as.character(code_ibge), 1, 2))
    },
    is_regcap    = factor(is_regcap),
    has_cta_sae  = factor(has_cta_sae),
    has_udm_2023 = factor(has_udm_2023),
    log_pop      = log(pop_total),
    rate_100k    = (new_cases_2024 / pop_total) * 1e5
  ) %>%
  drop_na(
    new_cases_2024, pop_total, lit_ratio, cadun_ratio, avg_years_study,
    is_regcap, has_cta_sae, rgint
  ) %>%
  # Padronizacao fixa na amostra completa para manter 1 DP comparavel nos testes
  mutate(
    z_lit   = as.numeric(scale(lit_ratio)),
    z_cadun = as.numeric(scale(cadun_ratio)),
    z_study = as.numeric(scale(avg_years_study))
  )

cat("Amostra analitica carregada: N =", nrow(df_mod),
    "| rgint =", n_distinct(df_mod$rgint),
    "| UF =", n_distinct(df_mod$code_state), "\n\n")

# ------------------------------------------------------------------------------
# 1. Modelo Base (hmodel_base)
# ------------------------------------------------------------------------------
hmodel_base <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) +
    z_lit + z_cadun + z_study +
    is_regcap + has_cta_sae + log_pop +
    (1 | rgint),
  ziformula = ~ log_pop,
  family    = nbinom2,
  data      = df_mod
)

base_aic <- AIC(hmodel_base)
base_bic <- BIC(hmodel_base)
cat(sprintf("hmodel_base | N = %d | logLik = %.2f | AIC = %.2f | BIC = %.2f\n\n",
            nobs(hmodel_base), as.numeric(logLik(hmodel_base)), base_aic, base_bic))

# ------------------------------------------------------------------------------
# 2. PARTE A: Inclusao individual de indicadores adicionais do SUS (Tabela 5)
# ------------------------------------------------------------------------------
sus_terms <- c(
  "scale(log1p(aps_teams_per_10k))",
  "scale(log1p(esf_teams_per_10k))",
  "has_udm_2023",
  "scale(log1p(udm_per_10k))",
  "scale(log1p(hiv_tests_2023_per10k))",
  "scale(log1p(hiv_tests_2024_per10k))"
)

fit_add_term <- function(term, comp = c("cond", "zi")) {
  comp <- match.arg(comp)
  
  m <- suppressWarnings(
    if (comp == "cond") {
      update(hmodel_base, as.formula(paste(". ~ . +", term)))
    } else {
      update(hmodel_base, ziformula = as.formula(paste("~ log_pop +", term)))
    }
  )
  
  coefs <- summary(m)$coefficients[[comp]]
  # Seleciona a linha correspondente ao termo adicionado (ex.: has_udm_20231)
  idx <- which(startsWith(rownames(coefs), term))
  idx <- idx[length(idx)]
  
  est <- coefs[idx, "Estimate"]
  se  <- coefs[idx, "Std. Error"]
  pv  <- coefs[idx, "Pr(>|z|)"]
  
  tibble(
    Comp   = ifelse(comp == "cond", "Cond.", "ZI"),
    Termo  = rownames(coefs)[idx],
    N      = nobs(m),
    IRR_OR = exp(est),
    IC_inf = exp(est - 1.96 * se),
    IC_sup = exp(est + 1.96 * se),
    p_val  = pv,
    dAIC   = AIC(m) - base_aic,
    dBIC   = BIC(m) - base_bic
  )
}

tab_sens_sus <- bind_rows(
  map_dfr(sus_terms, ~ fit_add_term(.x, "cond")),
  map_dfr(sus_terms, ~ fit_add_term(.x, "zi"))
)

cat("=== PARTE A: INCLUSAO INDIVIDUAL DE INDICADORES DO SUS ===\n")
print(tab_sens_sus, n = Inf)

# ------------------------------------------------------------------------------
# 3. PARTE B: Cenarios de Estresse Amostral e de Especificacao (Tabela 6)
# ------------------------------------------------------------------------------
# Definicao dos limiares de 1% superior (99o percentil)
p99_cases <- quantile(df_mod$new_cases_2024, 0.99, na.rm = TRUE)
p99_rate  <- quantile(df_mod$rate_100k,      0.99, na.rm = TRUE)

cat(sprintf("\nLimiares Top 1%%: P99 casos = %.0f casos | P99 taxa = %.2f /100k\n",
            p99_cases, p99_rate))

df_no_top1_cases <- df_mod %>% filter(new_cases_2024 <= p99_cases)
df_no_top1_rate  <- df_mod %>% filter(rate_100k      <= p99_rate)
df_no_regcap     <- df_mod %>% filter(is_regcap == "0")

models_stress <- list(
  "Base (hmodel_base)" = hmodel_base,
  
  "Sem Top 1% de casos" = update(
    hmodel_base, data = df_no_top1_cases
  ),
  
  "Sem Top 1% de taxas brutas" = update(
    hmodel_base, data = df_no_top1_rate
  ),
  
  "Sem Capitais Regionais" = update(
    hmodel_base, . ~ . - is_regcap, data = df_no_regcap
  ),
  
  "Efeito aleat. por UF (1 | UF)" = update(
    hmodel_base, . ~ . - (1 | rgint) + (1 | code_state), data = df_mod
  ),
  
  "NB2 sem inflacao de zeros" = update(
    hmodel_base, ziformula = ~ 0, data = df_mod
  )
)

# Adiciona cenario com offset adulto (pop_18plus) caso a coluna esteja presente
if ("pop_18plus" %in% names(df_mod)) {
  df_adult <- df_mod %>%
    filter(!is.na(pop_18plus) & pop_18plus > 0) %>%
    mutate(log_pop18 = log(pop_18plus))
  
  models_stress[["Offset pop. adulta (18+)"]] <- glmmTMB(
    new_cases_2024 ~ offset(log_pop18) +
      z_lit + z_cadun + z_study +
      is_regcap + has_cta_sae + log_pop +
      (1 | rgint),
    ziformula = ~ log_pop,
    family    = nbinom2,
    data      = df_adult
  )
} else {
  message("Aviso: coluna 'pop_18plus' nao encontrada; cenario de offset adulto pulado.")
}

# Funcao extratora de IRRs (IC 95%) e p-valores dos preditores principais
key_terms <- c("z_lit", "z_cadun", "z_study", "is_regcap1", "has_cta_sae1", "log_pop")

extract_stress <- function(m, label) {
  cf <- summary(m)$coefficients$cond
  
  map_dfr(key_terms, function(tk) {
    if (tk %in% rownames(cf)) {
      est <- cf[tk, "Estimate"]
      se  <- cf[tk, "Std. Error"]
      pv  <- cf[tk, "Pr(>|z|)"]
      tibble(
        Cenario = label,
        N       = nobs(m),
        Termo   = tk,
        IRR     = exp(est),
        IC_inf  = exp(est - 1.96 * se),
        IC_sup  = exp(est + 1.96 * se),
        p_val   = pv
      )
    } else {
      tibble(
        Cenario = label,
        N       = nobs(m),
        Termo   = tk,
        IRR     = NA_real_,
        IC_inf  = NA_real_,
        IC_sup  = NA_real_,
        p_val   = NA_real_
      )
    }
  })
}

tab_robustez_long <- imap_dfr(models_stress, extract_stress)

# Tabela larga (console)
fmt_cell <- function(irr, lo, hi, p) {
  if (is.na(irr)) return("---")
  stars <- ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "")))
  sprintf("%.2f [%.2f; %.2f]%s", irr, lo, hi, stars)
}

tab_robustez_wide <- tab_robustez_long %>%
  mutate(cell = pmap_chr(list(IRR, IC_inf, IC_sup, p_val), fmt_cell)) %>%
  select(Cenario, N, Termo, cell) %>%
  pivot_wider(names_from = Termo, values_from = cell)

cat("\n=== PARTE B: ROBUSTEZ DOS IRRs SOB CENARIOS DE ESTRESSE ===\n")
print(tab_robustez_wide, n = Inf, width = Inf)

# ------------------------------------------------------------------------------
# 4. Impressao Pronta para Colar no Overleaf (Tabela tab:robustez)
# ------------------------------------------------------------------------------
fmt_tex <- function(irr, lo, hi, p) {
  if (is.na(irr)) return("---")
  s <- sprintf("$%.2f\\,[%.2f;\\,%.2f]$", irr, lo, hi)
  gsub("\\.", "{,}", s)
}

cat("\n=== LINHAS LATEX PRONTAS PARA TABELA tab:robustez ===\n")
tab_robustez_long %>%
  filter(Termo %in% c("z_lit", "z_cadun", "z_study", "has_cta_sae1", "log_pop")) %>%
  mutate(tex = pmap_chr(list(IRR, IC_inf, IC_sup, p_val), fmt_tex)) %>%
  select(Cenario, N, Termo, tex) %>%
  pivot_wider(names_from = Termo, values_from = tex) %>%
  mutate(
    N_fmt = format(N, big.mark = ".", scientific = FALSE),
    linha = paste(Cenario, N_fmt, z_lit, z_cadun, z_study, has_cta_sae1, log_pop,
                  sep = " & ")
  ) %>%
  pull(linha) %>%
  paste0(" \\\\") %>%
  cat(sep = "\n")

# Salva CSVs para auditoria
write_csv(tab_sens_sus,      "output_final/tab_sensibilidade_sus.csv")
write_csv(tab_robustez_long, "output_final/tab_robustez_cenarios.csv")

# ------------------------------------------------------------------------------
# 5. Grafico Comparativo de Robustez (Opcional para o Relatorio / Apendice)
# ------------------------------------------------------------------------------
term_labels <- c(
  z_lit        = "Alfabetizacao (+1 DP)",
  z_cadun      = "CadUnico (+1 DP)",
  z_study      = "Anos de Estudo (+1 DP)",
  has_cta_sae1 = "Presenca de CTA/SAE",
  log_pop      = "log(Populacao total)"
)

fig_rob <- tab_robustez_long %>%
  filter(Termo %in% names(term_labels)) %>%
  mutate(
    Termo_lbl = factor(term_labels[Termo], levels = term_labels),
    Cenario   = factor(Cenario, levels = rev(names(models_stress))),
    is_base   = (Cenario == "Base (hmodel_base)")
  ) %>%
  ggplot(aes(x = IRR, y = Cenario, xmin = IC_inf, xmax = IC_sup, color = is_base)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey45") +
  geom_errorbarh(height = 0.22, linewidth = 0.65) +
  geom_point(size = 2.2) +
  facet_wrap(~ Termo_lbl, scales = "free_x", ncol = 3) +
  scale_color_manual(values = c("FALSE" = "#2C5F8A", "TRUE" = "#B2182B"), guide = "none") +
  labs(
    title    = "Estabilidade das Razoes de Taxas de Incidencia (IRR) sob Cenarios de Estresse",
    subtitle = "Vermelho = modelo final selecionado (hmodel_base); barras indicam IC 95%",
    x        = "IRR (IC 95%)",
    y        = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    plot.title       = element_text(face = "bold", size = 11),
    strip.text       = element_text(face = "bold", size = 9.5),
    panel.grid.minor = element_blank()
  )

ggsave("output_final/fig_robustez_cenarios.png", fig_rob,
       width = 11.5, height = 5.4, dpi = 300)
cat("\nGrafico salvo em output_final/fig_robustez_cenarios.png\n")