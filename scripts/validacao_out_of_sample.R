# ==============================================================================
# Validacao Cruzada 5-Fold Estratificada e Trade-off Vies-Variancia (M1..M4)
# ==============================================================================
library(glmmTMB)
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

dir.create("output_final", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tabelas", recursive = TRUE, showWarnings = FALSE)

if (!exists("df_full")) {
  df_full <- readRDS("data/processed/full_df.rds")
}

# 1. Base comum completa para M1..M4 (garante exatamente o mesmo N em todos)
df_cv_base <- df_full %>%
  mutate(
    rgint           = factor(rgint),
    is_regcap       = factor(is_regcap),
    has_cta_sae     = factor(has_cta_sae),
    has_udm_2023    = factor(has_udm_2023),
    log_pop         = log(pop_total),
    log1p_ubs       = log1p(ubs_per_10k),
    log1p_aps       = log1p(aps_teams_per_10k),
    log1p_hiv_tests = log1p(hiv_tests_2023_per10k)
  ) %>%
  drop_na(
    new_cases_2024, pop_total, log_pop, rgint,
    lit_ratio, cadun_ratio, avg_years_study, is_regcap, has_cta_sae,
    log1p_ubs, log1p_aps, has_udm_2023, log1p_hiv_tests
  )

cat("Amostra comum para CV (M1..M4): N =", nrow(df_cv_base), "\n")

# 2. 5-Fold estratificado pela ocorrencia de casos (preserva proporcao de zeros)
set.seed(244)
k <- 5
df_cv <- df_cv_base %>%
  group_by(has_cases = new_cases_2024 > 0) %>%
  mutate(fold = sample(rep(1:k, length.out = n()))) %>%
  ungroup()

# Padronizacao estritamente ajustada no treino e aplicada ao teste (sem leakage)
vars_to_scale <- c(
  "lit_ratio", "cadun_ratio", "avg_years_study",
  "log1p_ubs", "log1p_aps", "log1p_hiv_tests"
)

scale_train_test <- function(tr, te, vars) {
  tr_s <- tr
  te_s <- te
  for (v in vars) {
    mu <- mean(tr[[v]])
    sdv <- sd(tr[[v]])
    z_name <- paste0("z_", v)
    tr_s[[z_name]] <- (tr[[v]] - mu) / sdv
    te_s[[z_name]] <- (te[[v]] - mu) / sdv
  }
  list(tr = tr_s, te = te_s)
}

formulas_cv <- list(
  M1_Pop = new_cases_2024 ~ offset(log_pop) + log_pop + (1 | rgint),
  M2_SES = new_cases_2024 ~ offset(log_pop) + z_lit_ratio + z_cadun_ratio +
    z_avg_years_study + is_regcap + (1 | rgint) + log_pop,
  M3_Final = new_cases_2024 ~ offset(log_pop) + z_lit_ratio + z_cadun_ratio +
    z_avg_years_study + is_regcap + (1 | rgint) + has_cta_sae + log_pop,
  M4_Saturado = new_cases_2024 ~ offset(log_pop) + z_lit_ratio + z_cadun_ratio +
    z_avg_years_study + is_regcap + (1 | rgint) + has_cta_sae + log_pop +
    z_log1p_ubs + z_log1p_aps + has_udm_2023 + z_log1p_hiv_tests
)

eval_cv_model <- function(mod_name, f_cond) {
  # Erro dentro da amostra (amostra completa padronizada)
  full_scaled <- scale_train_test(df_cv, df_cv, vars_to_scale)$tr
  m_full  <- glmmTMB(f_cond, ziformula = ~ log_pop, family = nbinom2, data = full_scaled)
  pred_in <- predict(m_full, newdata = full_scaled, type = "response")
  rmse_in <- sqrt(mean((full_scaled$new_cases_2024 - pred_in)^2))
  
  # Erro fora da amostra (5-fold CV)
  oof <- map_dfr(1:k, function(f) {
    split_f <- scale_train_test(
      df_cv %>% filter(fold != f),
      df_cv %>% filter(fold == f),
      vars_to_scale
    )
    tr <- split_f$tr
    te <- split_f$te
    
    m_tr <- glmmTMB(f_cond, ziformula = ~ log_pop, family = nbinom2, data = tr)
    
    mu_te   <- predict(m_tr, newdata = te, type = "response",    allow.new.levels = TRUE)
    mu_cond <- predict(m_tr, newdata = te, type = "conditional", allow.new.levels = TRUE)
    p_zi    <- predict(m_tr, newdata = te, type = "zprob",       allow.new.levels = TRUE)
    theta   <- sigma(m_tr)
    y       <- te$new_cases_2024
    
    p_nb <- dnbinom(y, size = theta, mu = mu_cond)
    ll_i <- ifelse(
      y == 0,
      log(pmax(p_zi + (1 - p_zi) * p_nb, 1e-16)),
      log(pmax((1 - p_zi) * p_nb, 1e-16))
    )
    
    tibble(y = y, pop_total = te$pop_total, pred = mu_te, ll_i = ll_i)
  })
  
  stopifnot(sum(is.na(oof$pred)) == 0, sum(is.na(oof$ll_i)) == 0)
  
  rate_obs  <- (oof$y / oof$pop_total) * 1e5
  rate_pred <- (oof$pred / oof$pop_total) * 1e5
  
  tibble(
    modelo         = mod_name,
    N              = nrow(oof),
    rmse_treino    = rmse_in,
    rmse_cv_count  = sqrt(mean((oof$y - oof$pred)^2)),
    mae_cv_count   = mean(abs(oof$y - oof$pred)),
    rmse_cv_taxa   = sqrt(mean((rate_obs - rate_pred)^2)),
    logscore_cv    = sum(oof$ll_i)
  )
}

cv_results <- imap_dfr(formulas_cv, ~ eval_cv_model(.y, .x))
print(cv_results)
write.csv(cv_results, "output/tabelas/tabela_cv_resultados.csv", row.names = FALSE)

# 3. Grafico de trade-off vies-variancia com rotulos limpos
rotulos_modelos <- c(
  M1_Pop      = "M1\n(Porte + rgint)",
  M2_SES      = "M2\n(+ SES e RegCap)",
  M3_Final    = "M3\n(hmodel_base)",
  M4_Saturado = "M4\n(Saturado)"
)

cv_long <- cv_results %>%
  mutate(modelo = factor(rotulos_modelos[modelo], levels = rotulos_modelos)) %>%
  select(
    modelo,
    `Treino (dentro da amostra)` = rmse_treino,
    `Validação Cruzada (5-fold)` = rmse_cv_count
  ) %>%
  pivot_longer(-modelo, names_to = "Avaliacao", values_to = "RMSE")

p_cv <- ggplot(cv_long, aes(x = modelo, y = RMSE, group = Avaliacao, color = Avaliacao)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#2C5F8A", "#B2182B")) +
  labs(
    x     = "Complexidade crescente do modelo",
    y     = "RMSE na contagem municipal de casos",
    color = NULL,
    title = "Trade-off Viés-Variância: Erro de Treino vs. Validação Cruzada (5-fold)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "top",
    plot.title       = element_text(face = "bold", size = 11.5),
    panel.grid.minor = element_blank()
  )

ggsave("output_final/fig_cv_vies_variancia.png", p_cv, width = 8, height = 4.5, dpi = 300)