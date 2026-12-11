# ==============================================================================
# SME0823 - Seleção de Modelos e Diagnósticos (HIV Novos Casos, Brasil 2024)
# ==============================================================================

library(tidyverse)
library(glmmTMB)
library(DHARMa)
library(performance)
library(spdep)
library(broom.mixed)

# ------------------------------------------------------------------------------
# 0. Carregar a Base & Modificar as Covariáveis
# ------------------------------------------------------------------------------
# Carregando a Base de Dados
df_raw <- readRDS("data/processed/full_df.rds")

# Criando a base com as covariáveis tranformadas/normalizadas
df_mod <- df_raw %>%
  transmute(
    code_ibge,
    city_name,
    new_cases_2024,
    pop_total,
    longitude,
    latitude,
    #Fatores
    code_state     = factor(code_state),
    rgint          = factor(rgint),
    is_regcap      = factor(is_regcap),
    red_hier       = factor(red_hier),
    has_cta_sae    = factor(has_cta_sae),
    has_spec_sus   = factor(has_spec_sus),
    has_udm_2023   = factor(has_udm_2023),
    # Covariáveis contínuas e log-transformadas
    log_pop        = log(pop_total),
    log_pib        = log(pib_per_capita),
    log_density    = log(pop_density),
    log_tests23    = log1p(hiv_tests_2023_per10k),
    # Covariáveis Padronizadas  Socioeconomicas e Info do SUS
    z_lit          = as.numeric(scale(lit_ratio)),
    z_cadun        = as.numeric(scale(cadun_ratio)),
    z_study        = as.numeric(scale(avg_years_study)),
    z_pib          = as.numeric(scale(log(pib_per_capita))),
    z_density      = as.numeric(scale(log(pop_density))),
    z_aps_teams    = as.numeric(scale(aps_teams_per_10k)),
    z_ubs          = as.numeric(scale(ubs_per_10k)),
    z_hosp         = as.numeric(scale(hospitals_per_10k)),
    z_sadt         = as.numeric(scale(sadt_per_10k)),
    z_tests23      = as.numeric(scale(log1p(hiv_tests_2023_per10k)))
  ) %>%
  drop_na()

cat("Tamanho da Amostra Final: N =", nrow(df_mod), "\n")

# Função auxiliadora para sumarizar os modelos
summarize_models <- function(model_list) {
  imap_dfr(model_list, function(m, nm) { #Função que mapeia para item da lista de modelos
    ll <- logLik(m)
    tibble(
      model     = nm,
      nobs      = nobs(m),
      df        = attr(ll, "df"),
      logLik    = as.numeric(ll),
      AIC       = AIC(m),
      BIC       = BIC(m),
      converged = (m$sdr$pdHess && m$fit$convergence == 0)
    )
  }) %>%
    mutate(
      dAIC = AIC - min(AIC,na.rm=T),
      dBIC = BIC - min(BIC,na.rm=T)
    ) %>%
    arrange(AIC)
} #função que cria uma dataframe com informações importantes de cada modelo


# Tabela auxiliadora para o Teste I de Moran
coords <- as.matrix(df_mod[, c("longitude", "latitude")])

check_moran <- function(model, n_sim = 1000, seed = 244) { #Faz o Teste I de Moran para autocorrelação espacial
  set.seed(seed)
  sim <- simulateResiduals(model, n = n_sim, plot = FALSE)
  mt  <- testSpatialAutocorrelation(sim,x=coords[,1],y=coords[,2],plot=F)
  tibble(
    moran_I = unname(mt$statistic['observed']),
    p_value = mt$p.value
  )
}

# ==============================================================================
# ESTÁGIO 1: SELEÇÃO DE BLOCOS DE COVARIÁVEIS (Família Fixa = NB2, MLG Clássico)
# ==============================================================================
m0_null <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + 1, #modelo nulo com offset
  family = nbinom2, data = df_mod
)

m1_socio <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + z_pib, #Bloco socioeconomico
  family = nbinom2, data = df_mod
)

m2_urban_regcap <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #bloco urbanização e hierarquia de influencia (regcap)
    is_regcap + log_pop,
  family = nbinom2, data = df_mod
)

m2_urban_hier <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #bloco hierarquia urbana completa
    red_hier + z_density + log_pop,
  family = nbinom2, data = df_mod
)

m3_general_sus <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #bloco infraestrutura de saúde (SUS)
    is_regcap + log_pop +
    z_aps_teams + z_ubs + z_hosp + z_sadt + has_spec_sus,
  family = nbinom2, data = df_mod
)

m4_hiv_cta <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #bloco presença de cta/sae
    is_regcap + has_cta_sae + log_pop,
  family = nbinom2, data = df_mod
)

m4_hiv_full <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #bloco saturado (todos blocos de covariaveis)
    is_regcap + has_cta_sae + z_tests23 + has_udm_2023 + log_pop,
  family = nbinom2, data = df_mod
)

tab_stage1 <- summarize_models(list(
  M0_Null              = m0_null,
  M1_Socio             = m1_socio,
  M2a_Socio_RegCapPop  = m2_urban_regcap,
  M2b_Socio_REGIC_Dens = m2_urban_hier,
  M3_Add_General_SUS   = m3_general_sus,
  M4a_Parsimonious_CTA = m4_hiv_cta,
  M4b_Add_Tests23_UDM  = m4_hiv_full
))

print(tab_stage1) #modelo de bloco saturado se sobressai inicialmente, mas será inferior posteriormente
summary(m4_hiv_full)
testSpatialAutocorrelation(simulateResiduals(m4_hiv_cta,n=1000,plot=F),x=coords[,1],y=coords[,2])
# ==============================================================================
# ESTÁGIO 2: ESTRUTURA PARCIAL (Justificando (1 | rgint) vs. MLG Clássico)
# ==============================================================================
s0_glm_none <- m4_hiv_cta

# Alternativa Clássica: Indicadoras para cada Estado (26-1 indicadoras)
s1_glm_uf_fe <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study +
    is_regcap + has_cta_sae + log_pop + code_state,
  family = nbinom2, data = df_mod
)

# Intercepto aleatório para os estados (27 grupos e 1 parâmetro de variância)
s2_glmm_uf_re <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study +
    is_regcap + has_cta_sae + log_pop + (1 | code_state),
  family = nbinom2, data = df_mod
)

# Intercepto aleatório para as Regiões Geográficas Intermediárias (133 rgint e 1 parâmetro de variância)
s3_glmm_rgint_re <- glmmTMB(
  new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study +
    is_regcap + has_cta_sae + log_pop + (1 | rgint),
  family = nbinom2, data = df_mod
)

spatial_models <- list(
  S0_GLM_NoSpatial = s0_glm_none,
  S1_GLM_State_FE  = s1_glm_uf_fe,
  S2_GLMM_State_RE = s2_glmm_uf_re,
  S3_GLMM_RGINT_RE = s3_glmm_rgint_re
)

tab_stage2 <- summarize_models(spatial_models) %>%
  left_join(
    imap_dfr(spatial_models, ~ bind_cols(tibble(model = .y), check_moran(.x))),
    by = "model"
  )

print(tab_stage2) #Modelo (1 | rgint se sobressai)
summary(s1_glm_uf_fe)
check_moran(s1_glm_uf_fe,n_sim=1000)
summary(s3_glmm_rgint_re)
# ==============================================================================
# ESTÁGIO 3: ZERO INFLAÃO E AVALIAÇÃO DA DISTRIBUIÇÃO (com (1 | rgint))
# ==============================================================================
cond_form <- new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study +
  is_regcap + has_cta_sae + log_pop + (1 | rgint) #formula básica

# Para problemas de convergência será utilizado o argumento no glmmTMB:
# control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"))

f1_pois <- glmmTMB(cond_form, family = poisson, data = df_mod) #Poisson
f2_nb2  <- s3_glmm_rgint_re #NB2
f3_nb1  <- glmmTMB(cond_form, family = nbinom1, data = df_mod) #NB1


f4_zinb2_const <- glmmTMB( #ZINB com zi ~ 1
  cond_form, ziformula = ~ 1,
  family = nbinom2, data = df_mod
)

# MODELO FINAL (ZINB2 : zi ~ log(pop_total) e (1 | rgint))
f5_zinb2_pop <- glmmTMB(
  cond_form, ziformula = ~ log_pop,
  family = nbinom2, data = df_mod
)

f6_zinb2_pop_cta <- glmmTMB( #ZINB com zi ~ log(pop_total) e indicadora CTA/SAE
  cond_form, ziformula = ~ log_pop + has_cta_sae, 
  family = nbinom2, data = df_mod
)

f7_zinb1_pop <- glmmTMB( #ZINB1 com zi ~ log(pop_total)
  cond_form, ziformula = ~ log_pop,
  family = nbinom1, data = df_mod,
  control = glmmTMBControl(optimizer = optim,  optArgs = list(method='BFGS')) #problema de convergência
)

# Hurdle NB2: NB2 truncado para Y > 0, Formula de zi modela P(Y = 0)
f8_hurdle_nb2 <- glmmTMB(
  cond_form, ziformula = ~ log_pop,
  family = truncated_nbinom2, data = df_mod
)

tab_stage3 <- summarize_models(list(
  F1_Poisson_GLMM     = f1_pois,
  F2_NB2_GLMM         = f2_nb2,
  F3_NB1_GLMM         = f3_nb1,
  F4_ZINB2_ConstZI    = f4_zinb2_const,
  F5_ZINB2_PopZI_Fin  = f5_zinb2_pop,
  F6_ZINB2_PopCTA_ZI  = f6_zinb2_pop_cta,
  F7_ZINB1_PopZI      = f7_zinb1_pop,
  F8_Hurdle_NB2_Pop   = f8_hurdle_nb2
))

print(tab_stage3)
summary(f1_pois)
summary(f2_nb2)
summary(f3_nb1)
summary(f8_hurdle_nb2)
summary(f4_zinb2_const)
summary(f5_zinb2_pop)
check_moran(f5_zinb2_pop,n_sim=1000)
# ===============================================================================
# ESTÁGIO 3.1 : MODELOS CANDIDATOS PRINCIPAIS
# ===============================================================================

hmodel <- glmmTMB(new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study +
                     is_regcap + has_cta_sae + z_ubs + (1 | rgint),
                   family = nbinom2, data = df_mod)
pop_test <- glmmTMB(new_cases_2024 ~ offset(log_pop) + z_lit + z_cadun + z_study + #hmodel + log_pop
                      is_regcap + has_cta_sae + z_ubs + log_pop + (1 | rgint),
                    family = nbinom2, data = df_mod)
hmodel_base <- f5_zinb2_pop

tab_stage3.1 <- summarize_models(list(
  HModel = hmodel,
  PopTest = pop_test,
  HModel_Base = hmodel_base
))

print(tab_stage3.1)
summary(hmodel)
summary(pop_test)
summary(hmodel_base)
# ===============================================================================
# ESTÁGIO 4: VERIFICAÇÃO DO MODELO FINAL & DIAGNÓSTICOS 
# ===============================================================================

m_final <- glmmTMB(new_cases_2024 ~ offset(log(pop_total)) + scale(lit_ratio) +
    scale(cadun_ratio) + scale(avg_years_study) + is_regcap +
    (1 | rgint) + as.factor(has_cta_sae) + log(pop_total),
  ziformula = ~ log(pop_total),
  family = nbinom2,
  data = df_raw
)

summary(m_final)

# 1. Multicolinearidade (VIF) no modelo condicional do bloco escolhido
print(check_collinearity(f5_zinb2_pop))
cor(df_raw$avg_years_study,df_raw$cadun_ratio)
# 2. DHARma diagnósticos dos residuos simulados
set.seed(244)
sim_final <- simulateResiduals(m_final, n = 1000, plot = FALSE)
plot(sim_final)
testDispersion(sim_final)
testZeroInflation(sim_final)
testOutliers(sim_final, type = "bootstrap") #bootstrap para evitar inflação do erro tipo I devido natureza discreta
#Calculo da mediana da razão de taxa de incidencia dos efeitos aleatórios (MIRR)
sigma_u <- sqrt(as.numeric(VarCorr(m_final)$cond$rgint))
mirr    <- exp(sqrt(2) * sigma_u * qnorm(0.75))
cat("\nMIRR dos Interceptos Aleatórios (rgint) :\n")
cat(mirr)
# 3. Autocorrelação Espacial do modelo final
cat("\nI de Moran (Final ZINB2 + rgint RE):\n")
testSpatialAutocorrelation(sim_final,x=coords[,1],y=coords[,2])

# 4. Razão de Taxa de Incidencia (IRR) e Razão de Chances (ZI) com ICs de 95\% 
irr_table <- tidy(m_final, effects = "fixed", conf.int = TRUE, exponentiate = TRUE)
print(irr_table)

# ------------------------------------------------------------------------------
# Q-Q Plot dos BLUPs (modos condicionais) do efeito aleatorio (1 | rgint)
# ------------------------------------------------------------------------------
# Extrai os efeitos aleatorios estimados
re_mat <- ranef(m_final)$cond$rgint

re_df <- tibble(
  rgint = rownames(re_mat),
  u_hat = as.numeric(re_mat[[1]]), #BLUPs dos efeitos aleatórios
  fator = exp(u_hat)
) %>%
  arrange(u_hat) %>%
  mutate(
    n       = n(),
    p       = ppoints(n),
    z_teo   = qnorm(p),
    extremo = row_number() <= 3 | row_number() > (n - 3)
  )

# Reta teorica pelos quartis (mesma definicao de qqline) e banda pontual de 95%
q_obs     <- quantile(re_df$u_hat, probs = c(0.25, 0.75))
q_teo     <- qnorm(c(0.25, 0.75))
slope     <- diff(q_obs) / diff(q_teo)
intercept <- q_obs[1] - slope * q_teo[1]

re_df <- re_df %>%
  mutate(
    y_line  = intercept + slope * z_teo,
    se_line = (slope / dnorm(z_teo)) * sqrt(p * (1 - p) / n),
    ci_low  = y_line - qnorm(0.975) * se_line,
    ci_high = y_line + qnorm(0.975) * se_line
  )

# Estatisticas auxiliares para anotacao no grafico e texto
sw      <- shapiro.test(re_df$u_hat)
sigma_u <- sqrt(as.numeric(VarCorr(m_final)$cond$rgint)[1])
mirr    <- exp(sqrt(2) * sigma_u * qnorm(0.75))

subtitulo_txt <- sprintf(
  "N = %d RGInt | DP estimado (\u03c3_u) = %.3f | MIRR = %.2f | Shapiro-Wilk: W = %.4f (p = %.4f)",
  nrow(re_df), sigma_u, mirr, sw$statistic, sw$p.value
)

# Grafico Q-Q
p_qq_re <- ggplot(re_df, aes(x = z_teo, y = u_hat)) +
  geom_ribbon(
    aes(ymin = ci_low, ymax = ci_high),
    fill = "grey80", alpha = 0.5
  ) +
  geom_line(
    aes(y = y_line),
    color = "#B2182B", linewidth = 0.8, linetype = "dashed"
  ) +
  geom_point(
    aes(color = extremo),
    size = 2.1, alpha = 0.85, show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "#2166AC", "TRUE" = "#B2182B")) +
  labs(
    title    = "Gr\u00e1fico Q\u2013Q Normal dos Efeitos Aleat\u00f3rios (RGInt)",
    subtitle = subtitulo_txt,
    x        = "Quantis te\u00f3ricos da Normal padr\u00e3o",
    y        = expression(paste("Modos condicionais estimados (", hat(u)[j], ")"))
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(size = 9.5, color = "grey30"),
    panel.grid.minor = element_blank()
  )

# Rotula os 3 extremos inferiores e 3 superiores 
df_extremos <- filter(re_df, extremo)

if (requireNamespace("ggrepel", quietly = TRUE)) {
  p_qq_re <- p_qq_re +
    ggrepel::geom_text_repel(
      data = df_extremos,
      aes(label = rgint),
      size = 3, color = "#B2182B", fontface = "bold",
      box.padding = 0.35, min.segment.length = 0
    )
} else {
  p_qq_re <- p_qq_re +
    geom_text(
      data = df_extremos,
      aes(label = rgint),
      size = 3, color = "#B2182B", fontface = "bold",
      vjust = -0.8, check_overlap = TRUE
    )
}

print(p_qq_re)

# Salva em PNG
ggsave("output_final/fig_qq_ranef_rgint.png", p_qq_re, width = 7, height = 5, dpi = 300)

# Imprime os extremos no console para preencher a frase no texto
cat("\n=== EXTREMOS DOS EFEITOS ALEATORIOS (rgint) ===\n")
df_extremos %>%
  dplyr::select(rgint, u_hat, fator) %>%
  print(n = Inf)