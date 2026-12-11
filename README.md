# Determinantes Municipais das Notificações de HIV no Brasil (2024) — ZINB-GLMM

Repositório do projeto final da disciplina **SME0823 — Modelos de Regressão** (ICMC–USP). O estudo investiga os determinantes demográficos, socioeconômicos, espaciais e de infraestrutura do SUS associados às notificações municipais de HIV no Brasil em 2024, utilizando um Modelo Linear Generalizado Misto Binomial Negativo Inflacionado de Zeros (**ZINB-GLMM**).

---

## Visão Geral do Estudo

A base analítica consolidada reúne **$N = 5.563$ municípios brasileiros** distribuídos nas **133 Regiões Geográficas Intermediárias (`rgint`)**, totalizando **17.879 notificações de HIV em 2024** (taxa nacional agregada de **8,81 casos por 100 mil habitantes** e **57,79%** de municípios sem notificações no ano).

### Especificação do Modelo Final (`hmodel_base`)
Ajustado via `glmmTMB` com distribuição Binomial Negativa quadrática (`nbinom2`), *offset* populacional (`offset(log(pop_total))`), intercepto aleatório regional `(1 | rgint)` e componente de inflação de zeros modelado pelo porte populacional (`ziformula = ~ log(pop_total)`):

```math
\begin{aligned}
\log(\mu_i) &= \log(\text{Pop}_i) + \beta_0 + \beta_1 z(\text{lit\_ratio}_i) + \beta_2 z(\text{cadun\_ratio}_i) + \beta_3 z(\text{avg\_years\_study}_i) \\
            &\quad + \beta_4 \text{is\_regcap}_i + \beta_5 \text{has\_cta\_sae}_i + \beta_6 \log(\text{Pop}_i) + u_{g(i)} \\[6pt]
\text{logit}(\pi_i) &= \gamma_0 + \gamma_1 \log(\text{Pop}_i), \qquad u_g \sim \mathcal{N}(0, \sigma_u^2)
\end{aligned}
```

$$\text{logit}(\pi_i) = \gamma_0 + \gamma_1 \log(\text{Pop}_i), \qquad u_g \sim \mathcal{N}(0, \sigma_u^2)$$

### Principais Achados
* **Escalamento urbano superlinear e zeros estruturais:** o número esperado de notificações cresce proporcionalmente a $\text{Pop}^{1,0735}$ ($\approx +5,2\%$ na taxa *per capita* a cada duplicação populacional), com acréscimo de $+20\%$ nas Capitais Regionais ($\text{IRR} = 1,20$). Na inflação de zeros, a chance de zero estrutural cai fortemente com o porte populacional ($\text{OR} = 0,293$), com ponto de inflexão de $50\%$ em torno de $2.054$ habitantes.
* **Efeito dual e confundimento socioeconômico:** escolaridade e alfabetização associam-se positivamente à detecção (`lit_ratio`: $\text{IRR} = 1,31$; `avg_years_study`: $\text{IRR} = 1,12$). A proporção no CadÚnico (`cadun_ratio`) inverte o sinal da análise bivariada (negativa) para o modelo ajustado ($\text{IRR} = 1,26$), configurando confundimento negativo (Paradoxo de Simpson).
* **Infraestrutura do SUS:** a presença de serviços especializados em HIV/Aids (`has_cta_sae`, CNES-SR `SERV_ESP == "106"`) associa-se a maior detecção ($\text{IRR} = 1,12$). A aparente associação negativa da densidade de UBS mostrou-se um artefato de denominador corrigido por $\log(\text{pop\_total})$, enquanto indicadores adicionais de APS, UDM e testagem rápida não melhoraram o BIC.
* **Heterogeneidade regional e validação:** a variabilidade não explicada entre `rgint` corresponde a uma **MIRR = 1,44**, com aderência dos modos condicionais (BLUPs) à normalidade. A validação cruzada *5-fold* estratificada ($M_1$–$M_4$), os diagnósticos DHARMa e cinco cenários de estresse (exclusão do Top 1% de casos/taxas, exclusão de Capitais Regionais, efeito aleatório por UF e NB2 sem ZI) confirmam a estabilidade e parcimônia do modelo selecionado.

---

## Fontes de Dados

Todos os dados utilizados são públicos e integrados pela chave municipal IBGE (`cod_mun6` / `code_ibge`):

| Dimensão | Fonte | Variáveis Principais |
| :--- | :--- | :--- |
| Notificações de HIV (2024) | SINAN / DATASUS | `new_cases_2024` |
| Demografia e Escolaridade | IBGE (Censo / SIDRA) | `pop_total`, `lit_ratio`, `avg_years_study`, `rgint`, `is_regcap` |
| Vulnerabilidade Social | CadÚnico (MDS) | `cadun_ratio` |
| Serviços Especializados | CNES-SR (`SERV_ESP == "106"`) | `has_cta_sae`, `has_udm_2023`, `udm_per_10k` |
| Atenção Primária e Testagem | CNES-EP e SIA-PA | `ubs_per_10k`, `aps_teams_per_10k`, `esf_teams_per_10k`, `hiv_tests_2023_per10k`, `hiv_tests_2024_per10k` |
| Malha Geográfica Municipal | IBGE | Polígonos municipais para mapas e análise espacial |

---

## Estrutura do Repositório

```text
trabalho-sme0823/
├── README.md                    # Documentação geral e instruções de reprodução
├── .gitignore                   # Exclusão de arquivos brutos pesados, shapefiles e credenciais
├──  renv.lock                   # Versão dos pacotes utilizados e configurações do ambiente virtual
├── trabalho-sme0823.Rproj       # Iniciação do projeto no RStudio e do ambiente virtual
├── data/
│   └── processed/
│       └── full_df.rds          # Base analítica consolidada (N = 5.563 municípios)
│   └── raw/                     # Bases Brutas
│       └── (...)   
├── scripts/
│   ├── download.R                               # Extração (HTTPS/BigQuery/SIDRA/DATASUS)
│   ├── limpeza.R                                # Integração e formatação da base
│   ├── analise_exploratoria.R                   # Estatísticas descritivas (Tabela 1) e figuras exploratórias
│   ├── selecao_de_modelos_e_diagnosticos.R      # Ajuste ZINB-GLMM, seleção de modelos, DHARMa e Q-Q dos BLUPs
│   ├── validacao_out_of_sample.R                # Validação cruzada 5-fold estratificada (M1..M4)
│   └── analise_de_sensibilidade.R               # Inclusão de indicadores do SUS e 5 cenários de estresse
├── output_final/                                # Figuras e tabelas finais utilizadas no artigo
└── relatorio/                                   # Artigo final em LaTeX / PDF
