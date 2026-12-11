#Antonio Augusto Nunes de Souza NUSP 15440698
# Limpeza dos Dados e Criação da base de dados final
rm(list=ls(all=T))
#setwd('"C:\\Users\\follo\\Big Files\\Big Brain\\6th Semester\\GLM\\Trabalho\\repository\\trabalho-sme0823"')
library(arrow)
library(readr)
library(readxl)
library(sf)
library(writexl)
library(tidyr)
library(stringr)
library(dplyr)

df_muni <- read_excel("data\\raw\\indicadorAids_dados.xlsx") #variável resposta
df_cod <- read_excel('data\\raw\\indicadorAIDS_codigos.xlsx') #Variável auxiliar

ufs <- df_cod %>%
  dplyr::select( #Selecionando as seguintes colunas
    ibge_code = 'Código', #Código de Cada Município
    uf = 'Unidade da Federação (SIGLA)', #Estado
    regiao = 'Região' #Região
  )

hiv_2024 <- df_muni %>%
  dplyr::select( #Selecionando apenas as seguintes colunas
    ibge_code = "Código", #Código de Cada Município
    city_name = "Nome Município", #Nome do Município
    new_cases_2024 = 'Casos 2024' #Número de Novas Notificações/Casos de HIV
  ) %>% left_join(ufs, by = 'ibge_code') %>% #Unindo por Código de cada município (tabela com informação regional)
  mutate(ibge_code=as.character(ibge_code)) #Transformando o Código em String

hiv_2024 <- hiv_2024 %>%
  relocate(new_cases_2024, .after = last_col()) %>% #Colocando a variável resposta como ultima
  dplyr::select(code_ibge=ibge_code, #selecionando as colunas principais: codigo ibge, nome da cidade e
                city_name = city_name, #numero de casos de HIV
                new_cases_2024=new_cases_2024)

head(hiv_2024) 


pop_sidra=read_csv("data\\raw\\pop_data.csv") #Dados de totais populacionais

pop_clean <- pop_sidra %>%
  dplyr::select( #Selecionando as colunas 
    code_ibge_7 = `Município (Código)`, #Codigo IBGE com digito de validação
    pop_total = Valor  #Quantidade total da população da cidade
  ) %>%
  mutate(code_ibge = substr(code_ibge_7, 1, 6)) %>% #Retirando o digito de validação do código do IBGE
  dplyr::select(code_ibge=`code_ibge`, #Selecionando apenas o novo código IBGE e os totais
                pop_total=`pop_total`)

head(pop_clean)


cnes = read_parquet("data/raw/cnes_st_data.parquet") #Dados de unidades de saúde

health_units <- cnes %>%
  mutate(
    is_sus = as.character(VINC_SUS) == "1", #unidades da rede publica (SUS)
    tp = as.character(TP_UNID) #Tipo
  ) %>%
  group_by(CODUFMUN) %>% #agrupando por cidade
  summarise(
    ubs_sus = sum(tp %in% c("01", "02") & is_sus, na.rm = TRUE), #Unidades basicas de saude
    hospitals_sus = sum(tp %in% c("05", "07") & is_sus, na.rm = TRUE), #hospitais não privados
    sadt_sus = sum(tp == "39" & is_sus, na.rm = TRUE), #Unidade de Apoio Diagnose e Terapia
    spec_clinics_sus = sum(tp == "36" & is_sus, na.rm = TRUE) #Clínicas especializadas
  ) %>%
    mutate(code_ibge = substr(as.character(CODUFMUN), 1, 6) #retirando o digito de validação
  )%>%
  dplyr::select(code_ibge, ubs_sus, hospitals_sus, sadt_sus, spec_clinics_sus) #devido a presença de NANs
#mudança serão aplicadas na tabela final

head(health_units)

cnes_sr = read_parquet("data/raw/cnes_sr_data.parquet") #Dados de serviços especializados

hiv_services <- cnes_sr %>%
  filter(as.character(SERV_ESP) == "106") %>% #Serviços de Atenção às DST/HIV/Aids
  group_by(CODUFMUN) %>%
  summarise(
    # n_distinct(CNES) evita contar o mesmo estabelecimento duas vezes
    n_hiv_facilities = n_distinct(CNES),
    n_cta = n_distinct(CNES[as.character(CLASS_SR) == "005"]), #CTA: centro de testagem e acompanhamento
    n_sae = n_distinct(CNES[as.character(CLASS_SR) == "001"]) #SAE: serviço de atendimento especializado
  ) %>%
  rename(code_ibge = CODUFMUN) %>%
  mutate(has_cta_sae = 1, #indicadora de presença de CTAs e SAEs
         code_ibge = substr(as.character(code_ibge), 1, 6))%>% #retirando o digito de validação
  dplyr::select(code_ibge, n_hiv_facilities, n_cta, n_sae, has_cta_sae) #selecionando as colunas de interesse


lit_rate_raw = read_csv("data\\raw\\literacy_data.csv")

lit_rate = lit_rate_raw %>%
  dplyr::select(code_ibge=`Município (Código)`, #selecionando as colunas de interesse: codigo do municipio
                lit_ratio=`Valor`) %>% #porcentagem x 100 de pessoas alfabetizadas
  mutate(lit_ratio = lit_ratio/100, #mudando a porcentagem para a escala entre 0-1
         code_ibge = as.character(code_ibge), #mudando o codigo ibge para string
         code_ibge = substr(code_ibge, 1, 6)) #retirando o digito de validação do codigo

head(lit_rate)


cad_unico_raw <- read.csv("data\\raw\\cadunico_data.csv") #Variável Cadastros no CadUnico


cad_unc <- cad_unico_raw %>%
  group_by(codigo_ibge) %>% #grupando por cidade
  summarise(
    avg_cadun_registers = mean(cadun_qtd_pessoas_cadastradas_i) #calculando a média anual de pessoas cadastradas
  ) %>% #para aliviar o sobrecadastramento
  mutate(
    code_ibge = as.character(codigo_ibge), #Mudando o code_ibge para string
    code_ibge = substr(code_ibge, 1, 6) #Retirando o digito de validação do código ibge
  ) %>%
  left_join(pop_clean, by = "code_ibge") %>% #Utilizando o total populacional
  mutate(
    cadun_ratio = pmin(avg_cadun_registers / pop_total,1.0) #pmin(avg_cadun_registers / pop_total,1.0) #calculando a proporção de registros no cadunico
  ) %>% # setando o maxímo para 1
  dplyr::select(code_ibge, cadun_ratio) #selecionando apenas as colunas de interesse: codigo ibge e a razão de registros no CadUnico

#cat(sum(cad_unc[,2]==1)) >>>58 (58 cidades com todos residentes com cadunico ou sobrecadastramento)



aps_coverage_raw <- read_xlsx("data\\raw\\cobertura-aps.xlsx") #Variável Cobertura APS (Atenção Primária a Saúde)


aps_cover = aps_coverage_raw %>%
  dplyr::select(
    code_ibge=`Código IBGE`, #selecionando apenas as colunas de interesse: codigo ibge e
    aps_coverage = `Cobertura APS`#a cobertura potencial do APS (atenção primária da saúde)
  )

pib_raw = read_excel('data\\raw\\pib_per_municipality.xlsx') #Variável PIB per Capita (Municipio)

pib = pib_raw %>%
  mutate(year = as.numeric(Ano), #Transformar ano em numero
         code_ibge = as.character(`Código do Município`), #transformar codigo ibge em string
         code_ibge = substr(code_ibge,1,6))%>% #retirando o digito de validação do codigo ibge
  group_by(code_ibge) %>% #agrupando por cidade
  slice_max(order_by = year, n=1, with_ties = F) %>% #pegando informação do maior ano
  ungroup() %>%
  dplyr::select(code_ibge=code_ibge, #selecionando apenas as variaveis de interesse
         pib_per_capita = `Produto Interno Bruto per capita, \r\na preços correntes\r\n(R$ 1,00)`)

avg_study_raw = read_excel('data\\raw\\average_years_of_study.xlsx') #Variável Número médio de anos de estudo

avg_study = avg_study_raw %>% 
  mutate(code_ibge=as.character(Codigo), #transformando codigo ibge em string
         code_ibge=substr(code_ibge,1,6)) %>% #retirando o digito de validação do código ibge
  dplyr::select(code_ibge=code_ibge, #selecionando as variáveis de interesse
         avg_years_study=`Anos de Estudo Médio`)


people_in_bf_raw = read.csv('data\\raw\\people_in_bolsa_familia.csv',fileEncoding = 'latin1') #Número de pessoas inscritas no BF

bf_data=people_in_bf_raw %>% 
  mutate(ano=as.Date(paste0('01/',Referência),format="%d/%m/%Y"), #transformar em objeto data
         code_ibge=as.character(Código)) %>% #transformar codigo ibge em string
  group_by(Código) %>%
  slice_max(order_by = ano, n = 1, with_ties = FALSE) %>% #selecionar a data mais atual (até 2024)
  ungroup() %>%
  dplyr::select(code_ibge = code_ibge,
         bf_people = `Pessoas.beneficiárias.no.PBF..a.partir.de.Mar.2023.`)%>% #selecionando as colunas de interesse
  left_join(pop_clean, by = "code_ibge") %>% #Utilizando o total populacional
  mutate(bf_ratio = pmin(bf_people/pop_total,1.0)) %>% #Retirando a proporção de pessoas no Bolsa Familia
  dplyr::select(code_ibge = code_ibge, #selecionando as colunas de interesse
         bf_ratio=bf_ratio)

gini_df_raw = read.csv('data\\raw\\ginibr.csv',sep=';',fileEncoding = 'latin1') #Índice de Gini (2010)

gini_df <- gini_df_raw %>%
  mutate(code_ibge = substr(Município,1,6), #Transformar codigo ibge (digito de validação)
         year_2010 = sub(',','.',X2010...))%>%
  mutate(year_2010 = (gsub(',','0',year_2010)))%>% #tratando dados
  mutate(year_2010 = as.numeric(year_2010))%>%
  dplyr::select(code_ibge=code_ibge,  #selecionando colunas de interesse
         gini_ind = year_2010)

regions_raw = read_xlsx("data\\raw\\regioes_geograficas_composicao_por_municipios_2017_20180911.xlsx") #Variável de Região Geográfica

regions_df = data.frame(
  code_ibge = (substr(regions_raw$CD_GEOCODI,1,6)), #Tranformar codigo ibge (digito de validação)
  rgi = as.factor(regions_raw$cod_rgi), #transformando codigo de regiao imediata em factor
  rgint = as.factor(regions_raw$cod_rgint) #transformando codigo de regiao intermediaria em factor
)

city_inf_raw = read_xlsx("data\\raw\\REGIC2018_Municipios_Hierarquia_e_regiao.xlsx") #Variável de Hierarquia das cidades (Urban Hubs)

city_inf_df <- city_inf_raw %>%
  mutate(code_ibge = (substr(codmun,1,6)), #tranformar codigo ibge (digito de validação)
         red_hier=as.factor(substr(`Hierarquia - grupo`,1,1)), #Grupo hierarquíco da cidade primário
         full_hier=as.factor(substr(`Hierarquia 3`,1,2)), #grupo hierarquíco da cidade completo
         arranjo=as.factor(`Categoria`)) %>% #indicadora = arranjo populacional
  dplyr::select(code_ibge=code_ibge, #selecionando as colunas de interesse
         red_hier=red_hier,
         full_hier=full_hier,
         is_arranjo=arranjo)%>%  #outras possiveis covariaveis de interesse
  mutate(is_metro = as.factor(ifelse(red_hier==1,1,0)), #indicadora = metropole
         is_regcap = as.factor(ifelse(red_hier==2,1,0)), #indicadora = capital regional
         is_big = as.factor(ifelse(red_hier %in% c(1,2),1,0)) #indicadora = (metropole ou capital regional)
         )


muni_spatial <- st_read("data\\raw\\BR_Municipios_2025\\BR_Municipios_2025.shp") #Malha Municipal Digital - MMD (teste de autocorrelação espacial)
muni_centroids <- st_centroid(muni_spatial) #centróides de cada cidade
coords <- st_coordinates(muni_centroids) #coordenadas dos centróides
muni_spatial$area_km2 <- as.numeric(st_area(muni_spatial)) / 1000000 #Area da cidade (km²)


df_coords <- data.frame(
  code_ibge = muni_spatial$CD_MUN, #codigo ibge
  longitude = coords[, "X"], #longitude (análise espacial)
  latitude = coords[, "Y"] #latitude (análise espacial)
) %>%
  mutate(code_ibge = substr(code_ibge,1,6))%>% #transformação do codigo ibge (digito de validação)
  mutate(code_state=as.factor(str_sub(code_ibge, 1, 2))) #variável estado do Brasil

area_df = muni_spatial[c(1,17)] %>%
  mutate(code_ibge=(substr(CD_MUN,1,6)))%>%
  dplyr::select(code_ibge=code_ibge, area_km2=area_km2)%>%
  st_drop_geometry()

ep_raw <- read_parquet("data/raw/cnes_ep_data.parquet")

cnes_ep_mun <- ep_raw %>%
  distinct() %>%
  mutate(
    cod_mun6     = substr(trimws(CODUFMUN), 1, 6),
    tipo_num     = suppressWarnings(as.integer(trimws(TIPO_EQP))),
    dt_desat_num = suppressWarnings(as.integer(trimws(DT_DESAT)))
  ) %>%
  filter(
    trimws(TP_DESAT) == "0" | is.na(dt_desat_num) | dt_desat_num > 202312L,
    tipo_num %in% c(70L, 76L)
  ) %>%
  summarise(
    aps_teams_2023 = n_distinct(IDEQUIPE),
    esf_teams_2023 = n_distinct(IDEQUIPE[tipo_num == 70L]),
    eap_teams_2023 = n_distinct(IDEQUIPE[tipo_num == 76L]),
    .by = cod_mun6
  )

sr_raw = ep_raw <- read_parquet("data/raw/cnes_sr_data.parquet")

cnes_sr_mun <- sr_raw %>%
  distinct() %>%
  mutate(
    cod_mun6 = substr(trimws(CODUFMUN), 1, 6),
    serv_num = suppressWarnings(as.integer(trimws(SERV_ESP))),
    class_num = suppressWarnings(as.integer(trimws(CLASS_SR)))
  ) %>%
  filter(serv_num == 106L) %>%
  summarise(
    udm_units_2023   = n_distinct(CNES[class_num == 5L]),
    has_udm_2023     = as.integer(udm_units_2023 > 0),
    hiv_sr_units_all = n_distinct(CNES),
    .by = cod_mun6
  )

sia_raw <- read_parquet("data/raw/sia_hiv_2023_2024.parquet")

sia_mun <- sia_raw %>%
  mutate(
    tipo = case_when(
      proc_id %in% c("0214010058", "0214010040") ~ "hiv_tests",
      proc_id %in% c("0301010439", "0301010447") ~ "prep_cons"
    )
  ) %>%
  summarise(qtd = sum(qtd, na.rm = TRUE), .by = c(cod_mun6, ano, tipo)) %>%
  pivot_wider(
    names_from = c(tipo, ano),
    values_from = qtd,
    values_fill = 0
  )

df = hiv_2024 %>% #Juntando todos os dados por código ibge (cidade)
  left_join(pop_clean,by='code_ibge') %>%
  left_join(df_coords,by='code_ibge') %>%
  left_join(lit_rate,by='code_ibge') %>%
  left_join(cad_unc,by='code_ibge') %>%
  left_join(aps_cover,by='code_ibge') %>%
  left_join(pib,by='code_ibge') %>%
  left_join(area_df,by='code_ibge')%>%
  left_join(avg_study,by='code_ibge')%>%
  left_join(bf_data,by='code_ibge') %>%
  left_join(city_inf_df,by='code_ibge') %>%
  left_join(regions_df,by='code_ibge') %>%
  left_join(gini_df,by='code_ibge')%>%
  group_by(rgint)%>%  #gini de 2010 (cidades novas sem gini) atribuir média dos grupos intermediarios
  mutate(
    gini = ifelse(is.na(gini_ind), 
                  mean(gini_ind, na.rm = TRUE), 
                  gini_ind)
  ) %>%
  ungroup() %>%
  drop_na() #Retirando as cidades que não possuem todas informações

df$pop_density <- df$pop_total / df$area_km2 #densidade populacional (hab./km²)

df <- df %>%
  left_join(health_units, by = "code_ibge") %>%
  left_join(hiv_services, by = "code_ibge") %>%
  mutate(
    across(
      c(ubs_sus, hospitals_sus, sadt_sus, spec_clinics_sus,
        n_hiv_facilities, n_cta, n_sae, has_cta_sae),
      ~ replace_na(.x, 0)
    ),
    # 3. Calcula as taxas por 10 mil habitantes usando o pop_total já existente no df
    ubs_per_10k          = ubs_sus * 10000 / pop_total,
    hospitals_per_10k    = hospitals_sus * 10000 / pop_total,
    sadt_per_10k         = sadt_sus * 10000 / pop_total,
    has_spec_sus         = ifelse(spec_clinics_sus > 0, 1, 0),
    hiv_services_per_10k = n_hiv_facilities * 10000 / pop_total
  ) 



df <- df %>%
  left_join(cnes_ep_mun, by = c('code_ibge'="cod_mun6")) %>%
  left_join(cnes_sr_mun, by = c('code_ibge'="cod_mun6")) %>%
  left_join(sia_mun,     by = c('code_ibge'="cod_mun6")) %>%
  mutate(
    across(
      c(aps_teams_2023, esf_teams_2023, eap_teams_2023,
        udm_units_2023, has_udm_2023, hiv_sr_units_all,
        starts_with("hiv_tests_")),
      ~ coalesce(., 0)
    ),
    aps_teams_per_10k     = (aps_teams_2023 / pop_total) * 1e4,
    esf_teams_per_10k     = (esf_teams_2023 / pop_total) * 1e4,
    udm_per_10k           = (udm_units_2023 / pop_total) * 1e4,
    hiv_tests_2023_per10k = (hiv_tests_2023 / pop_total) * 1e4,
    hiv_tests_2024_per10k = (hiv_tests_2024 / pop_total) * 1e4
  )



saveRDS(df,"data\\processed\\full_df.rds") #exportando os dados processados

#dim(df)  #>>> 5563 36  | 5563 cidades

