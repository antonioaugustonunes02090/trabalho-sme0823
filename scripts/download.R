#Antonio Augusto Nunes de Souza NUSP 15440698
# Download e exportação das bases de dados utilizadas no trabalho
rm(list=ls(all=T))
# --- 1. Carregamento de Pacotes ------------------------------------------------
# Manipulação e estruturação de dados
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(lubridate)

# Leitura e exportação de arquivos
library(readr)
library(readxl)
library(writexl)
library(arrow)
library(jsonlite)
library(read.dbc)

# Fontes de dados públicos e espaciais
library(microdatasus) # DATASUS (SINAN, CNES)
library(sidrar)       # IBGE / SIDRA
library(bigrquery)    # Base dos Dados (SIA-PA)
library(sf)           # Malhas territoriais e dados espaciais

# Análise exploratória
library(skimr)

# --- 2. Download das Bases Brutas (data/raw/) ---------------------------------
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

ufs <- c(
  "AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT",
  "PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO"
)


df_muni <- read_excel("data\\raw\\indicadorAids_dados.xlsx") #variável resposta
df_cod <- read_excel('data\\raw\\indicadorAIDS_codigos.xlsx') #variável auxiliar


pop_sidra <- get_sidra( #totais populacional
  x = 4714,         # ID do censo 2022
  variable = 93,    # variável população residente
  period = "2022",  # Período
  geo = "City"      # Por nível municipal
)
#pop_data = write_csv(pop_sidra,"data\\raw\\pop_data.csv") exportando os dados de totais populacionais

cnes <- fetch_datasus( #Variável Unidades CTA/SAE
  year_start = 2024, month_start = 12, #Quantidade no final do ano de 2024
  year_end = 2024, month_end = 12, #Quantidade no final do ano de 2024
  uf = "all", information_system = "CNES-ST" #
)

cnes_sr <- fetch_datasus(
  year_start = 2024, month_start = 12,
  year_end = 2024, month_end = 12,
  uf = "all", information_system = "CNES-SR"
)

write_parquet(cnes_sr,"data/raw/cnes_sr_data.parquet") #exportando os dados de serviços especializados
write_parquet(cnes,"data/raw/cnes_st_data.parquet") #exportando os dados de unidades de saúde

lit_rate_raw <- get_sidra(api = "/t/9543/n6/all/v/all/p/2022") #Variável de Contagem de Alfabetizados

#write_csv(lit_rate_raw,'data/raw/literacy_data.csv') exportando os dados de alfabetizados

cad_unico_raw <- read.csv("data\\raw\\\\cadunico_data.csv") #Variável Cadastros no CadUnico

aps_coverage_raw <- read_xlsx("data\\raw\\\\cobertura-aps.xlsx") #Variável Cobertura APS (Atenção Primária a Saúde)

pib = read_excel('data\\raw\\pib_per_municipality.xlsx') #Variável PIB per Capita (Municipio)

avg_study = read_excel('data\\raw\\average_years_of_study.xlsx') #Variável Número médio de anos de estudo

people_in_bf = read.csv('data\\raw\\people_in_bolsa_familia.csv',fileEncoding = 'latin1') #Número de pessoas inscritas no BF

muni_spatial <- st_read("data\\raw\\BR_Municipios_2025.shp") #Malha Municipal Digital - MMD (teste de autocorrelação espacial)

regions_br = read_xlsx("data\\raw\\regioes_geograficas_composicao_por_municipios_2017_20180911.xlsx") #Variável de Região Geográfica

gini_df = read.csv('data\\raw\\ginibr.csv',sep=';',fileEncoding = 'latin1') #Variável Índice de Gini

city_inf_df = read_xlsx("data\\raw\\REGIC2018_Municipios_Hierarquia_e_regiao.xlsx") #Variável de Hierarquia das cidades (Urban Hubs)

download_dbc_https <- function(subpath, filename, dest_dir = "data/dbc_cache") { #função auxiliadora pra baixar .dbc's
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE) #cria uma pasta cache para salvar os dbcs
  dest_file <- file.path(dest_dir, filename) #cria caminho local para salvar
  if (!file.exists(dest_file)) { #checa se ja foi baixado 
    url <- sprintf(
      "https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/%s/%s", #recolhe .dbc's do datasus
      subpath, filename
    )
    download.file(url, destfile = dest_file, mode = "wb", quiet = FALSE)
  }
  out <- read.dbc::read.dbc(dest_file) #lê o arquivo
  names(out) <- toupper(names(out)) #torna maisculo os nomes para evitar diferenças
  out %>% mutate(across(everything(), as.character)) #transforma tudo em texto (evitar crashes)
}


ep_raw <- map_dfr(ufs, function(uf) { #baixa as bases para cada UF/Estado
  d <- download_dbc_https("CNES/200508_/Dados/EP", sprintf("EP%s2312.dbc", uf)) #dados de equipe de atenção primaria
  d %>%
    dplyr::select(any_of(c("CODUFMUN", "CNES", "IDEQUIPE", "TIPO_EQP", "DT_DESAT", "TP_DESAT"))) 
})#extração info das equipes como data de desativação e tipo

write_parquet(ep_raw,"data/raw/cnes_ep_data.parquet")

sr_raw <- map_dfr(ufs, function(uf) { #baixa as bases para cada UF/Estado
  d <- download_dbc_https("CNES/200508_/Dados/SR", sprintf("SR%s2312.dbc", uf)) #dados de serviços especializados em HIV/AIDS
  d %>%
    dplyr::select(any_of(c("CODUFMUN", "CNES", "SERV_ESP", "CLASS_SR")))
}) #extração de info das instalações como tipo e subtipo

write_parquet(sr_raw,"data/raw/cnes_sr_data.parquet")

billing_id <- "hiv-incidence-br-modelling" #ID do google cloud para extração via bancodosdados (SQL)

#dados de testes rápidos HIV 

sql_sia <- "
SELECT
  ano,
  SUBSTR(CAST(id_municipio AS STRING), 1, 6) AS cod_mun6,
  LPAD(TRIM(CAST(id_processamento_ambulatorial AS STRING)), 10, '0') AS proc_id,
  SUM(CAST(quantidade_aprovada_procedimento AS INT64)) AS qtd
FROM `basedosdados.br_ms_sia.producao_ambulatorial`
WHERE ano IN (2023, 2024)
  AND TRIM(CAST(id_processamento_ambulatorial AS STRING)) IN (
    '0214010058', '0214010040', '0301010439', '0301010447',
    '214010058',  '214010040',  '301010439',  '301010447'
  )
GROUP BY ano, cod_mun6, proc_id
" #selecionando ano e tipo de processamento (teste de HIV (geral e gestantes)

sia_long <- bq_table_download(bq_project_query(billing_id, sql_sia)) #recolhendo os dados
#write_parquet(sia_long, "data/raw/sia_hiv_2023_2024.parquet") #exportando os dados (.parquet)



disp_raw <- read_parquet("data/raw/Disp_PrEP_2025.parquet")
user_raw <- read_parquet("data/raw/Banco_PrEP_2025.parquet")
#dados de disposições e usuarios de PrEP

pkgs <- c("glmmTMB", "DHARMa", "performance", "broom.mixed", "tidyverse", "spdep")
vers <- vapply(pkgs, function(p) as.character(packageVersion(p)), character(1))

cat(sprintf("R version : %s\n", R.version.string))
cat(sprintf("Platform  : %s\n", R.version$platform))
cat(sprintf("OS        : %s\n", sessionInfo()$running))
cat(sprintf("Packages  : %s\n", paste(paste0(names(vers), " ", vers), collapse = "; ")))