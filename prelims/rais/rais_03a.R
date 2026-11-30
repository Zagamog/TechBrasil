###############################################################################
# rais_03a.R
#
# PROPAG / Belém ECD — Preparação de Dados
# Agregação RAIS por CNAE Seção × Geografia × Demografia (formal employment)
#
# USO: Análise setorial de emprego formal por geografia (Brasil/Região/UF/Muni)
#      e demografia (sexo, faixa_etaria, raca_cor).
#      Será combinado com PNAD-C (informal) em script posterior.
#
# OBJETIVO:
#   Para cada ano (2023, 2024, 2025), produzir UM arquivo long-format
#   com vínculos ativos agregados por:
#     - geo_level ∈ {brasil, regiao, uf, municipio}
#     - geo_code (BR / N,NE,CO,SE,S / SG_UF / CO_MUN6)
#     - sexo (1=M, 2=F)
#     - faixa_etaria (7 brackets)
#     - raca_cor (códigos IBGE 1,2,4,6,8,9,-1)
#     - cnae_secao (A-U, derivado de cnae_subclasse)
#     - wbg_sector (5 setores WBG + "Not mapped", roll-up de cnae_secao)
#
# DIFERENÇA vs rais_02a.R / rais_02b.R:
#   rais_02a.R: agrega CBO × UF (sem demog, sem CNAE)
#   rais_02b.R: agrega CBO × UF × demog (sem CNAE)
#   rais_03a.R: agrega CNAE × geografia × demog (SEM CBO) — foco setorial
#
# WBG SECTOR MAPPING (CNAE Seção → 5 setores):
#   A         → Agribusiness
#   B, C      → Manufacturing
#   D, E, F, H → Energy & Infrastructure
#   I, R      → Tourism
#   Q         → Healthcare
#   outros    → Not mapped (G, J, K, L, M, N, O, P, S, T, U)
#
# CNAE SEÇÃO DERIVATION (primeiros 2 dígitos do cnae_subclasse):
#   01-03 → A    35    → D    49-53 → H    68    → L    84    → O    94-96 → S
#   05-09 → B    36-39 → E    55-56 → I    69-75 → M    85    → P    97-98 → T
#   10-33 → C    41-43 → F    58-63 → J    77-82 → N    86-88 → Q    99    → U
#                45-47 → G    64-66 → K                 90-93 → R
#
# INSUMOS:
#   LOCAL (de rais_01a.R — 9 colunas, incluindo cnae_subclasse):
#     working/rais/2023/rais2023.rda
#     working/rais/2024/rais2024.rda
#     working/rais/2025/rais2025.rda
#
# SAÍDAS (S3 e local):
#   working/rais/rais_geo_demog_sector{YY}.rda  (long format, all 4 geo levels)
#   working/lookup/wbg_sector_lookup.rda        (21 CNAE seções → 5 WBG sectors + Not mapped)
#
# DEPENDÊNCIAS: dplyr, aws.s3, dotenv
###############################################################################

library(dplyr)
library(aws.s3)
library(dotenv)

###############################################################################
# CONFIGURAÇÃO
###############################################################################

dotenv::load_dot_env()
S3_BUCKET <- "techbrazildata"

# NOTA: O diretório de trabalho deve ser a raiz do projeto
#   setwd("D:/Country/Brazil/TechBrazil")

ANOS    <- c(2023, 2024, 2025)
SUFIXOS <- c("23", "24", "25")

# Faixas etárias (7 brackets) — mesmas usadas em rais_02b.R
FAIXA_BREAKS <- c(10, 18, 25, 35, 45, 55, 65, 101)
FAIXA_LABELS <- c("10-17", "18-24", "25-34", "35-44", "45-54", "55-64", "65+")

###############################################################################
# FUNÇÕES DE SINCRONIZAÇÃO S3
###############################################################################

conteudo_identico_s3 <- function(caminho_local, s3_key, bucket) {
  tryCatch({
    md5_local <- tools::md5sum(caminho_local)
    info <- suppressMessages(head_object(object = s3_key, bucket = bucket))
    etag_s3 <- gsub('"', '', attr(info, "etag"))
    return(unname(md5_local) == etag_s3)
  }, error = function(e) return(FALSE))
}

upload_s3_se_diferente <- function(caminho_local, s3_key, bucket) {
  identico <- tryCatch(
    conteudo_identico_s3(caminho_local, s3_key, bucket),
    error = function(e) FALSE
  )
  if (isTRUE(identico)) {
    message(">> Upload dispensado (idêntico): ", s3_key)
    return(invisible(FALSE))
  }
  tryCatch({
    put_object(file = caminho_local, object = s3_key, bucket = bucket)
    message(">> Upload ao S3 concluído: ", s3_key)
    return(invisible(TRUE))
  }, error = function(e) {
    message(">> Erro no upload: ", e$message)
    return(invisible(FALSE))
  })
}

rda_valido <- function(caminho) {
  if (!file.exists(caminho)) return(FALSE)
  tryCatch({
    load(caminho, envir = new.env())
    TRUE
  }, error = function(e) {
    file.remove(caminho)
    FALSE
  })
}

###############################################################################
# PASSO 0: CONSTRUIR LOOKUP CNAE SEÇÃO → WBG SECTOR
###############################################################################

message("=== PASSO 0: Lookup WBG Sector ===")

# Mapeamento de Divisão CNAE 2.0 (primeiros 2 dígitos) → Seção (A-U)
# Cobre todos os ranges oficiais do IBGE
divisao_to_secao <- function(div2) {
  div <- as.integer(div2)
  case_when(
    div %in% 1:3   ~ "A",
    div %in% 5:9   ~ "B",
    div %in% 10:33 ~ "C",
    div == 35      ~ "D",
    div %in% 36:39 ~ "E",
    div %in% 41:43 ~ "F",
    div %in% 45:47 ~ "G",
    div %in% 49:53 ~ "H",
    div %in% 55:56 ~ "I",
    div %in% 58:63 ~ "J",
    div %in% 64:66 ~ "K",
    div == 68      ~ "L",
    div %in% 69:75 ~ "M",
    div %in% 77:82 ~ "N",
    div == 84      ~ "O",
    div == 85      ~ "P",
    div %in% 86:88 ~ "Q",
    div %in% 90:93 ~ "R",
    div %in% 94:96 ~ "S",
    div %in% 97:98 ~ "T",
    div == 99      ~ "U",
    TRUE           ~ NA_character_
  )
}

# Mapeamento Seção → WBG Sector
wbg_sector_lookup <- tibble(
  cnae_secao = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K",
                 "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U"),
  cnae_secao_desc = c(
    "Agricultura, pecuária, silvicultura, pesca",
    "Indústrias extrativas",
    "Indústrias de transformação",
    "Eletricidade e gás",
    "Água, esgoto, atividades de gestão de resíduos",
    "Construção",
    "Comércio; reparação de veículos",
    "Transporte, armazenagem e correio",
    "Alojamento e alimentação",
    "Informação e comunicação",
    "Atividades financeiras e de seguros",
    "Atividades imobiliárias",
    "Atividades profissionais, científicas e técnicas",
    "Atividades administrativas e serviços complementares",
    "Administração pública, defesa e seguridade social",
    "Educação",
    "Saúde humana e serviços sociais",
    "Artes, cultura, esporte e recreação",
    "Outras atividades de serviços",
    "Serviços domésticos",
    "Organismos internacionais"
  ),
  wbg_sector = c(
    "Agribusiness",         # A
    "Manufacturing",        # B
    "Manufacturing",        # C
    "Energy & Infra",       # D
    "Energy & Infra",       # E
    "Energy & Infra",       # F
    "Not mapped",           # G
    "Energy & Infra",       # H
    "Tourism",              # I
    "Not mapped",           # J
    "Not mapped",           # K
    "Not mapped",           # L
    "Not mapped",           # M
    "Not mapped",           # N
    "Not mapped",           # O
    "Not mapped",           # P (Education — human capital pillar)
    "Healthcare",           # Q
    "Tourism",              # R
    "Not mapped",           # S
    "Not mapped",           # T
    "Not mapped"            # U
  )
)

# Salvar lookup
dir.create("working/lookup", recursive = TRUE, showWarnings = FALSE)
save(wbg_sector_lookup, file = "working/lookup/wbg_sector_lookup.rda")
upload_s3_se_diferente("working/lookup/wbg_sector_lookup.rda",
                       "working/lookup/wbg_sector_lookup.rda", S3_BUCKET)

message(">> wbg_sector_lookup: ", nrow(wbg_sector_lookup), " seções")

###############################################################################
# PASSO 0B: MAPEAMENTO UF → REGIÃO IBGE
###############################################################################

# 5 regiões IBGE
uf_to_regiao <- tibble(
  SG_UF = c("AC", "AM", "AP", "PA", "RO", "RR", "TO",                          # Norte
            "AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE",              # Nordeste
            "DF", "GO", "MS", "MT",                                            # Centro-Oeste
            "ES", "MG", "RJ", "SP",                                            # Sudeste
            "PR", "RS", "SC"),                                                 # Sul
  cod_regiao = c(rep("N",  7), rep("NE", 9), rep("CO", 4),
                 rep("SE", 4), rep("S",  3)),
  nm_regiao  = c(rep("Norte",         7),
                 rep("Nordeste",      9),
                 rep("Centro-Oeste",  4),
                 rep("Sudeste",       4),
                 rep("Sul",           3))
)

###############################################################################
# PROCESSAMENTO POR ANO
###############################################################################

for (i in seq_along(ANOS)) {
  
  ano <- ANOS[i]
  suf <- SUFIXOS[i]
  
  message("\n", strrep("=", 60))
  message("=== RAIS ", ano, " — Agregação CNAE × GEO × DEMOG ===")
  message(strrep("=", 60))
  
  nome_saida  <- paste0("rais_geo_demog_sector", suf)
  local_saida <- file.path("working/rais", paste0(nome_saida, ".rda"))
  s3_saida    <- paste0("working/rais/", nome_saida, ".rda")
  
  # Pular se já existe
  if (rda_valido(local_saida)) {
    message(">> Saída já existe para ", ano, " — verificando S3")
    upload_s3_se_diferente(local_saida, s3_saida, S3_BUCKET)
    next
  }
  
  ###############################################
  # CARREGAR MICRODATA
  ###############################################
  
  rais_arquivo <- file.path("working/rais",
                            as.character(ano), paste0("rais", ano, ".rda"))
  
  if (!file.exists(rais_arquivo)) {
    message(">> ERRO: Arquivo não encontrado: ", rais_arquivo)
    message(">> Execute rais_01a.R primeiro")
    next
  }
  
  message(">> Carregando: ", rais_arquivo)
  load(rais_arquivo)  # → rais{ano}
  rais_raw <- get(paste0("rais", ano))
  rm(list = paste0("rais", ano))
  message(">> Vínculos carregados: ", format(nrow(rais_raw), big.mark = "."))
  
  # Verificar pré-requisitos
  cols_necessarias <- c("vinculos", "sexo", "idade", "raca_cor",
                        "cnae_subclasse", "CO_MUN6", "NM_MUN", "SG_UF", "NM_UF")
  faltantes <- setdiff(cols_necessarias, names(rais_raw))
  if (length(faltantes) > 0) {
    message(">> ERRO: Colunas faltantes: ", paste(faltantes, collapse = ", "))
    message(">> Rerodar rais_01a.R (versão 9-colunas) antes de rais_03a.R")
    next
  }
  
  ###############################################
  # FILTROS E DERIVAÇÕES
  ###############################################
  
  # Filtrar para vínculos ATIVOS em 31/12
  n_pre <- nrow(rais_raw)
  rais_raw <- rais_raw[rais_raw$vinculos == 1, ]
  message(">> Filtrado para ativos 31/12: ", format(nrow(rais_raw), big.mark = "."),
          " (de ", format(n_pre, big.mark = "."), ")")
  
  # Filtrar sem UF (CO_MUN6 não casou com IBGE)
  n_sem_geo <- sum(is.na(rais_raw$SG_UF))
  if (n_sem_geo > 0) {
    rais_raw <- rais_raw[!is.na(rais_raw$SG_UF), ]
    message(">> Removidos ", format(n_sem_geo, big.mark = "."),
            " sem UF (CO_MUN6 não no IBGE)")
  }
  
  # Filtrar sexo inválido
  n_sexo_inv <- sum(!(rais_raw$sexo %in% c(1, 2)))
  if (n_sexo_inv > 0) {
    rais_raw <- rais_raw[rais_raw$sexo %in% c(1, 2), ]
    message(">> Removidos ", format(n_sexo_inv, big.mark = "."), " com sexo inválido")
  }
  
  # Filtrar idade inválida
  n_idade_inv <- sum(is.na(rais_raw$idade) |
                       rais_raw$idade < 10 | rais_raw$idade > 100)
  if (n_idade_inv > 0) {
    rais_raw <- rais_raw[!is.na(rais_raw$idade) &
                           rais_raw$idade >= 10 & rais_raw$idade <= 100, ]
    message(">> Removidos ", format(n_idade_inv, big.mark = "."), " com idade inválida")
  }
  
  # Derivar faixa_etaria
  rais_raw$faixa_etaria <- cut(rais_raw$idade,
                               breaks = FAIXA_BREAKS, labels = FAIXA_LABELS,
                               right = FALSE, ordered_result = TRUE,
                               include.lowest = FALSE)
  
  # Derivar cnae_secao (primeiros 2 dígitos do cnae_subclasse)
  # NOTA: fread em rais_01a.R auto-detecta como numérico e strippa zeros à
  # esquerda. Repad para 7 dígitos antes de extrair os 2 primeiros (que
  # correspondem à Divisão CNAE, base para mapear Seção A-U). Sem este pad,
  # códigos da Seção A (Agricultura, 01101–03002) ficariam como 6 dígitos
  # "111301" e seriam erroneamente mapeados para Seção C (10-33 = Manufatura).
  #
  # NOTA 2025: O arquivo RAIS 2025 (SP, MG_ES_RJ, NORDESTE) traz cnae_subclasse
  # encapsulado em aspas literais, ex: "\" 4712100\"" — possivelmente devido a
  # quoting redundante nos arquivos brutos do MTE. Limpamos aspas e espaços
  # antes do padding. 2023 e 2024 estão limpos; o gsub é no-op para eles.
  cnae_clean  <- gsub('[" ]', '', rais_raw$cnae_subclasse)
  cnae_padded <- formatC(cnae_clean, width = 7, flag = "0", format = "s")
  rais_raw$cnae_secao <- divisao_to_secao(substr(cnae_padded, 1, 2))
  rm(cnae_clean, cnae_padded)
  n_secao_na <- sum(is.na(rais_raw$cnae_secao))
  if (n_secao_na > 0) {
    message(">> ", format(n_secao_na, big.mark = "."),
            " vínculos com cnae_subclasse não mapeável → seção NA")
  }
  
  # Juntar wbg_sector
  rais_raw <- rais_raw %>%
    left_join(wbg_sector_lookup %>% select(cnae_secao, wbg_sector),
              by = "cnae_secao")
  
  # Juntar região
  rais_raw <- rais_raw %>%
    left_join(uf_to_regiao, by = "SG_UF")
  
  message(">> Vínculos após filtros e derivações: ",
          format(nrow(rais_raw), big.mark = "."))
  
  ###############################################
  # AGREGAÇÕES POR NÍVEL GEOGRÁFICO
  ###############################################
  
  # As 4 dimensões demográficas+setoriais que se repetem em todos os níveis
  dims_demog <- c("sexo", "faixa_etaria", "raca_cor", "cnae_secao", "wbg_sector")
  
  message("=== Agregação BRASIL ===")
  agg_brasil <- rais_raw %>%
    group_by(across(all_of(dims_demog))) %>%
    summarise(vinculos = n(), .groups = "drop") %>%
    mutate(geo_level = "brasil",
           geo_code  = "BR",
           geo_name  = "Brasil") %>%
    select(geo_level, geo_code, geo_name, all_of(dims_demog), vinculos)
  message(">> ", format(nrow(agg_brasil), big.mark = "."), " linhas")
  
  message("=== Agregação REGIÃO ===")
  agg_regiao <- rais_raw %>%
    group_by(cod_regiao, nm_regiao, across(all_of(dims_demog))) %>%
    summarise(vinculos = n(), .groups = "drop") %>%
    mutate(geo_level = "regiao") %>%
    rename(geo_code = cod_regiao, geo_name = nm_regiao) %>%
    select(geo_level, geo_code, geo_name, all_of(dims_demog), vinculos)
  message(">> ", format(nrow(agg_regiao), big.mark = "."), " linhas")
  
  message("=== Agregação UF ===")
  agg_uf <- rais_raw %>%
    group_by(SG_UF, NM_UF, across(all_of(dims_demog))) %>%
    summarise(vinculos = n(), .groups = "drop") %>%
    mutate(geo_level = "uf") %>%
    rename(geo_code = SG_UF, geo_name = NM_UF) %>%
    select(geo_level, geo_code, geo_name, all_of(dims_demog), vinculos)
  message(">> ", format(nrow(agg_uf), big.mark = "."), " linhas")
  
  message("=== Agregação MUNICÍPIO ===")
  agg_mun <- rais_raw %>%
    group_by(CO_MUN6, NM_MUN, across(all_of(dims_demog))) %>%
    summarise(vinculos = n(), .groups = "drop") %>%
    mutate(geo_level = "municipio",
           geo_code  = as.character(CO_MUN6)) %>%
    rename(geo_name = NM_MUN) %>%
    select(geo_level, geo_code, geo_name, all_of(dims_demog), vinculos)
  message(">> ", format(nrow(agg_mun), big.mark = "."), " linhas")
  
  ###############################################
  # COMBINAR E SALVAR
  ###############################################
  
  rais_geo_demog_sector <- bind_rows(agg_brasil, agg_regiao, agg_uf, agg_mun)
  
  # Adicionar ano explicitamente (útil quando se empilha múltiplos anos)
  rais_geo_demog_sector$ano <- ano
  rais_geo_demog_sector <- rais_geo_demog_sector %>%
    select(ano, geo_level, geo_code, geo_name, all_of(dims_demog), vinculos)
  
  message("\n>> Total linhas long-format: ",
          format(nrow(rais_geo_demog_sector), big.mark = "."))
  message(">> Total vínculos (deve ser ~4x soma de Brasil, uma vez por nível): ",
          format(sum(rais_geo_demog_sector$vinculos), big.mark = "."))
  
  # Salvar
  assign(nome_saida, rais_geo_demog_sector)
  save(list = nome_saida, file = local_saida)
  message(">> Salvo: ", local_saida)
  upload_s3_se_diferente(local_saida, s3_saida, S3_BUCKET)
  
  ###############################################
  # VALIDAÇÃO
  ###############################################
  
  message("\n>> Validação RAIS ", ano, ":")
  
  # Total Brasil (todos os setores)
  total_br <- sum(rais_geo_demog_sector$vinculos[
    rais_geo_demog_sector$geo_level == "brasil"])
  message(">> Total Brasil (todos setores): ", format(total_br, big.mark = "."))
  
  # Por WBG sector — Brasil
  wbg_br <- rais_geo_demog_sector %>%
    filter(geo_level == "brasil") %>%
    group_by(wbg_sector) %>%
    summarise(v = sum(vinculos), .groups = "drop") %>%
    arrange(desc(v))
  
  message(">> Distribuição WBG Sector (Brasil):")
  for (j in seq_len(nrow(wbg_br))) {
    pct <- round(wbg_br$v[j] / total_br * 100, 1)
    message("     ", sprintf("%-18s", wbg_br$wbg_sector[j]), ": ",
            format(wbg_br$v[j], big.mark = "."), " (", pct, "%)")
  }
  
  # Belém (CO_MUN6 == 150140)
  belem_total <- sum(rais_geo_demog_sector$vinculos[
    rais_geo_demog_sector$geo_level == "municipio" &
      rais_geo_demog_sector$geo_code == "150140"])
  message(">> Total Belém (CO_MUN6=150140): ", format(belem_total, big.mark = "."))
  
  # Pará
  pa_total <- sum(rais_geo_demog_sector$vinculos[
    rais_geo_demog_sector$geo_level == "uf" &
      rais_geo_demog_sector$geo_code == "PA"])
  message(">> Total Pará (UF): ", format(pa_total, big.mark = "."))
  
  # Norte
  norte_total <- sum(rais_geo_demog_sector$vinculos[
    rais_geo_demog_sector$geo_level == "regiao" &
      rais_geo_demog_sector$geo_code == "N"])
  message(">> Total Norte (região): ", format(norte_total, big.mark = "."))
  
  # Limpar memória
  rm(rais_raw, rais_geo_demog_sector,
     agg_brasil, agg_regiao, agg_uf, agg_mun)
  rm(list = nome_saida)
  gc()
}

message("\n=== rais_03a.R concluído ===")