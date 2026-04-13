# ============================================================
# Replicação dados Ferreira, Leandro e Ribeiro  - Maria Fernanda Vieira
# Dados da PNAD 1982, PNADC 2022 e PNADC 2023
# ============================================================

# ============================================================================
# VERIFIABILITY DADOS DE 1982
# ============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
})

# -----------------------------
# CONFIGURAÇÕES
# -----------------------------
ARQUIVO_PNAD <- "PNAD82BR.txt"

APLICAR_FILTRO_RACA <- TRUE

# -----------------------------
# 1) LEITURA FIXED-WIDTH
# -----------------------------
colunas <- fwf_positions(
  start = c(1, 9, 11, 12, 13, 26, 38, 50, 53, 186, 234),
  end   = c(8,10, 11, 12, 16, 26, 40, 52, 55, 192, 234),
  col_names = c("V101","V10","V3","V5","V9991","V303","V805",
                "V503","V504","V600","V6302")
)

pnad82 <- read_fwf(
  file = ARQUIVO_PNAD,
  col_positions = colunas,
  col_types = cols(.default = col_character())
)

# -----------------------------
# 2) TIPAGEM (UMA ÚNICA VEZ)
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(
    V101  = as.numeric(V101),
    V5    = as.numeric(V5),
    V9991 = as.numeric(V9991),
    V303  = as.numeric(V303),
    V805  = as.numeric(V805),
    V503  = as.numeric(V503),
    V504  = as.numeric(V504),
    V600  = as.numeric(V600),
    V6302 = as.numeric(V6302)
  )

# -----------------------------
# 3) FILTRO COR/RAÇA (opcional)
# -----------------------------
if (APLICAR_FILTRO_RACA) {
  pnad82 <- pnad82 %>% filter(V6302 %in% c(1, 3, 5, 7))
}

# -----------------------------
# 4) SEXO x RAÇA (SexoRaca)
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(
    SexoRaca = case_when(
      V303 == 1 & V6302 %in% c(1, 7) ~ 1L,
      V303 == 3 & V6302 %in% c(1, 7) ~ 2L,
      V303 == 1 & V6302 %in% c(3, 5) ~ 3L,
      V303 == 3 & V6302 %in% c(3, 5) ~ 4L,
      TRUE ~ NA_integer_
    ),
    SexoRaca = factor(
      SexoRaca,
      levels = c(1,2,3,4),
      labels = c("Homem branco","Mulher branca","Homem negro","Mulher negra")
    )
  )

# -----------------------------
# 5) RENDA (m600) SEM MISSING
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(
    m600 = if_else(V600 != 9999999, V600, NA_real_)
  )

# -----------------------------
# 6) SETORES (flags Setor_*)
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(
    Setor_Adm_Pub = as.integer(V504 %in% c(711,712,713,714,715,716,717,721,722,723,724,725,726,727,801)),
    Setor_Saude   = as.integer(V504 %in% c(621,622,623,624)),
    Setor_Educacao= as.integer(V504 %in% c(631,632)),
    Setor_Serv_Adm= as.integer(V504 %in% c(
      451,452,453,461,462,463,464,481,482,551,552,571,572,573,
      574,575,576,577,578,581,582,583,584,585,589,610,611,612,
      613,614,615,616,617,618,619
    )),
    Setor_IndModerna = as.integer(V504 %in% c(110,120,130,140,180,200,201,210,220,230,290)),
    Setor_IndTradicional = as.integer(V504 %in% c(
      50,51,52,53,54,55,56,57,58,59,100,150,151,160,170,190,
      240,241,250,251,260,270,280,300
    )),
    Setor_Transportes  = as.integer(V504 %in% c(471,473,474,475,477)),
    Setor_Transportes2 = as.integer(V504 %in% c(472,476,586,587,588)),
    Setor_Comercio     = as.integer(V504 %in% c(410,411,412,413,414,415,416,417,418,419,422,423)),
    Setor_Manutencao   = as.integer(V504 %in% c(521,522,523,524,525,545)),
    Setor_Vigilancia   = as.integer(V504 == 543),
    Setor_Hotel_Alimento = as.integer(V504 %in% c(511,512)),
    Setor_Beleza       = as.integer(V504 %in% c(531,532,533,541)),
    Setor_ConstCivil   = as.integer(V504 == 340),
    Setor_IndUtilidPublica = as.integer(V504 %in% c(351,352,353,354)),
    Setor_Limpeza      = as.integer(V504 == 542),
    Setor_Ambulante    = as.integer(V504 %in% c(420,421,424)),
    Setor_Serv_Domest  = as.integer(V504 == 544),
    Setor_Agricolas    = as.integer(V504 %in% c(
      11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,
      31,32,33,34,35,36,37,41,42
    ))
  )

# -----------------------------
# 7) NCAT (categorias sócio-ocupacionais)
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(Dirigentes = as.integer(V503 %in% 30:40)) %>%
  mutate(NCAT = NA_integer_)

# ---- 1) Classe dirigente: 11,12,13
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(1:13, 801, 811) & m600 >= 141319.51, 11L, NCAT),
    NCAT = if_else(V503 %in% c(20, 21, 231, 232, 851, 854), 12L, NCAT),
    NCAT = if_else(V503 == 853 & m600 >= 66396.49, 12L, NCAT),
    
    NCAT = if_else(Dirigentes == 1 & m600 >= 154147.68, 13L, NCAT),
    NCAT = if_else(V503 == 722, 13L, NCAT)
  )

# ---- 2) Profissionais (21..26)
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 == 151, 21L, NCAT),
    NCAT = if_else(V503 %in% c(101,102,103,104), 22L, NCAT),
    NCAT = if_else(V503 %in% c(181,182,233,241), 23L, NCAT),
    NCAT = if_else(V503 %in% c(173,193), 24L, NCAT),
    NCAT = if_else(V503 %in% c(211,212), 25L, NCAT),
    NCAT = if_else(V503 %in% c(121,123,124,125,141,142,144,171,172,201,203,205), 26L, NCAT)
  )

# ---- 3) Classe média-média (31..35)
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(1:13, 801, 811) & m600 < 141319.51, 31L, NCAT),
    NCAT = if_else(V503 %in% c(111,251,261,271,273,275,276,278,279,280,291,292), 32L, NCAT),
    NCAT = if_else(V503 %in% c(122,143,152,153,154,161,202,204,213,214,215,216,217,218), 33L, NCAT),
    NCAT = if_else(Dirigentes == 1 & m600 < 154147.68, 34L, NCAT),
    NCAT = if_else(V503 == 588, 34L, NCAT),
    
    NCAT = if_else(V503 %in% c(50,51,242,243,244,761,852,855,856,857,858,917,918), 35L, NCAT),
    NCAT = if_else(V503 == 853 & m600 < 66396.49, 35L, NCAT)
  )

# ---- 4) 41..46
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(632,633,641,642,643,644,645,646), 41L, NCAT),
    NCAT = if_else(V503 %in% c(112,113,131,133,281,282,283,293,302,361,401,499,571,711,712,722), 42L, NCAT),
    NCAT = if_else(V503 %in% c(132,162,163,164,165,166,167,168), 43L, NCAT),
    NCAT = if_else(V503 %in% c(219,221,222), 44L, NCAT),
    NCAT = if_else(V503 %in% c(52,53,54,55,56,57,58,59,60,61,62,63,64,65,183,191,192,589,771,772,773,774,775), 45L, NCAT),
    NCAT = if_else(V503 %in% c(272,274,277,553,564,573,831,832,833,834), 46L, NCAT)
  )

# ---- 5) 51..52
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(
      402,411,412,414,415,416,417,418,420,421,422,423,424,425,426,427,428,429,430,431,
      491,492,493,494,551,552,554,555,556,557,561,562,574,575,581,586,921
    ), 51L, NCAT),
    
    NCAT = if_else(V503 %in% c(
      403,406,341,345,351,391,413,419,
      441,442,443,444,445,446,447,448,449,450,451,452,461,462,
      470,471,472,473,474,475,476,477,478,479,483,485,487,488,489,490,
      520,576,577,578,579,580,583,585,587,922,
      533,534,535,536,537,538,539,540,541,542,543,544,545,371,381
    ), 52L, NCAT)
  )

# ---- 6) 61..67
pnad82 <- pnad82 %>%
  mutate(
    # 61
    NCAT = if_else(V503 == 303, 61L, NCAT),
    NCAT = if_else(V503 %in% c(723,724,725,726,727) & Setor_Transportes == 1, 61L, NCAT),
    NCAT = if_else(V503 %in% c(731,732), 61L, NCAT),
    NCAT = if_else(V503 %in% c(741,742,743,744) & Setor_Transportes == 1, 61L, NCAT),
    NCAT = if_else(V503 %in% c(745,746), 61L, NCAT),
    NCAT = if_else(V503 == 751 & Setor_Transportes == 1, 61L, NCAT),
    NCAT = if_else(V503 == 753, 61L, NCAT),
    
    # 62
    NCAT = if_else(V503 %in% c(723,724,725,726,727) & Setor_Transportes2 == 1, 62L, NCAT),
    NCAT = if_else(V503 %in% c(741,742,743,744) & Setor_Transportes2 == 1, 62L, NCAT),
    NCAT = if_else(V503 == 751 & Setor_Transportes2 == 1, 62L, NCAT),
    NCAT = if_else(V503 == 752, 62L, NCAT),
    
    # 63..67
    NCAT = if_else(V503 %in% c(601,602,603,604,605,621,912), 63L, NCAT),
    NCAT = if_else(V503 %in% c(486,495,496,497,517,572,913,915), 64L, NCAT),
    NCAT = if_else(V503 %in% c(843,859,914), 65L, NCAT),
    NCAT = if_else(V503 %in% c(813,814,815), 66L, NCAT),
    NCAT = if_else(V503 %in% c(812,821,822,823,824,826), 67L, NCAT)
  )

# ---- 7) 71
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(
      404,405,481,482,484,498,
      511,512,513,514,515,516,518,519,
      521,531,532,563,762,776,925
    ), 71L, NCAT)
  )

# ---- 8) 81..84
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 == 845, 81L, NCAT),
    NCAT = if_else(V503 %in% c(825,841,842,844,916,920), 82L, NCAT),
    NCAT = if_else(V503 %in% c(611,612,613,614,615,616,617,631), 83L, NCAT),
    NCAT = if_else(V503 == 805, 84L, NCAT)
  )

# ---- 9) 91
pnad82 <- pnad82 %>%
  mutate(
    NCAT = if_else(V503 %in% c(301,304,321,322,331,332,333,334,335,336,919), 91L, NCAT)
  )

# -----------------------------
# 8) AJUSTE "Ocupações diversas" (582,584,911,923,924,926,927)
# -----------------------------
ajustar_ocup_setor <- function(df, ocup) {
  df %>%
    mutate(
      NCAT = if_else(Setor_Adm_Pub == 1 & V503 == ocup, 35L, NCAT),
      NCAT = if_else(Setor_Saude == 1 & V503 == ocup, 43L, NCAT),
      NCAT = if_else(Setor_Educacao == 1 & V503 == ocup, 44L, NCAT),
      NCAT = if_else(Setor_Serv_Adm == 1 & V503 == ocup, 45L, NCAT),
      NCAT = if_else(Setor_IndModerna == 1 & V503 == ocup, 51L, NCAT),
      NCAT = if_else(Setor_IndTradicional == 1 & V503 == ocup, 52L, NCAT),
      NCAT = if_else(Setor_Transportes == 1 & V503 == ocup, 61L, NCAT),
      NCAT = if_else(Setor_Transportes2 == 1 & V503 == ocup, 62L, NCAT),
      NCAT = if_else(Setor_Comercio == 1 & V503 == ocup, 63L, NCAT),
      NCAT = if_else(Setor_Manutencao == 1 & V503 == ocup, 64L, NCAT),
      NCAT = if_else(Setor_Vigilancia == 1 & V503 == ocup, 65L, NCAT),
      NCAT = if_else(Setor_Hotel_Alimento == 1 & V503 == ocup, 66L, NCAT),
      NCAT = if_else(Setor_Beleza == 1 & V503 == ocup, 67L, NCAT),
      NCAT = if_else(Setor_ConstCivil == 1 & V503 == ocup, 71L, NCAT),
      NCAT = if_else(Setor_IndUtilidPublica == 1 & V503 == ocup, 71L, NCAT),
      NCAT = if_else(Setor_Limpeza == 1 & V503 == ocup, 82L, NCAT),
      NCAT = if_else(Setor_Ambulante == 1 & V503 == ocup, 83L, NCAT),
      NCAT = if_else(Setor_Serv_Domest == 1 & V503 == ocup, 84L, NCAT),
      NCAT = if_else(Setor_Agricolas == 1 & V503 == ocup, 91L, NCAT)
    )
}

for (ocup in c(582, 584, 911, 923, 924, 926, 927)) {
  pnad82 <- ajustar_ocup_setor(pnad82, ocup)
}

# -----------------------------
# 9) Nova_Frac_Classe + Pop_ocupada
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(
    Nova_Frac_Classe = case_when(
      NCAT %in% c(11, 12, 13) ~ 1L,
      NCAT %in% c(21, 22, 23, 24, 25, 26) ~ 2L,
      NCAT %in% c(31, 32, 33, 34, 35) ~ 3L,
      NCAT %in% c(41, 42, 43, 44, 45, 46) ~ 4L,
      NCAT %in% c(51, 52) ~ 5L,
      NCAT %in% c(61, 62, 63, 64, 65, 66, 67) ~ 6L,
      NCAT %in% c(71) ~ 7L,
      NCAT %in% c(81, 82, 83, 84) ~ 8L,
      NCAT %in% c(91) ~ 9L,
      TRUE ~ NA_integer_
    ),
    Pop_ocupada = if_else(!is.na(Nova_Frac_Classe), 1L, 0L)
  )

# -----------------------------
# 10) FILTRO AMOSTRAL (SPSS filter_$)
# -----------------------------
pnad82 <- pnad82 %>%
  mutate(filter_sel = (V5 == 1 & V805 >= 14 & Pop_ocupada == 1))

pnad82_filtrada <- pnad82 %>% filter(filter_sel)

# -----------------------------
# 11) DICIONÁRIOS (labels)
# -----------------------------
dicionario_ncat <- tribble(
  ~NCAT, ~NCAT_label,
  11L, "Grandes empregadores",
  12L, "Dirigentes do setor público",
  13L, "Dirigentes do setor privado",
  21L, "Profissionais da medicina",
  22L, "Profissionais da engenharia e da arquitetura",
  23L, "Profissionais da gestão e dos negócios",
  24L, "Profissionais da tecnologia da informação",
  25L, "Professores universitários",
  26L, "Profissionais das ciências (naturais, sociais e humanas)",
  31L, "Pequenos empregadores",
  32L, "Profissionais da comunicação e das artes",
  33L, "Profissionais dos serviços pessoais ou sociais",
  34L, "Gerentes e supervisores",
  35L, "Agentes da administração e segurança públicas",
  41L, "Agentes comerciais",
  42L, "Técnicos em processos produtivos e de suporte",
  43L, "Técnicos e agentes da saúde",
  44L, "Agentes de capacitação",
  45L, "Trabalhadores do apoio administrativo",
  46L, "Artesãos e agentes da cultura, da arte, do desporto e da religião",
  51L, "Operários da indústria moderna",
  52L, "Operário da indústria tradicional",
  61L, "Trabalhadores dos transportes de cargas e logísticas",
  62L, "Trabalhadores dos transportes de passageiros",
  63L, "Trabalhadores do comércio",
  64L, "Trabalhadores dos serviços de reparo e manutenção",
  65L, "Trabalhadores dos serviços de vigilância",
  66L, "Trabalhadores dos serviços de alimentação e alojamento",
  67L, "Trabalhadores dos serviços do cuidado e da beleza pessoal",
  71L, "Operários da construção civil e dos serviços de utilidade pública",
  81L, "Trabalhadores dos serviços de entrega",
  82L, "Trabalhadores dos serviços de limpeza",
  83L, "Trabalhadores ambulantes",
  84L, "Trabalhadores domésticos",
  91L, "Trabalhadores da agricultura, pecuária, silvicultura etc."
)

dicionario_frac <- tribble(
  ~Nova_Frac_Classe, ~Nova_Frac_Classe_label,
  1L, "Classe dirigente",
  2L, "Classe média-alta",
  3L, "Classe média-média",
  4L, "Classe média-baixa",
  5L, "Proletariado da indústria",
  6L, "Proletariado dos serviços",
  7L, "Proletariado da produção do ambiente construído",
  8L, "Subproletariado",
  9L, "Trabalhadores rurais"
)

pnad82_filtrada <- pnad82_filtrada %>%
  left_join(dicionario_ncat, by = "NCAT") %>%
  left_join(dicionario_frac, by = "Nova_Frac_Classe")

# -----------------------------
# 12) OUTPUTS (ponderados) - alinhados com a planilha do autor
# -----------------------------
# Frequências agregadas (ponderadas) por fração e NCAT
freq_ncat_pond <- pnad82_filtrada %>%
  group_by(Nova_Frac_Classe, NCAT) %>%
  summarise(
    total_pond = sum(V9991[!is.na(m600)], na.rm = TRUE),
    .groups = "drop"
  )

# Exemplo: Fração 1 (Classe dirigente) por NCAT
classe_dirigente_por_ncat <- pnad82_filtrada %>%
  filter(Nova_Frac_Classe == 1, !is.na(m600)) %>% 
  group_by(NCAT) %>%
  summarise(total_pond = sum(V9991, na.rm = TRUE), .groups = "drop") %>%
  arrange(NCAT)

# "COUNT" de m600 sob ponderação (equivalente ao SPSS com WEIGHT ligado)
count_m600_pond <- pnad82_filtrada %>%
  group_by(SexoRaca, NCAT) %>%
  summarise(
    COUNT_pond = sum(V9991[!is.na(m600)], na.rm = TRUE),
    .groups = "drop"
  )

# Totais ponderados por SexoRaca x NCAT (independe de missing de renda)
total_pond_sexoraca_ncat <- pnad82_filtrada %>%
  group_by(SexoRaca, NCAT) %>%
  summarise(
    TOTAL_pond = sum(V9991, na.rm = TRUE),
    .groups = "drop"
  )

#TABELA BÁSICA
tabela_autor <- pnad82_filtrada %>%
  group_by(NCAT, NCAT_label, SexoRaca) %>%
  summarise(
    total_pond = sum(V9991[!is.na(m600)], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = SexoRaca,
    values_from = total_pond,
    values_fill = 0
  ) %>%
  mutate(
    Total = `Homem branco` + `Mulher branca` + `Homem negro` + `Mulher negra`
  ) %>%
  arrange(NCAT)

tabela_ncat <- tabela_autor %>%
  mutate(
    Output = paste0(NCAT, ",00 ", NCAT_label)
  ) %>%
  rename(
    `Homens Brancos` = `Homem branco`,
    `Mulheres Brancas` = `Mulher branca`,
    `Homens Negros` = `Homem negro`,
    `Mulheres Negras` = `Mulher negra`
  ) %>%
  select(
    Output,
    `Homens Brancos`,
    `Mulheres Brancas`,
    `Homens Negros`,
    `Mulheres Negras`,
    Total
  )

#TABELA COM CLASSE
tabela_classe <- pnad82_filtrada %>%
  group_by(Nova_Frac_Classe, Nova_Frac_Classe_label, SexoRaca) %>%
  summarise(
    total_pond = sum(V9991[!is.na(m600)], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = SexoRaca,
    values_from = total_pond,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(c(
      `Homem branco`,
      `Mulher branca`,
      `Homem negro`,
      `Mulher negra`
    )))
  ) %>%
  arrange(Nova_Frac_Classe)
tabela_classe <- tabela_classe %>%
  mutate(
    Output = paste0(Nova_Frac_Classe, ",00 ", Nova_Frac_Classe_label)
  ) %>%
  rename(
    `Homens Brancos` = `Homem branco`,
    `Mulheres Brancas` = `Mulher branca`,
    `Homens Negros` = `Homem negro`,
    `Mulheres Negras` = `Mulher negra`
  ) %>%
  select(
    Output,
    `Homens Brancos`,
    `Mulheres Brancas`,
    `Homens Negros`,
    `Mulheres Negras`,
    Total
  )

tabela_final <- bind_rows(
  tabela_classe,
  tabela_ncat
)

tabela_final <- tabela_final %>%
  mutate(
    codigo = as.numeric(sub(",00.*", "", Output)),
    
    ordem_principal = ifelse(codigo < 10, codigo, floor(codigo / 10)),
    
    ordem_secundaria = ifelse(codigo < 10, 0, codigo)
  ) %>%
  arrange(ordem_principal, ordem_secundaria) %>%
  select(-codigo, -ordem_principal, -ordem_secundaria)

tabela_final <- tabela_final %>%
  mutate(across(where(is.numeric), round))

write.csv(tabela_final, "tabela_final.csv", row.names = FALSE)
write.csv(tabela_ncat, "tabela_ncat.csv", row.names = FALSE)

# ============================================================================
# VERIFIABILITY DADOS DE 2022
# ============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
})

ARQUIVO_PNADC <- "PNADC_2022_visita5.txt"

# ============================================================
# 1. LEITURA FIXED-WIDTH (CORRIGIDO)
# ============================================================

colunas <- fwf_positions(
  start = c(
    1,5,6,8,10,12,21,28,30,32,33,34,43,58,73,82,85,
    88,90,92,94,95,97,99,103,106,
    107,108,109,110,112,113,115,116,117,118,120,
    128,129,130,131,132,133,134,
    141,142,146,148,153,
    661,663,665,666,
    672,673,674,675,676,
    677,678,679,681,683,
    685,686,687,688,
    689,697,
    705,706,
    714,722,
    730,731,
    739,740,741,742,743,
    744,752,760,
    768,769,
    777,785,793,
    794,802,810,
    811,819,827,
    828,836,844
  ),
  end = c(
    4,5,7,9,11,20,27,29,31,32,33,42,57,72,81,84,87,
    89,91,93,94,96,98,102,105,106,
    107,108,109,111,112,114,115,116,117,119,120,
    128,129,130,131,132,133,134,
    141,145,146,152,153,
    662,664,665,667,
    672,673,674,675,676,
    677,678,680,682,684,
    685,686,687,688,
    696,704,
    705,713,
    721,729,
    730,733,
    739,740,741,742,743,
    751,759,767,
    768,776,
    784,792,793,
    801,809,810,
    818,826,827,
    835,843,844
  ),
  col_names = c(
    "Ano","Trimestre","UF","Capital","RM_RIDE","UPA","Estrato",
    "V1008","V1014","V1022","V1023","V1030","V1031","V1032","V1034","posest","posest_sxi",
    "V2001","V2003","V2005","V2007","V2008","V20081","V20082","V2009","V2010",
    "V3001","V3002","V3002A","V3003A","V3005A","V3006","V3006A","V3007","V3008","V3009A","V3010",
    "V4001","V4002","V4003","V4004","V4005","V4006A","V4008",
    "V4009","V4010","V4012","V4013","V40132A",
    "VD2002","VD2003","VD2004","VD2006",
    "VD4001","VD4002","VD4003","VD4004A","VD4005",
    "VD4007","VD4008","VD4009","VD4010","VD4011",
    "VD4012","VD4013","VD4014","VD4015",
    "VD4016","VD4017",
    "VD4018","VD4019",
    "VD4020","VD4022",
    "VD4030","VD4031",
    "VD4039","VD4040","VD4041","VD4042","VD4043",
    "VD4046","VD4047","VD4048",
    "VD4049","VD4052",
    "VD5001","VD5002","VD5003",
    "VD5004","VD5005","VD5006",
    "VD5007","VD5008","VD5009",
    "VD5010","VD5011","VD5012"
  )
)

pnadc22 <- read_fwf(
  file      = ARQUIVO_PNADC,
  col_positions = colunas,
  col_types = cols(.default = col_character()),
  trim_ws   = TRUE  
)

# ============================================================
# 2. CONVERSÃO DE TIPOS (CORRIGIDO)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    across(
      c(RM_RIDE, UF, V2007, V2009, V2010,
        V4008, VD4008, V4010, V4013, VD4016, V1032),
      ~ as.numeric(na_if(trimws(.), ""))
    )
  )

# ============================================================
# 3. VARIÁVEIS AUXILIARES
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    peso = V1032,
    VD4016m = VD4016
  )

# ============================================================
# 4. SEXO x RAÇA
# V2007: 1=Homem, 2=Mulher
# V2010: 1=Branca, 2=Preta, 3=Amarela, 4=Parda, 5=Indígena
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    SexoRaca = case_when(
      V2007 == 1 & V2010 %in% c(1, 3) ~ 1L,  # Homem branco/amarelo
      V2007 == 2 & V2010 %in% c(1, 3) ~ 2L,  # Mulher branca/amarela
      V2007 == 1 & V2010 %in% c(2, 4) ~ 3L,  # Homem preto/pardo
      V2007 == 2 & V2010 %in% c(2, 4) ~ 4L,  # Mulher preta/parda
      V2007 %in% c(1,2) & V2010 == 5 ~ NA_integer_,  # indígena explicitamente excluído
      TRUE ~ NA_integer_
    )
  )

pnadc22 <- pnadc22 %>%
  mutate(
    Setor_Agricolas = if_else(V4013 >= 1000 & V4013 <= 4999, 1L, 0L),
    
    Setor_IndModerna = if_else(V4013 %in% c(
      18000,19010,19020,19030,20010,20020,20090,20999,21000,22010,22020,
      24001,24002,24003,24999,25001,25002,26010,26020,26030,26041,26042,
      26999,27010,27090,27999,28000,29001,29002,29003,30010,30020,30030,
      30090,30999,33001,33002
    ), 1L, 0L),  
    
    Setor_IndTradicional = if_else(V4013 %in% c(
      5000,6000,7001,7002,8001,8002,8009,8999,9000,10010,10021,10022,
      10030,10091,10092,10093,10099,10999,11000,12000,13001,13002,13999,
      14001,14002,14999,15011,15012,15020,16001,16002,17001,17002,17999,
      23010,23091,23099,31000
    ), 1L, 0L),
    
    Setor_ConstCivil = if_else(V4013 %in% c(41000,42000,43000,43999), 1L, 0L),
    
    Setor_IndUtilidPublica = if_else(
      V4013 %in% c(35010,35021,35022,36000,37000,38000,39000), 1L, 0L),
    
    Setor_Artesao = if_else(
      V4013 %in% c(32001,32002,32003,32009,32999), 1L, 0L),
    
    Setor_Comercio = if_else(V4013 >= 45000 & V4013 <= 48999, 1L, 0L),
    
    Setor_Transportes = if_else(V4013 >= 49000 & V4013 <= 54000, 1L, 0L),
    
    Setor_Hotel_Alimento = if_else(V4013 >= 55000 & V4013 <= 56999, 1L, 0L),
    
    Setor_Serv_Adm = if_else(
      (V4013 >= 58000 & V4013 <= 79000) |
        (V4013 >= 82001 & V4013 <= 82009) |
        (V4013 >= 94010 & V4013 <= 94099) |
        V4013 == 99000,
      1L, 0L
    ),
    
    Setor_Vigilancia = if_else(V4013 == 80000, 1L, 0L),
    
    Setor_Limpeza = if_else(
      V4013 %in% c(81011,81012,81013,96010,96030), 1L, 0L),
    
    Setor_Adm_Pub = if_else(V4013 >= 84011 & V4013 <= 84999, 1L, 0L),
    
    Setor_Educacao = if_else(V4013 >= 85011 & V4013 <= 85999, 1L, 0L),
    
    Setor_Saude = if_else(V4013 >= 86001 & V4013 <= 88000, 1L, 0L),
    
    Setor_Arte_Esporte = if_else(V4013 >= 90000 & V4013 <= 93020, 1L, 0L),
    
    Setor_Manutencao = if_else(V4013 %in% c(95010,95030), 1L, 0L),
    
    Setor_Beleza = if_else(V4013 %in% c(96020,96090), 1L, 0L),
    
    Setor_Serv_Domest = if_else(V4013 == 97000, 1L, 0L)
  )
# ============================================================
# 6. EMPREGADOR + INICIALIZAÇÃO Nova_CAT
# V4008 = 4 → Empregador (variável bruta, não derivada)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    Empregador = if_else(!is.na(VD4008) & VD4008 == 4, 1L, 0L),
    Nova_CAT   = NA_integer_
  )

table(pnadc22$Empregador, useNA = "always")

# ============================================================
# 7. CLASSE DIRIGENTE (11, 12, 13)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    # 11: Grandes empregadores
    Nova_CAT = if_else(
      Empregador == 1 & !is.na(VD4016m) & VD4016m >= 7758.09,
      11L, Nova_CAT),
    
    # 12: Dirigentes do setor público — cargos fixos
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(110, 411, 511, 1111, 1112, 2612),
      12L, Nova_CAT),
    
    # 12: gestores setor público
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(1120,1211,1212,1213,1219,
                     1221,1222,1223,
                     1321,1322,1323,1324,
                     1330,1342,1345,1346,1349) &
        VD4008 == 3,
      12L, Nova_CAT),
    
    # 13: dirigentes setor privado
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(1120,1211,1212,1213,
                     1221,1222,1223,
                     1321,1322,1323,1324,
                     1330,1342,1345,1346,1349) &
        VD4008 %in% c(1, 5, 6),
      13L, Nova_CAT)
  )

# ============================================================
# 8. CLASSE MÉDIA-ALTA (21..26)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2211,2212,2230,2240),
      21L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2141,2142,2143,2144,2145,2146,2149,
                     2151,2152,2153,2161,2162,2164,2165),
      22L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2411,2412,2413,
                     2421,2422,2423,2424,
                     2431,2432,2433,2434,
                     2611,2619,2631),
      23L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2511,2512,2513,2514,2519,
                     2521,2522,2523,2529),
      24L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 & V4010 == 2310,
      25L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2111,2112,2113,2114,2120,
                     2131,2132,2133,2250,2632,2633),
      26L, Nova_CAT)
  )
# ============================================================
# 9. CLASSE MÉDIA-MÉDIA (31..35)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    # 31: Pequenos empregadores
    Nova_CAT = if_else(
      Empregador == 1 & !is.na(VD4016m) & VD4016m < 7758.09,
      31L, Nova_CAT),
    
    # 32
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2163,2166,2621,2622,2636,
                     2641,2642,2643,
                     2651,2652,2653,2654,2655,2656,2659),
      32L, Nova_CAT),
    
    # 33
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2221,2261,2262,2263,2264,2265,2266,2267,2269,
                     2320,2330,2341,2342,2351,2634,2635),
      33L, Nova_CAT),
    
    # 34
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(1113,1114,1311,1312,1341,1343,1344,
                     1411,1412,1420,1431,1439,
                     3121,3122,3123,3341,5151,5222),
      34L, Nova_CAT),
    
    # 35
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(210,412,512,
                     3351,3352,3353,3354,3355,3359,
                     3411,3412,5412,5413),
      35L, Nova_CAT)
  )
# ============================================================
# 10. CLASSE MÉDIA-BAIXA (41..46)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    # 41
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3311,3312,3313,3314,3315,
                     3321,3322,3323,3324,
                     3331,3332,3333,3334,3339,5113),
      41L, Nova_CAT),
    
    # 42
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3111,3112,3113,3114,3115,3116,3117,3118,3119,
                     3131,3132,3133,3134,3135,3139,
                     3141,3142,3143,
                     3151,3152,3153,3154,3155,
                     3511,3512,3513,3514,3521,3522,
                     3240,5111,7515),
      42L, Nova_CAT),
    
    # 43
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2222,3211,3212,3213,3214,3221,3222,3230,
                     3251,3252,3253,3254,3255,3256,3257,3258,3259),
      43L, Nova_CAT),
    
    # 44
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2352,2353,2354,2355,2356,2359,5165),
      44L, Nova_CAT),
    
    # 45
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3342,3343,3344,4110,4120,4131,4132,
                     4211,4212,4213,4214,4221,4222,4223,4224,4225,4226,4227,4229,
                     4311,4312,4313,4321,4322,
                     4411,4412,4413,4414,4415,4416,4419),
      45L, Nova_CAT),
    
    # 46
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3413,3421,3422,3423,3431,3432,3433,3434,3435,
                     5161,5241,
                     7312,7313,7314,7316,7317,7318,7319),
      46L, Nova_CAT)
  )

# ============================================================
# 11. PROLETARIADO DA INDÚSTRIA (51, 52)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    # 51
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(7211,7212,7213,7214,7215,
                     7221,7222,7223,7224,
                     7231,7232,7233,
                     7321,7322,7323,7541,
                     8121,8122,8131,8132,8141,8142,8181,8189,
                     8211,8212,8219),
      51L, Nova_CAT),
    
    # 52
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(7511,7512,7513,7514,7516,
                     7521,7523,
                     7531,7532,7533,7534,7535,7536,
                     7542,7543,7544,
                     8111,8112,8113,8114,8143,
                     8151,8152,8153,8154,8155,8156,8157,8159,8160,
                     8171,8172,8182,9311),
      52L, Nova_CAT)
  )

# ============================================================
# 12. PROLETARIADO DOS SERVIÇOS (61..67)
# Nota: 8321 (motoboy/entregador) → 81 se fora de 49030; 62 se em 49030
#       8322, 4323 → 61 fora de 49030; 62 dentro de 49030
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    # 61: Transportes de cargas e logística
    Nova_CAT = if_else(
      Empregador == 0 & (
        V4010 %in% c(8311,8312,8332,8341,8350,9332,9333) |
          (V4010 == 8322 & !is.na(V4013) & V4013 != 49030) |
          (V4010 == 4323 & !is.na(V4013) & V4013 != 49030)
      ),
      61L, Nova_CAT),
    
    # 62: Transportes de passageiros
    Nova_CAT = if_else(
      Empregador == 0 & (
        V4010 %in% c(5112, 8331) |
          (V4010 == 8321 & !is.na(V4013) & V4013 == 49030) |
          (V4010 == 8322 & !is.na(V4013) & V4013 == 49030) |
          (V4010 == 4323 & !is.na(V4013) & V4013 == 49030)
      ),
      62L, Nova_CAT),
    
    # 63: Comércio
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5211,5221,5223,5230,5242,5244,5245,5249,9334,9623),
      63L, Nova_CAT),
    
    # 64: Manutenção
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5411,7126,7127,7234,7311,7315,7412,7421,9622),
      64L, Nova_CAT),
    
    # 65: Vigilância
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5414, 5419),
      65L, Nova_CAT),
    
    # 66: Alimentação
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5120,5131,5132,5246,9411,9412),
      66L, Nova_CAT),
    
    # 67: Cuidado pessoal
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5141,5142,5162,5163,5164,5168,5169,
                     5311,5312,5321,5322,5329),
      67L, Nova_CAT)
  )

# ============================================================
# 13. PROLETARIADO DA CONSTRUÇÃO (71)
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    Nova_CAT = if_else(
      is.na(Nova_CAT) &
        Empregador == 0 &
        !is.na(V4010) &
        V4010 %in% c(
          7111,7112,7113,7114,7115,7119,
          7121,7122,7123,7124,7125,
          7131,7132,7133,
          7411,7413,7422,7522,
          8342,9312,9313
        ),
      71L, Nova_CAT
    )
  )

# ============================================================
# 14. SUBPROLETARIADO (81..84) e TRABALHADORES RURAIS 
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    
    # ==============================
    # 81: Entregadores / delivery
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        (
          V4010 %in% c(9331, 9621) |
            (V4010 == 8321 & !is.na(V4013) & V4013 != 49030)
        ),
      81L, Nova_CAT
    ),
    
    # ==============================
    # 82: Limpeza
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5153, 9112, 9121, 9122, 9123, 9129, 9611, 9612, 9613),
      82L, Nova_CAT
    ),
    
    # ==============================
    # 83: Ambulantes
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5212, 5243, 9510, 9520),
      83L, Nova_CAT
    ),
    
    # ==============================
    # 84: Domésticos
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5152, 9111),
      84L, Nova_CAT
    ),
    
    # ==============================
    # 91: Trabalhadores rurais
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(
          6111,6112,6114,
          6121,6122,6123,6129,
          6130,
          6210,
          6221,6224,6225,
          9211,9212,9213,9214,9215,9216,
          9624
        ),
      91L, Nova_CAT
    )
  )

# ============================================================
# 15. CASOS ESPECIAIS: ocupações ambíguas reclassificadas por setor
# Ocupações: 7549, 8183, 8343, 8344, 9321, 9329, 9629
# Lógica: setor define a classe; setores são mutuamente exclusivos,
#         então apenas uma condição é verdadeira por pessoa.
# ============================================================

OCUP_ESPECIAIS <- c(7549, 8183, 8343, 8344, 9321, 9329, 9629)

pnadc22 <- pnadc22 %>%
  mutate(
    
    # ==============================
    # CASOS ESPECIAIS (com proteção!)
    # ==============================
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Artesao),
      46L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndModerna),
      51L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndTradicional),
      52L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Transportes),
      61L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Comercio),
      63L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_ConstCivil),
      71L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndUtilidPublica),
      71L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Hotel_Alimento),
      66L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Serv_Adm),
      45L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Adm_Pub),
      35L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Educacao),
      44L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Saude),
      43L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Arte_Esporte),
      46L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Manutencao),
      64L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Beleza),
      67L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Vigilancia),
      65L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Limpeza),
      82L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Serv_Domest),
      84L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Agricolas),
      91L, Nova_CAT),
    
    # fallback: setor ausente → comércio informal
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0,
      63L, Nova_CAT),
    
    # empregadores sem setor → renda
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 1 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0 &
        !is.na(VD4016m) & VD4016m >= 7758.09,
      11L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 1 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0 &
        !is.na(VD4016m) & VD4016m < 7758.09,
      31L, Nova_CAT)
  )

# ============================================================
# 16. FRAÇÕES DE CLASSE + POP_OCUPADA + RM10
# RM10: Regiões metropolitanas + DF
# ============================================================

pnadc22 <- pnadc22 %>%
  mutate(
    Nova_Frac_Classe = case_when(
      Nova_CAT %in% c(11,12,13)          ~ 1L,
      Nova_CAT %in% c(21,22,23,24,25,26) ~ 2L,
      Nova_CAT %in% c(31,32,33,34,35)    ~ 3L,
      Nova_CAT %in% c(41,42,43,44,45,46) ~ 4L,
      Nova_CAT %in% c(51,52)             ~ 5L,
      Nova_CAT %in% c(61,62,63,64,65,66,67) ~ 6L,
      Nova_CAT %in% c(71)                ~ 7L,
      Nova_CAT %in% c(81,82,83,84)       ~ 8L,
      Nova_CAT %in% c(91)                ~ 9L,
      TRUE ~ NA_integer_
    ),
    
    Pop_ocupada = if_else(!is.na(VD4002) & VD4002 == 1, 1L, 0L),
    
    RM10 = if_else(
      RM_RIDE %in% c(15,23,26,29,31,33,35,41,43) | UF == 53,
      1L, 0L
    )
  )

# ============================================================
# 18. FILTRO AMOSTRAL
# ============================================================

# Base fiel ao SPSS
pnadc22_filtrado <- pnadc22 %>%
  filter(
    RM10 == 1,
    V2009 >= 14,
    Pop_ocupada == 1
  )

# Base para análise por sexo/raça
pnadc22_analise <- pnadc22_filtrado %>%
  filter(!is.na(SexoRaca))

# ============================================================
# 19. DICIONÁRIOS DE RÓTULOS
# ============================================================

dicionario_ncat <- tribble(
  ~Nova_CAT, ~Nova_CAT_label,
  11L, "Grandes empregadores",
  12L, "Dirigentes do setor público",
  13L, "Dirigentes do setor privado",
  21L, "Profissionais da medicina",
  22L, "Profissionais da engenharia e da arquitetura",
  23L, "Profissionais da gestão e dos negócios",
  24L, "Profissionais da tecnologia da informação",
  25L, "Professores universitários",
  26L, "Profissionais das ciências (naturais, sociais e humanas)",
  31L, "Pequenos empregadores",
  32L, "Profissionais da comunicação e das artes",
  33L, "Profissionais dos serviços pessoais ou sociais",
  34L, "Gerentes e supervisores",
  35L, "Agentes da administração e segurança públicas",
  41L, "Agentes comerciais",
  42L, "Técnicos em processos produtivos e de suporte",
  43L, "Técnicos e agentes da saúde",
  44L, "Agentes de capacitação",
  45L, "Trabalhadores do apoio administrativo",
  46L, "Artesãos e agentes da cultura, da arte, do desporto e da religião",
  51L, "Operários da indústria moderna",
  52L, "Operário da indústria tradicional",
  61L, "Trabalhadores dos transportes de cargas e logísticas",
  62L, "Trabalhadores dos transportes de passageiros",
  63L, "Trabalhadores do comércio",
  64L, "Trabalhadores dos serviços de reparo e manutenção",
  65L, "Trabalhadores dos serviços de vigilância",
  66L, "Trabalhadores dos serviços de alimentação e alojamento",
  67L, "Trabalhadores dos serviços do cuidado e da beleza pessoal",
  71L, "Operários da construção civil e dos serviços de utilidade pública",
  81L, "Trabalhadores dos serviços de entrega",
  82L, "Trabalhadores dos serviços de limpeza",
  83L, "Trabalhadores ambulantes",
  84L, "Trabalhadores domésticos",
  91L, "Trabalhadores da agricultura, pecuária, silvicultura etc."
)

dicionario_frac <- tribble(
  ~Nova_Frac_Classe, ~Nova_Frac_Classe_label,
  1L, "Classe dirigente",
  2L, "Classe média-alta",
  3L, "Classe média-média",
  4L, "Classe média-baixa",
  5L, "Proletariado da indústria",
  6L, "Proletariado dos serviços",
  7L, "Proletariado da produção do ambiente construído",
  8L, "Subproletariado",
  9L, "Trabalhadores rurais"
)

pnadc22_filtrado <- pnadc22_filtrado %>%
  mutate(
    SexoRacaLabel = factor(
      SexoRaca,
      levels = c(1,2,3,4),
      labels = c("Homens Brancos","Mulheres Brancas","Homens Negros","Mulheres Negras")
    )
  ) %>%
  left_join(dicionario_ncat, by = "Nova_CAT") %>%
  left_join(dicionario_frac, by = "Nova_Frac_Classe") %>%
  mutate(
    Nova_CAT_label = factor(
      Nova_CAT_label,
      levels = dicionario_ncat$Nova_CAT_label
    ),
    Nova_Frac_Classe_label = factor(
      Nova_Frac_Classe_label,
      levels = dicionario_frac$Nova_Frac_Classe_label
    )
  )

# ============================================================
# 20. TABELAS DE OUTPUT
# ============================================================
tabela_ncat <- tabela_ncat %>%
  mutate(
    across(
      c(`Homens Brancos`, `Mulheres Brancas`, `Homens Negros`, `Mulheres Negras`, Total),
      ~ format(round(.x, 0), big.mark = ".", decimal.mark = ",")
    )
  )
# === Tabela por NCAT ===

tabela_ncat <- pnadc22_filtrado %>%
  group_by(Nova_CAT, Nova_CAT_label, SexoRacaLabel) %>%
  summarise(total_pond = sum(peso, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from  = SexoRacaLabel,
    values_from = total_pond,
    values_fill = list(total_pond = 0)
  ) %>%
  mutate(
    across(c(`Homens Brancos`,`Mulheres Brancas`,`Homens Negros`,`Mulheres Negras`), as.numeric),
    Total  = rowSums(across(c(`Homens Brancos`,`Mulheres Brancas`,`Homens Negros`,`Mulheres Negras`)), na.rm = TRUE),
    Output = paste0(Nova_CAT, ",00 ", Nova_CAT_label)
  ) %>%
  arrange(Nova_CAT) %>%   
  select(Output, `Homens Brancos`, `Mulheres Brancas`, `Homens Negros`, `Mulheres Negras`, Total)

tabela_ncat %>% head(1)
# === Tabela por Fração de Classe ===

tabela_frac <- pnadc22_filtrado %>%
  filter(!is.na(Nova_Frac_Classe), !is.na(SexoRacaLabel)) %>%
  group_by(Nova_Frac_Classe, Nova_Frac_Classe_label, SexoRacaLabel) %>%
  summarise(total_pond = sum(peso, na.rm = TRUE), .groups = "drop") %>%
  tidyr::complete(
    Nova_Frac_Classe,
    SexoRacaLabel,
    fill = list(total_pond = 0)
  ) %>%
  left_join(dicionario_frac, by = "Nova_Frac_Classe") %>%
  pivot_wider(
    names_from  = SexoRacaLabel,
    values_from = total_pond,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE),
    Output = paste0(Nova_Frac_Classe, ",00 ", Nova_Frac_Classe_label)
  ) %>%
  arrange(Nova_Frac_Classe) %>%
  select(Output, everything(), -Nova_Frac_Classe, -Nova_Frac_Classe_label)

# === Tabela combinada (frações + NCATs, ordenada hierarquicamente) ===

tabela_final <- bind_rows(tabela_frac, tabela_ncat) %>%
  mutate(
    codigo           = as.numeric(sub(",00.*", "", Output)),
    ordem_principal  = ifelse(codigo < 10, codigo, floor(codigo / 10)),
    ordem_secundaria = ifelse(codigo < 10, 0L, codigo)
  ) %>%
  arrange(ordem_principal, ordem_secundaria) %>%
  select(-codigo, -ordem_principal, -ordem_secundaria)

tabela_final <- tabela_final %>%
  mutate(across(-Output, ~ round(.x, 0)))

# ============================================================
# 21. SALVAR CSV
# ============================================================

pasta_saida <- dirname(rstudioapi::getSourceEditorContext()$path)
if (!nchar(pasta_saida)) pasta_saida <- getwd()

write.csv(tabela_final, file.path(pasta_saida, "tabela_final_2022.csv"), row.names = FALSE)

write.csv2(tabela_ncat, file.path(pasta_saida, "tabela_ncat_2022.csv"), row.names = FALSE)

cat("\nArquivos salvos em:", pasta_saida, "\n")

# ============================================================
# gerar_sessioninfo.R
# Execute este script no RStudio (source ou Ctrl+Enter em todo o arquivo).
# Ele carrega todos os pacotes usados no projeto, captura o sessionInfo()
# e salva dois arquivos na pasta entregaveis:
#   - sessionInfo.txt  (texto puro, referência técnica)
#   - sessionInfo.pdf  (PDF formatado para inclusão no manuscrito)
# ============================================================

# ----- 1. Instalar pacotes ausentes (se necessário) ----------
pkgs_necessarios <- c("readr", "dplyr", "tidyr", "tibble")

pkgs_ausentes <- pkgs_necessarios[
  !sapply(pkgs_necessarios, requireNamespace, quietly = TRUE)
]

if (length(pkgs_ausentes) > 0) {
  message("Instalando pacotes ausentes: ", paste(pkgs_ausentes, collapse = ", "))
  install.packages(pkgs_ausentes, repos = "https://cloud.r-project.org")
}

# ----- 2. Carregar pacotes usados no projeto -----------------
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
})

# ----- 3. Capturar sessionInfo() -----------------------------
info <- sessionInfo()

# ----- 4. Salvar como .txt -----------------------------------
pasta <- dirname(rstudioapi::getSourceEditorContext()$path)
caminho_txt <- file.path(pasta, "sessionInfo.txt")

sink(caminho_txt)
print(info)
sink()

message("sessionInfo.txt salvo em: ", caminho_txt)

# ----- 5. Gerar PDF com rmarkdown (requer tinytex ou MiKTeX) -
# Tenta primeiro via rmarkdown/tinytex. Se não estiver disponível,
# usa o método alternativo (texto no PDF via grDevices).

pdf_gerado <- FALSE

if (requireNamespace("rmarkdown", quietly = TRUE)) {
  
  rmd_tmp <- tempfile(fileext = ".Rmd")
  
  writeLines(c(
    '---',
    'title: "Ambiente Computacional – sessionInfo()"',
    'subtitle: "Replicação de Ferreira, Leandro e Ribeiro (2025)"',
    'date: "`r format(Sys.Date(), \'%d de %B de %Y\')`"',
    'output:',
    '  pdf_document:',
    '    latex_engine: xelatex',
    '    number_sections: false',
    'fontsize: 11pt',
    'geometry: margin=2.5cm',
    '---',
    '',
    '```{r setup, include=FALSE}',
    'knitr::opts_chunk$set(echo = FALSE)',
    '```',
    '',
    '## Pacotes carregados no projeto',
    '',
    'Os pacotes abaixo foram utilizados nos scripts de replicação deste trabalho.',
    'As versões registradas correspondem ao ambiente em que as análises foram executadas.',
    '',
    '```{r session, comment=""}',
    'suppressPackageStartupMessages({',
    '  library(readr)',
    '  library(dplyr)',
    '  library(tidyr)',
    '  library(tibble)',
    '})',
    'print(sessionInfo())',
    '```'
  ), rmd_tmp)
  
  caminho_pdf <- file.path(pasta, "sessionInfo.pdf")
  
  tryCatch({
    rmarkdown::render(
      input       = rmd_tmp,
      output_file = caminho_pdf,
      quiet       = TRUE
    )
    message("sessionInfo.pdf salvo em: ", caminho_pdf)
    pdf_gerado <- TRUE
  }, error = function(e) {
    message("rmarkdown/render falhou: ", e$message)
  })
}

# ----- 6. Fallback: PDF via grDevices ------------------------
if (!pdf_gerado) {
  caminho_pdf <- file.path(pasta, "sessionInfo.pdf")
  info_txt    <- capture.output(print(info))
  
  pdf(file = caminho_pdf, width = 8.27, height = 11.69,  # A4 em polegadas
      family = "Courier", pointsize = 9)
  
  par(mar = c(1, 1, 2, 1))
  plot.new()
  title(main = "Ambiente Computacional – sessionInfo()",
        sub  = paste("Gerado em:", format(Sys.Date(), "%d/%m/%Y")),
        cex.main = 1.1, cex.sub = 0.85)
  
  # Quebra em páginas de ~90 linhas
  n_por_pagina <- 90
  paginas      <- split(info_txt,
                        ceiling(seq_along(info_txt) / n_por_pagina))
  
  for (pg in paginas) {
    plot.new()
    par(mar = c(0.5, 0.5, 0.5, 0.5))
    text(0, 1, paste(pg, collapse = "\n"),
         adj = c(0, 1), family = "mono", cex = 0.65)
  }
  
  dev.off()
  message("sessionInfo.pdf (fallback) salvo em: ", caminho_pdf)
}

message("\n--- Concluído! Arquivos gerados: ---")
message("  ", caminho_txt)
message("  ", caminho_pdf)

# ============================================================================
# REPRODUCIBILITY DADOS DE 2023
# ============================================================================

ARQUIVO_PNADC23 <- "PNADC_2023_visita5.txt"

# ============================================================
# 1. LEITURA FIXED-WIDTH 
# ============================================================

colunas <- fwf_positions(
  # Posições corrigidas conforme dicionário PNADC 2023 visita 5.
  # O layout de 2023 adicionou variáveis novas (V4014–V4121B, V5001A–V5008A,
  # S06001–S06030) que deslocaram as variáveis VD para posições anteriores.
  # Offsets vs. layout 2022: VD2002–VD4031 = -22; VD4046–VD4048 = -27; VD4052+ = -28.
  # VD4039–VD4043 e VD4049 foram removidas do dicionário 2023.
  start = c(
    1,5,6,8,10,12,21,28,30,32,33,34,43,58,73,82,85,
    88,90,92,94,95,97,99,103,106,
    107,108,109,110,112,113,115,116,117,118,120,
    128,129,130,131,132,133,134,
    141,142,146,148,153,
    639,641,643,644,
    650,651,652,653,654,
    655,656,657,659,661,
    663,664,665,666,
    667,675,
    683,684,
    692,700,
    708,709,
    717,725,733,
    741,
    749,757,765,
    766,774,782,
    783,791,799,
    800,808,816
  ),
  end = c(
    4,5,7,9,11,20,27,29,31,32,33,42,57,72,81,84,87,
    89,91,93,94,96,98,102,105,106,
    107,108,109,111,112,114,115,116,117,119,120,
    128,129,130,131,132,133,134,
    141,145,146,152,153,
    640,642,643,645,
    650,651,652,653,654,
    655,656,658,660,662,
    663,664,665,666,
    674,682,
    683,691,
    699,707,
    708,711,
    724,732,740,
    748,
    756,764,765,
    773,781,782,
    790,798,799,
    807,815,816
  ),
  col_names = c(
    "Ano","Trimestre","UF","Capital","RM_RIDE","UPA","Estrato",
    "V1008","V1014","V1022","V1023","V1030","V1031","V1032","V1034","posest","posest_sxi",
    "V2001","V2003","V2005","V2007","V2008","V20081","V20082","V2009","V2010",
    "V3001","V3002","V3002A","V3003A","V3005A","V3006","V3006A","V3007","V3008","V3009A","V3010",
    "V4001","V4002","V4003","V4004","V4005","V4006A","V4008",
    "V4009","V4010","V4012","V4013","V40132A",
    "VD2002","VD2003","VD2004","VD2006",
    "VD4001","VD4002","VD4003","VD4004A","VD4005",
    "VD4007","VD4008","VD4009","VD4010","VD4011",
    "VD4012","VD4013","VD4014","VD4015",
    "VD4016","VD4017",
    "VD4018","VD4019",
    "VD4020","VD4022",
    "VD4030","VD4031",
    "VD4046","VD4047","VD4048",
    "VD4052",
    "VD5001","VD5002","VD5003",
    "VD5004","VD5005","VD5006",
    "VD5007","VD5008","VD5009",
    "VD5010","VD5011","VD5012"
  )
)

pnadc23 <- read_fwf(
  file      = ARQUIVO_PNADC23,
  col_positions = colunas,
  col_types = cols(.default = col_character()),
  trim_ws   = TRUE  
)

# ============================================================
# 2. CONVERSÃO DE TIPOS 
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    across(
      c(RM_RIDE, UF, V2007, V2009, V2010,
        V4008, VD4008, V4010, V4013, VD4016, V1032),
      ~ as.numeric(na_if(trimws(.), ""))
    )
  )

pnadc23 <- pnadc23 %>%
  mutate(
    # VD4016 armazenado em reais (igual ao layout 2022 — sem divisão por 100).
    VD4016m = VD4016
  )
# ============================================================
# 3. VARIÁVEIS AUXILIARES
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    peso = V1032
  )

# ============================================================
# 4. SEXO x RAÇA
# V2007: 1=Homem, 2=Mulher
# V2010: 1=Branca, 2=Preta, 3=Amarela, 4=Parda, 5=Indígena
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    SexoRaca = case_when(
      V2007 == 1 & V2010 %in% c(1, 3) ~ 1L,  # Homem branco/amarelo
      V2007 == 2 & V2010 %in% c(1, 3) ~ 2L,  # Mulher branca/amarela
      V2007 == 1 & V2010 %in% c(2, 4) ~ 3L,  # Homem preto/pardo
      V2007 == 2 & V2010 %in% c(2, 4) ~ 4L,  # Mulher preta/parda
      V2007 %in% c(1,2) & V2010 == 5 ~ NA_integer_,  # indígena explicitamente excluído
      TRUE ~ NA_integer_
    )
  )

# ============================================================
# 5. SETORES DA ECONOMIA
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Setor_Agricolas = if_else(V4013 >= 1000 & V4013 <= 4999, 1L, 0L),
    
    Setor_IndModerna = if_else(V4013 %in% c(
      18000,19010,19020,19030,20010,20020,20090,20999,21000,22010,22020,
      24001,24002,24003,24999,25001,25002,26010,26020,26030,26041,26042,
      26999,27010,27090,27999,28000,29001,29002,29003,30010,30020,30030,
      30090,30999,33001,33002
    ), 1L, 0L),  
    
    Setor_IndTradicional = if_else(V4013 %in% c(
      5000,6000,7001,7002,8001,8002,8009,8999,9000,10010,10021,10022,
      10030,10091,10092,10093,10099,10999,11000,12000,13001,13002,13999,
      14001,14002,14999,15011,15012,15020,16001,16002,17001,17002,17999,
      23010,23091,23099,31000
    ), 1L, 0L),
    
    Setor_ConstCivil = if_else(V4013 %in% c(41000,42000,43000,43999), 1L, 0L),
    
    Setor_IndUtilidPublica = if_else(
      V4013 %in% c(35010,35021,35022,36000,37000,38000,39000), 1L, 0L),
    
    Setor_Artesao = if_else(
      V4013 %in% c(32001,32002,32003,32009,32999), 1L, 0L),
    
    Setor_Comercio = if_else(V4013 >= 45000 & V4013 <= 48999, 1L, 0L),
    
    Setor_Transportes = if_else(V4013 >= 49000 & V4013 <= 54000, 1L, 0L),
    
    Setor_Hotel_Alimento = if_else(V4013 >= 55000 & V4013 <= 56999, 1L, 0L),
    
    Setor_Serv_Adm = if_else(
      (V4013 >= 58000 & V4013 <= 79000) |
        (V4013 >= 82001 & V4013 <= 82009) |
        (V4013 >= 94010 & V4013 <= 94099) |
        V4013 == 99000,
      1L, 0L
    ),
    
    Setor_Vigilancia = if_else(V4013 == 80000, 1L, 0L),
    
    Setor_Limpeza = if_else(
      V4013 %in% c(81011,81012,81013,96010,96030), 1L, 0L),
    
    Setor_Adm_Pub = if_else(V4013 >= 84011 & V4013 <= 84999, 1L, 0L),
    
    Setor_Educacao = if_else(V4013 >= 85011 & V4013 <= 85999, 1L, 0L),
    
    Setor_Saude = if_else(V4013 >= 86001 & V4013 <= 88000, 1L, 0L),
    
    Setor_Arte_Esporte = if_else(V4013 >= 90000 & V4013 <= 93020, 1L, 0L),
    
    Setor_Manutencao = if_else(V4013 %in% c(95010,95030), 1L, 0L),
    
    Setor_Beleza = if_else(V4013 %in% c(96020,96090), 1L, 0L),
    
    Setor_Serv_Domest = if_else(V4013 == 97000, 1L, 0L)
  )

# ============================================================
# 6. EMPREGADOR + INICIALIZAÇÃO Nova_CAT
# VD4008 = 4 → Empregador (variável bruta, não derivada)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Empregador = if_else(!is.na(VD4008) & VD4008 == 4, 1L, 0L),
    Nova_CAT   = NA_integer_
  )

# ============================================================
# 7. CLASSE DIRIGENTE (11, 12, 13)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Nova_CAT = case_when(
      
      # 11: Grandes empregadores
      Empregador == 1 & !is.na(VD4016m) & VD4016m >= 7758.09 ~ 11L,
      
      # 12: Dirigentes do setor público
      Empregador == 0 &
        V4010 %in% c(110, 411, 511, 1111, 1112, 2612) ~ 12L,
      
      Empregador == 0 &
        V4010 %in% c(1120,1211,1212,1213,1219,
                     1221,1222,1223,
                     1321,1322,1323,1324,
                     1330,1342,1345,1346,1349) &
        VD4008 == 3 ~ 12L,
      
      # 13: Dirigentes privados
      Empregador == 0 &
        V4010 %in% c(1120,1211,1212,1213,
                     1221,1222,1223,
                     1321,1322,1323,1324,
                     1330,1342,1345,1346,1349) &
        VD4008 %in% c(1, 5, 6) ~ 13L,
      
      TRUE ~ NA_integer_
    )
  )

# ============================================================
# 8. CLASSE MÉDIA-ALTA (21..26)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2211,2212,2230,2240),
      21L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2141,2142,2143,2144,2145,2146,2149,
                     2151,2152,2153,2161,2162,2164,2165),
      22L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2411,2412,2413,
                     2421,2422,2423,2424,
                     2431,2432,2433,2434,
                     2611,2619,2631),
      23L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2511,2512,2513,2514,2519,
                     2521,2522,2523,2529),
      24L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 & V4010 == 2310,
      25L, Nova_CAT),
    
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2111,2112,2113,2114,2120,
                     2131,2132,2133,2250,2632,2633),
      26L, Nova_CAT)
  )

# ============================================================
# 9. CLASSE MÉDIA-MÉDIA (31..35)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    # 31: Pequenos empregadores
    Nova_CAT = if_else(
      Empregador == 1 & !is.na(VD4016m) & VD4016m < 7758.09,
      31L, Nova_CAT),
    
    # 32
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2163,2166,2621,2622,2636,
                     2641,2642,2643,
                     2651,2652,2653,2654,2655,2656,2659),
      32L, Nova_CAT),
    
    # 33
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2221,2261,2262,2263,2264,2265,2266,2267,2269,
                     2320,2330,2341,2342,2351,2634,2635),
      33L, Nova_CAT),
    
    # 34
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(1113,1114,1311,1312,1341,1343,1344,
                     1411,1412,1420,1431,1439,
                     3121,3122,3123,3341,5151,5222),
      34L, Nova_CAT),
    
    # 35
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(210,412,512,
                     3351,3352,3353,3354,3355,3359,
                     3411,3412,5412,5413),
      35L, Nova_CAT)
  )
# ============================================================
# 10. CLASSE MÉDIA-BAIXA (41..46)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    # 41
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3311,3312,3313,3314,3315,
                     3321,3322,3323,3324,
                     3331,3332,3333,3334,3339,5113),
      41L, Nova_CAT),
    
    # 42
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3111,3112,3113,3114,3115,3116,3117,3118,3119,
                     3131,3132,3133,3134,3135,3139,
                     3141,3142,3143,
                     3151,3152,3153,3154,3155,
                     3511,3512,3513,3514,3521,3522,
                     3240,5111,7515),
      42L, Nova_CAT),
    
    # 43
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2222,3211,3212,3213,3214,3221,3222,3230,
                     3251,3252,3253,3254,3255,3256,3257,3258,3259),
      43L, Nova_CAT),
    
    # 44
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(2352,2353,2354,2355,2356,2359,5165),
      44L, Nova_CAT),
    
    # 45
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3342,3343,3344,4110,4120,4131,4132,
                     4211,4212,4213,4214,4221,4222,4223,4224,4225,4226,4227,4229,
                     4311,4312,4313,4321,4322,
                     4411,4412,4413,4414,4415,4416,4419),
      45L, Nova_CAT),
    
    # 46
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(3413,3421,3422,3423,3431,3432,3433,3434,3435,
                     5161,5241,
                     7312,7313,7314,7316,7317,7318,7319),
      46L, Nova_CAT)
  )

# ============================================================
# 11. PROLETARIADO DA INDÚSTRIA (51, 52)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    # 51
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(7211,7212,7213,7214,7215,
                     7221,7222,7223,7224,
                     7231,7232,7233,
                     7321,7322,7323,7541,
                     8121,8122,8131,8132,8141,8142,8181,8189,
                     8211,8212,8219),
      51L, Nova_CAT),
    
    # 52
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(7511,7512,7513,7514,7516,
                     7521,7523,
                     7531,7532,7533,7534,7535,7536,
                     7542,7543,7544,
                     8111,8112,8113,8114,8143,
                     8151,8152,8153,8154,8155,8156,8157,8159,8160,
                     8171,8172,8182,9311),
      52L, Nova_CAT)
  )

# ============================================================
# 12. PROLETARIADO DOS SERVIÇOS (61..67)
# Nota: 8321 (motoboy/entregador) → 81 se fora de 49030; 62 se em 49030
#       8322, 4323 → 61 fora de 49030; 62 dentro de 49030
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    # 61: Transportes de cargas e logística
    Nova_CAT = if_else(
      Empregador == 0 & (
        V4010 %in% c(8311,8312,8332,8341,8350,9332,9333) |
          (V4010 == 8322 & !is.na(V4013) & V4013 != 49030) |
          (V4010 == 4323 & !is.na(V4013) & V4013 != 49030)
      ),
      61L, Nova_CAT),
    
    # 62: Transportes de passageiros
    Nova_CAT = if_else(
      Empregador == 0 & (
        V4010 %in% c(5112, 8331) |
          (V4010 == 8321 & !is.na(V4013) & V4013 == 49030) |
          (V4010 == 8322 & !is.na(V4013) & V4013 == 49030) |
          (V4010 == 4323 & !is.na(V4013) & V4013 == 49030)
      ),
      62L, Nova_CAT),
    
    # 63: Comércio
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5211,5221,5223,5230,5242,5244,5245,5249,9334,9623),
      63L, Nova_CAT),
    
    # 64: Manutenção
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5411,7126,7127,7234,7311,7315,7412,7421,9622),
      64L, Nova_CAT),
    
    # 65: Vigilância
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5414, 5419),
      65L, Nova_CAT),
    
    # 66: Alimentação
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5120,5131,5132,5246,9411,9412),
      66L, Nova_CAT),
    
    # 67: Cuidado pessoal
    Nova_CAT = if_else(
      Empregador == 0 &
        V4010 %in% c(5141,5142,5162,5163,5164,5168,5169,
                     5311,5312,5321,5322,5329),
      67L, Nova_CAT)
  )

# ============================================================
# 13. PROLETARIADO DA CONSTRUÇÃO (71)
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Nova_CAT = if_else(
      is.na(Nova_CAT) &
        Empregador == 0 &
        !is.na(V4010) &
        V4010 %in% c(
          7111,7112,7113,7114,7115,7119,
          7121,7122,7123,7124,7125,
          7131,7132,7133,
          7411,7413,7422,7522,
          8342,9312,9313
        ),
      71L, Nova_CAT
    )
  )
# ============================================================
# 14. SUBPROLETARIADO (81..84) e TRABALHADORES RURAIS 
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    
    # ==============================
    # 81: Entregadores / delivery
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        (
          V4010 %in% c(9331, 9621) |
            (V4010 == 8321 & !is.na(V4013) & V4013 != 49030)
        ),
      81L, Nova_CAT
    ),
    
    # ==============================
    # 82: Limpeza
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5153, 9112, 9121, 9122, 9123, 9129, 9611, 9612, 9613),
      82L, Nova_CAT
    ),
    
    # ==============================
    # 83: Ambulantes
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5212, 5243, 9510, 9520),
      83L, Nova_CAT
    ),
    
    # ==============================
    # 84: Domésticos
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(5152, 9111),
      84L, Nova_CAT
    ),
    
    # ==============================
    # 91: Trabalhadores rurais
    # ==============================
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 &
        V4010 %in% c(
          6111,6112,6114,
          6121,6122,6123,6129,
          6130,
          6210,
          6221,6224,6225,
          9211,9212,9213,9214,9215,9216,
          9624
        ),
      91L, Nova_CAT
    )
  )
# ============================================================
# 15. CASOS ESPECIAIS: ocupações ambíguas reclassificadas por setor
# Ocupações: 7549, 8183, 8343, 8344, 9321, 9329, 9629
# Lógica: setor define a classe; setores são mutuamente exclusivos,
#         então apenas uma condição é verdadeira por pessoa.
# ============================================================

OCUP_ESPECIAIS <- c(7549, 8183, 8343, 8344, 9321, 9329, 9629)

pnadc23 <- pnadc23 %>%
  mutate(
    
    # ==============================
    # CASOS ESPECIAIS (com proteção!)
    # ==============================
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Artesao),
      46L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndModerna),
      51L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndTradicional),
      52L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Transportes),
      61L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Comercio),
      63L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_ConstCivil),
      71L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_IndUtilidPublica),
      71L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Hotel_Alimento),
      66L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Serv_Adm),
      45L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Adm_Pub),
      35L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Educacao),
      44L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Saude),
      43L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Arte_Esporte),
      46L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Manutencao),
      64L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Beleza),
      67L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Vigilancia),
      65L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Limpeza),
      82L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Serv_Domest),
      84L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS & !is.na(Setor_Agricolas),
      91L, Nova_CAT),
    
    # fallback: setor ausente → comércio informal
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 0 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0,
      63L, Nova_CAT),
    
    # empregadores sem setor → renda
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 1 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0 &
        !is.na(VD4016m) & VD4016m >= 7758.09,
      11L, Nova_CAT),
    
    Nova_CAT = if_else(
      is.na(Nova_CAT) & Empregador == 1 & V4010 %in% OCUP_ESPECIAIS &
        !is.na(V4013) & V4013 == 0 &
        !is.na(VD4016m) & VD4016m < 7758.09,
      31L, Nova_CAT)
  )
# ============================================================
# 16. FRAÇÕES DE CLASSE + POP_OCUPADA + RM10
# RM10: Regiões metropolitanas + DF
# ============================================================

pnadc23 <- pnadc23 %>%
  mutate(
    Nova_Frac_Classe = case_when(
      Nova_CAT %in% c(11,12,13)          ~ 1L,
      Nova_CAT %in% c(21,22,23,24,25,26) ~ 2L,
      Nova_CAT %in% c(31,32,33,34,35)    ~ 3L,
      Nova_CAT %in% c(41,42,43,44,45,46) ~ 4L,
      Nova_CAT %in% c(51,52)             ~ 5L,
      Nova_CAT %in% c(61,62,63,64,65,66,67) ~ 6L,
      Nova_CAT %in% c(71)                ~ 7L,
      Nova_CAT %in% c(81,82,83,84)       ~ 8L,
      Nova_CAT %in% c(91)                ~ 9L,
      TRUE ~ NA_integer_
    ),
    
    Pop_ocupada = if_else(!is.na(VD4002) & VD4002 == 1, 1L, 0L),
    
    RM10 = if_else(
      RM_RIDE %in% c(15,23,26,29,31,33,35,41,43) | UF == 53,
      1L, 0L
    )
  )

# ============================================================
# 17. DIAGNÓSTICO: trabalhadores sem classe (Nova_CAT = NA)
# ============================================================

sem_classe <- pnadc23 %>%
  filter(
    RM10 == 1,
    V2009 >= 14,
    Pop_ocupada == 1,   # ✅ ESSENCIAL
    !is.na(SexoRaca),
    is.na(Nova_CAT)
  )

cat("\n=== Trabalhadores RM10 ocupados sem Nova_CAT ===\n")
cat("N (linhas):", nrow(sem_classe), "\n")
cat("Peso total:", sum(sem_classe$peso, na.rm = TRUE), "\n")
cat("\nDistribuição VD4008 (sem classe):\n")
print(table(sem_classe$VD4008, useNA = "always"))
cat("\nTop 20 V4010 (sem classe):\n")
print(sort(table(sem_classe$V4010, useNA = "always"), decreasing = TRUE)[1:20])
cat("\nDistribuição VD4001 (ocupados=1):\n")
print(table(sem_classe$VD4001, useNA = "always"))

# ============================================================
# 18. FILTRO AMOSTRAL
# ============================================================

# Base fiel ao SPSS
pnadc23_filtrado <- pnadc23 %>%
  filter(
    RM10 == 1,
    V2009 >= 14,
    Pop_ocupada == 1
  )

# Base para análise por sexo/raça
pnadc23_analise <- pnadc23_filtrado %>%
  filter(!is.na(SexoRaca))

# ============================================================
# 19. DICIONÁRIOS DE RÓTULOS
# ============================================================

dicionario_ncat <- tribble(
  ~Nova_CAT, ~Nova_CAT_label,
  11L, "Grandes empregadores",
  12L, "Dirigentes do setor público",
  13L, "Dirigentes do setor privado",
  21L, "Profissionais da medicina",
  22L, "Profissionais da engenharia e da arquitetura",
  23L, "Profissionais da gestão e dos negócios",
  24L, "Profissionais da tecnologia da informação",
  25L, "Professores universitários",
  26L, "Profissionais das ciências (naturais, sociais e humanas)",
  31L, "Pequenos empregadores",
  32L, "Profissionais da comunicação e das artes",
  33L, "Profissionais dos serviços pessoais ou sociais",
  34L, "Gerentes e supervisores",
  35L, "Agentes da administração e segurança públicas",
  41L, "Agentes comerciais",
  42L, "Técnicos em processos produtivos e de suporte",
  43L, "Técnicos e agentes da saúde",
  44L, "Agentes de capacitação",
  45L, "Trabalhadores do apoio administrativo",
  46L, "Artesãos e agentes da cultura, da arte, do desporto e da religião",
  51L, "Operários da indústria moderna",
  52L, "Operário da indústria tradicional",
  61L, "Trabalhadores dos transportes de cargas e logísticas",
  62L, "Trabalhadores dos transportes de passageiros",
  63L, "Trabalhadores do comércio",
  64L, "Trabalhadores dos serviços de reparo e manutenção",
  65L, "Trabalhadores dos serviços de vigilância",
  66L, "Trabalhadores dos serviços de alimentação e alojamento",
  67L, "Trabalhadores dos serviços do cuidado e da beleza pessoal",
  71L, "Operários da construção civil e dos serviços de utilidade pública",
  81L, "Trabalhadores dos serviços de entrega",
  82L, "Trabalhadores dos serviços de limpeza",
  83L, "Trabalhadores ambulantes",
  84L, "Trabalhadores domésticos",
  91L, "Trabalhadores da agricultura, pecuária, silvicultura etc."
)

dicionario_frac <- tribble(
  ~Nova_Frac_Classe, ~Nova_Frac_Classe_label,
  1L, "Classe dirigente",
  2L, "Classe média-alta",
  3L, "Classe média-média",
  4L, "Classe média-baixa",
  5L, "Proletariado da indústria",
  6L, "Proletariado dos serviços",
  7L, "Proletariado da produção do ambiente construído",
  8L, "Subproletariado",
  9L, "Trabalhadores rurais"
)

pnadc23_filtrado <- pnadc23_filtrado %>%
  mutate(
    SexoRacaLabel = factor(
      SexoRaca,
      levels = c(1,2,3,4),
      labels = c("Homens Brancos","Mulheres Brancas","Homens Negros","Mulheres Negras")
    )
  ) %>%
  left_join(dicionario_ncat, by = "Nova_CAT") %>%
  left_join(dicionario_frac, by = "Nova_Frac_Classe") %>%
  mutate(
    Nova_CAT_label = factor(
      Nova_CAT_label,
      levels = dicionario_ncat$Nova_CAT_label
    ),
    Nova_Frac_Classe_label = factor(
      Nova_Frac_Classe_label,
      levels = dicionario_frac$Nova_Frac_Classe_label
    )
  )

# ============================================================
# 20. TABELAS DE OUTPUT
# ============================================================
tabela_ncat <- pnadc23_filtrado %>%
  group_by(Nova_CAT, SexoRacaLabel) %>%   # 🔴 REMOVE label daqui
  summarise(total_pond = sum(peso, na.rm = TRUE), .groups = "drop") %>%
  
  tidyr::complete(
    Nova_CAT,
    SexoRacaLabel,
    fill = list(total_pond = 0)
  ) %>%
  
  left_join(dicionario_ncat, by = "Nova_CAT") %>%  # 🔴 JOIN AQUI
  
  pivot_wider(
    names_from  = SexoRacaLabel,
    values_from = total_pond,
    values_fill = 0
  ) %>%
  
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE),
    Output = paste0(Nova_CAT, ",00 ", Nova_CAT_label)
  ) %>%
  
  arrange(Nova_CAT)
# === Tabela por Fração de Classe ===

tabela_frac <- pnadc23_filtrado %>%
  filter(!is.na(Nova_Frac_Classe), !is.na(SexoRacaLabel)) %>%
  group_by(Nova_Frac_Classe, SexoRacaLabel) %>%  # <- REMOVE label daqui
  summarise(total_pond = sum(peso, na.rm = TRUE), .groups = "drop") %>%
  tidyr::complete(
    Nova_Frac_Classe,
    SexoRacaLabel,
    fill = list(total_pond = 0)
  ) %>%
  left_join(dicionario_frac, by = "Nova_Frac_Classe") %>%  # <- JOIN AQUI
  pivot_wider(
    names_from  = SexoRacaLabel,
    values_from = total_pond,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE),
    Output = paste0(Nova_Frac_Classe, ",00 ", Nova_Frac_Classe_label)
  ) %>%
  arrange(Nova_Frac_Classe) %>%
  select(Output, everything(), -Nova_Frac_Classe, -Nova_Frac_Classe_label)

# === Tabela combinada (frações + NCATs, ordenada hierarquicamente) ===
tabela_final <- bind_rows(tabela_frac, tabela_ncat) %>%
  mutate(
    codigo = suppressWarnings(as.numeric(sub("^([0-9]+),00.*", "\\1", Output))),
    ordem_principal  = ifelse(!is.na(codigo) & codigo < 10, codigo, floor(codigo / 10)),
    ordem_secundaria = ifelse(!is.na(codigo) & codigo < 10, 0L, codigo)
  ) %>%
  arrange(ordem_principal, ordem_secundaria) %>%
  select(-codigo, -ordem_principal, -ordem_secundaria)

#DIAGNOSTICO - CADE CLASSE DIRIGENTE?
pnadc23 %>%
  filter(Empregador == 1) %>%
  summarise(n = n(), peso = sum(peso, na.rm = TRUE))

pnadc23 %>%
  filter(Empregador == 1, VD4016m >= 7758.09) %>%
  summarise(n = n(), peso = sum(peso, na.rm = TRUE))

pnadc23 %>%
  filter(Empregador == 1, VD4016m >= 7758.09) %>%
  count(Nova_CAT)

pnadc23 %>%
  count(VD4008)

pnadc23 %>%
  count(V4010, sort = TRUE) %>%
  head(20)
pnadc23_filtrado %>%
  count(Nova_CAT)
# ============================================================
# 21. SALVAR CSV
# ============================================================

pasta_saida <- dirname(rstudioapi::getSourceEditorContext()$path)
if (!nchar(pasta_saida)) pasta_saida <- getwd()

write.csv(tabela_final, file.path(pasta_saida, "tabela_final_2023.csv"), row.names = FALSE)

write.csv2(tabela_ncat, file.path(pasta_saida, "tabela_ncat_2023.csv"), row.names = FALSE)

cat("\nArquivos salvos em:", pasta_saida, "\n")

summary(pnadc23$VD4016m)
