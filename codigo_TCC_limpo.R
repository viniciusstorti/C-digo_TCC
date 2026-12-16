setwd("C:/Users/User/OneDrive/Desktop/TCC/Códigos")

#--------------------Pacotes--------------------#

#install.packages("PNSIBGE")

library(pacman)
library(stringr)
library(patchwork)
library(car)
library(knitr)
library(WeightedROC)
p_load(survey,ggplot2,dplyr,tictoc,foreign,forcats,tidyverse,vroom,data.table,
       purrr,readxl,SAScii,pander,xtable, psych,reshape2,stringr,openxlsx, PNSIBGE)

#--------------------Banco de dados--------------------#

dadosPNS_base <- get_pns(year = 2019, selected = TRUE, design = TRUE)

dadosPNS <- dadosPNS_base

# Criando variáveis auxiliares para cálculo da estimativa

dadosPNS <- transform(dadosPNS, Pais = as.factor("Brasil"))
dadosPNS$Pais <- factor(dadosPNS$Pais, levels = c("Brasil"))

dadosPNS <- transform(
  dadosPNS,
  GR = as.factor(
    ifelse(substr(x = UPA_PNS, start = 1, stop = 1) == "1", "Norte",
           ifelse(substr(x = UPA_PNS, start = 1, stop = 1) == "2", "Nordeste",
                  ifelse(substr(x = UPA_PNS, start = 1, stop = 1) == "3", "Sudeste",
                         ifelse(substr(x = UPA_PNS, start = 1, stop = 1) == "4", "Sul",
                                ifelse(substr(x = UPA_PNS, start = 1, stop = 1) == "5", "Centro-oeste", NA)))))))

dadosPNS$GR <- factor(
  dadosPNS$GR,
  levels = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-oeste"))

# Criando variáveis de tempo relacionadas à atividade física e lazer

dadosPNS <- transform(
  dadosPNS,
  NP04001 = ifelse(is.na(P04001) | P04001 == 9, 0, as.integer(P04001)))

dadosPNS <- transform(
  dadosPNS,
  NP04101 = ifelse(is.na(P04101) | P04101 == 99, 0, as.integer(P04101)))

dadosPNS <- transform(
  dadosPNS,
  NP04102 = ifelse(is.na(P04102) | P04102 == 99, 0, as.integer(P04102)))

dadosPNS <- transform(
  dadosPNS,
  tempo_deslocamento_trabalho = NP04001 * (NP04101 * 60 + NP04102))

dadosPNS <- transform(
  dadosPNS,
  NP035 = ifelse(is.na(P035) | P035 == 9, 0, as.integer(P035)))

dadosPNS <- transform(
  dadosPNS,
  NP03701 = ifelse(is.na(P03701) | P03701 == 99, 0, as.integer(P03701)))

dadosPNS <- transform(
  dadosPNS,
  NP03702 = ifelse(is.na(P03702) | P03702 == 99, 0, as.integer(P03702)))

dadosPNS <- transform(
  dadosPNS,
  tempo_lazer_semana =
    ifelse(
      is.na(P036), 0,
      ifelse(
        P036 == "Caminhada (não vale para o trabalho)" |
          P036 == "Caminhada em esteira" |
          P036 == "Hidroginástica" |
          P036 == "Ginástica / localizada/pilates/alongamento/ioga" |
          P036 == "Natação" |
          P036 == "Artes marciais e luta" |
          P036 == "Bicicleta/bicicleta ergométrica" |
          P036 == "Voleibol" |
          P036 == "Dança (com o objetivo de praticar atividade física)" |
          P036 == "Outro" |
          P036 == "Ignorado",
        NP035 * (NP03701 * 60 + NP03702),
        ifelse(
          P036 == "Corrida/cooper" |
            P036 == "Corrida em esteira" |
            P036 == "Musculação" |
            P036 == "Ginástica aeróbica/spinning/step/jump" |
            P036 == "Futebol" |
            P036 == "Basquetebol" |
            P036 == "Tênis",
          2 * NP035 * (NP03701 * 60 + NP03702),
          0))))

dadosPNS <- transform(
  dadosPNS,
  NP03904 = ifelse(is.na(P03904) | P03904 == 9, 0, as.integer(P03904)))

dadosPNS <- transform(
  dadosPNS,
  NP03905 = ifelse(is.na(P03905) | P03905 == 99, 0, as.integer(P03905)))

dadosPNS <- transform(
  dadosPNS,
  NP03906 = ifelse(is.na(P03906) | P03906 == 99, 0, as.integer(P03906)))

dadosPNS <- transform(
  dadosPNS,
  tempo_trabalho = NP03904 * (NP03905 * 60 + NP03906))

dadosPNS <- transform(
  dadosPNS,
  NP042 = ifelse(is.na(P042) | P042 == 9, 0, as.integer(P042)))

dadosPNS <- transform(
  dadosPNS,
  NP04301 = ifelse(is.na(P04301) | P04301 == 99, 0, as.integer(P04301)))

dadosPNS <- transform(
  dadosPNS,
  NP04302 = ifelse(is.na(P04302) | P04302 == 99, 0, as.integer(P04302)))

dadosPNS <- transform(
  dadosPNS,
  tempo_deslocamento_atividade_habitual = NP042 * (NP04301 * 60 + NP04302))


#--------------------Pegando banco só com adultos e ajeitando variáveis--------------------#

#Objeto com população adulta

adultosPNS <- subset(dadosPNS, C008 >= 18 & C008 < 999 & !is.na(P034))
svymean(~I(C008 < 18), adultosPNS, na.rm = TRUE)

#Tirando NA da variável salário

adultosPNS <- update(adultosPNS, 
                     VDF004 = factor(VDF004, exclude = NULL) 
)

levels(adultosPNS$variables$VDF004)[is.na(levels(adultosPNS$variables$VDF004))] <- "Sem informação"

#Criando tempo total de atividade física

adultosPNS <- transform(
  adultosPNS,
  tempo_total_atividade =
    tempo_deslocamento_trabalho +
    tempo_lazer_semana +
    tempo_trabalho +
    tempo_deslocamento_atividade_habitual)

#Criando indicadores principais

adultosPNS <- transform(
  adultosPNS,
  insuficientemente_ativo = as.integer(tempo_total_atividade < 150))

adultosPNS <- transform(
  adultosPNS,
  suficientemente_ativo = as.integer(tempo_total_atividade >= 150))

adultosPNS <- transform(
  adultosPNS,
  atividade_fisica_lazer = as.integer(tempo_lazer_semana >= 150))

adultosPNS$variables <- adultosPNS$variables %>% 
  mutate(Idade = cut(C008, breaks = c(0, 24, 39, 59, Inf),
                     labels = c("De 18 a 24 anos", "De 25 a 39 anos", 
                                "De 40 a 59 anos", "60 anos ou mais"), 
                     include.lowest = TRUE))

# Variáveis de doenças crônicas

doenca_vars <- c(
  "Q00201",  # hipertensão
  "Q03001",  # diabetes
  "Q060",    # colesterol alto
  "Q06306",  # doença do coração
  "Q068",    # AVC
  "Q074",    # asma
  "Q079",    # artrite/reumatismo
  "Q084",    # problema crônico de coluna
  "Q088",    # DORT
  "Q092",    # depressão
  "Q11604",  # doença pulmonar crônica
  "Q120",    # câncer
  "Q124"     # insuficiência renal crônica
)

mat_doencas <- adultosPNS$variables[doenca_vars]

mat_indicadora <- data.frame(
  lapply(mat_doencas, function(x) {
    x <- as.character(x)
    ifelse(
      x == "Sim", 1,
      ifelse(x == "Não", 0, NA)
    )
  })
)

n_doencas_cronicas <- rowSums(mat_indicadora, na.rm = TRUE)
n_respostas_validas <- rowSums(!is.na(mat_indicadora))

doenca_cronica <- ifelse(
  n_doencas_cronicas >= 1,
  "Sim",
  ifelse(
    n_respostas_validas >= 1,
    "Não",
    NA))

adultosPNS <- update(
  adultosPNS,
  n_doencas_cronicas = n_doencas_cronicas,
  doenca_cronica = factor(
    doenca_cronica,
    levels = c("Não", "Sim")))

# Revisão da variável doença cronica

lapply(
  adultosPNS$variables[doenca_vars],
  table,
  useNA = "ifany"
)

adultosPNS$variables %>%
  transmute(
    n_NA = is.na(Q00201) +
      is.na(Q03001) +
      is.na(Q060)
  ) %>%
  count(n_NA)

with(
  adultosPNS$variables,
  table(
    Hipertensao_NA = is.na(Q00201),
    Diabetes_NA = is.na(Q03001),
    Colesterol_NA = is.na(Q060)
  )
)

rm(mat_doencas, mat_indicadora, doenca_cronica, doenca_vars, n_doencas_cronicas, n_respostas_validas)

# Agregando as variáveis ocupação e condição na força de trabalho

adultosPNS$variables <- transform(
  adultosPNS$variables,
  condicao_trabalho = ifelse(
    is.na(VDE002), 
    as.character(VDE001), 
    paste(VDE001, VDE002, sep = " / ")
  )
)

# Transformando ignorados em NA

adultosPNS <- transform(
  adultosPNS,
  C009 = factor(
    ifelse(C009 == "Ignorado", NA, as.character(C009))),
  C011 = factor(
    ifelse(C011 == "Ignorado", NA, as.character(C011))),
  C01001 = factor(
    ifelse(C01001 == "Ignorado", NA, as.character(C01001))),
  VDF004 = factor(
    ifelse(VDF004 == "Sem informação", NA, as.character(VDF004))),
  N001 = factor(
    ifelse(N001 == "Ignorado", NA, as.character(N001))),
  N00101 = factor(
    ifelse(N00101 == "Ignorado", NA, as.character(N00101))),
  P046 = factor(
    ifelse(P046 == "Ignorado", NA, as.character(P046))),
  P04701 = factor(
    ifelse(P04701 == "Ignorado", NA, as.character(P04701))),
  P04801 = factor(
    ifelse(P04801 == "Ignorado", NA, as.character(P04801))),
  P04902 = factor(
    ifelse(P04902 == "Ignorado", NA, as.character(P04902))))

table(adultosPNS$variables$C009, useNA = "ifany")
table(adultosPNS$variables$C011, useNA = "ifany")
table(adultosPNS$variables$C01001, useNA = "ifany")
table(adultosPNS$variables$VDF004, useNA = "ifany")
table(adultosPNS$variables$N001, useNA = "ifany")
table(adultosPNS$variables$N00101, useNA = "ifany")

table(adultosPNS$variables$P046, useNA = "ifany")
table(adultosPNS$variables$P04701, useNA = "ifany")
table(adultosPNS$variables$P04801, useNA = "ifany")
table(adultosPNS$variables$P04902, useNA = "ifany")

# Separando bancos por regiões

co <- subset(adultosPNS, GR == "Centro-oeste")
SE <- subset(adultosPNS, GR == "Sudeste")
NE <- subset(adultosPNS, GR == "Nordeste")
NO <- subset(adultosPNS, GR == "Norte")
S <- subset(adultosPNS, GR == "Sul")
svytable(~GR, design = SE)

# Teste

insuficientementeAtivos <- subset(
  adultosPNS,
  insuficientemente_ativo == 1
)

teste <- svymean(
  ~C011,
  design = insuficientementeAtivos,
  na.rm = TRUE
)

coef(teste)

sum(coef(teste))

rm(teste, insuficientementeAtivos)

# arrumando níveis

adultosPNS$variables$N001 <- factor(
  adultosPNS$variables$N001, 
  levels = c("Muito boa", "Boa", "Regular", "Ruim", "Muito ruim")
)

adultosPNS$variables$N00101 <- factor(
  adultosPNS$variables$N00101, 
  levels = c("Muito boa", "Boa", "Regular", "Ruim", "Muito ruim")
)

# Filtrando regiões

# CO + NO + NE
# CONONE <- subset(
#   adultosPNS,
#   GR %in% c("Centro-oeste", "Norte", "Nordeste")
# )

# SE + S
# SES <- subset(
#   adultosPNS,
#   GR %in% c("Sudeste", "Sul")
# )
# 
# svytable(~GR, design = CONONE)
# svytable(~GR, design = SES)

# Salvando base em excel
# write.xlsx(
#   adultosPNS$variables,
#   file = "adultosPNS.xlsx"
# )

#--------------------Análise Descritiva Geral--------------------#

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + GR + V0026 + doenca_cronica + N001 + N00101,
  design = adultosPNS,
  na.rm = TRUE)

tabela_perfil_populacao <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  adultosPNS,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + GR + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  adultosPNS,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + GR + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral <- tabela_perfil_populacao_insuficiente %>% 
  left_join(tabela_perfil_populacao_suficiente, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao, by = "Categoria")

names(tabela_pop_geral) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                             "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                             "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao, tabela_perfil_populacao_insuficiente, tabela_perfil_populacao_suficiente)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho", "GR",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

#Indicadores principais por Brasil e Região: Insuficientemente ativo

proporcao_insuficientemente_ativo <- survey::svybys(
  formula = ~insuficientemente_ativo,
  bys = ~Pais + GR,
  design = adultosPNS,
  FUN = svymean,
  vartype = c("se", "cv", "ci"),
  keep.names = FALSE,
  na.rm = TRUE)

tabela_insuficiente <- bind_rows(proporcao_insuficientemente_ativo)

names(tabela_insuficiente)[2] <- "Estimativa"

tabela_insuficiente <- tabela_insuficiente %>%
  mutate(
    Indicador = "Insuficientemente ativo",
    Localidade = ifelse(is.na(GR), as.character(Pais), as.character(GR)),
    `Estimativa (%)` = round(Estimativa * 100, 2),
    `IC 95% inferior (%)` = round(ci_l * 100, 2),
    `IC 95% superior (%)` = round(ci_u * 100, 2),
    `CV (%)` = round(cv * 100, 2)) %>%
  dplyr::select(
    Indicador,
    Localidade,
    `Estimativa (%)`,
    `IC 95% inferior (%)`,
    `IC 95% superior (%)`,
    `CV (%)`)

rm(proporcao_insuficientemente_ativo)

#Proporção das variáveis P046, P04701, P04801, P04902 em relação a região e Brasil

##########
#Brasil
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  adultosPNS,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)


# FUNÇÃO PARA EXTRAIR E FORMATAR OS DADOS

extrair_dados_pesquisa <- function(nome_variavel, objeto_svymean) {
  # Extrai as métricas e multiplica por 100 para transformar em %
  proporcao <- coef(objeto_svymean) * 100
  ic <- confint(objeto_svymean) * 100
  cv_val <- cv(objeto_svymean) * 100
  
  # Cria o Data Frame formatado
  df <- data.frame(
    Variavel = nome_variavel,
    Categoria = names(proporcao),
    Proporcao_Perc = round(proporcao, 2),
    IC_Inferior_Perc = round(ic[, 1], 2),
    IC_Superior_Perc = round(ic[, 2], 2),
    CV_Perc = round(cv_val, 2)
  )
  
  # Limpa o nome das linhas
  rownames(df) <- NULL 
  return(df)
}


# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_BR <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_BR %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%

  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

##########
#CO
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  co,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)

# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_CO <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_CO %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%
  
  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

##########
#NE
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  NE,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)

# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_NE <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_NE %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%
  
  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

##########
#NO
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  NO,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)

# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_NO <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_NO %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%
  
  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

##########
#S
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  S,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)

# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_S <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_S %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%
  
  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

##########
#SE
##########

options(survey.lonely.psu = "adjust")

insuficientementeAtivos <- subset(
  SE,
  insuficientemente_ativo == 1
)

# Apenas quem conhece algum programa público

participantes_P048 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim"
)

# Apenas quem conhece, mas NÃO participa

motivos_P049 <- subset(
  insuficientementeAtivos,
  P04701 == "Sim" & P04801 == "Não"
)

# P046 

media_P046 <- svymean(~P046, design = insuficientementeAtivos, na.rm = TRUE)

# P04701 

media_P04701 <- svymean(~P04701, design = insuficientementeAtivos, na.rm = TRUE)

# P04801 

media_P04801 <- svymean(~P04801, design = participantes_P048, na.rm = TRUE)

# P04902

media_P04902 <- svymean(~P04902, design = motivos_P049, na.rm = TRUE)

# GERANDO E UNINDO A TABELA FINAL

tabela_P046   <- extrair_dados_pesquisa("P046", media_P046)
tabela_P04701 <- extrair_dados_pesquisa("P04701", media_P04701)
tabela_P04801 <- extrair_dados_pesquisa("P04801", media_P04801)
tabela_P04902 <- extrair_dados_pesquisa("P04902", media_P04902)

# Empilha todas as tabelas em uma só

tabela_final_SE <- rbind(
  tabela_P046, 
  tabela_P04701, 
  tabela_P04801, 
  tabela_P04902
)

rm(motivos_P049, participantes_P048, tabela_P046, tabela_P04701, tabela_P04801, tabela_P04902, media_P046, media_P04701,
   media_P04801, media_P04902)

# latex

indicadores <- c("P046", "P04701", "P04801", "P04902")

tabela_latex <- tabela_final_SE %>%
  mutate(
    Categoria = str_remove(
      Categoria,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    
    Categoria = paste0("& \\hspace*{1.5em} ", Categoria),
    
    across(
      where(is.numeric),
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC (95%)` = paste0("[", IC_Inferior_Perc, "; ", IC_Superior_Perc, "]"),
    
    IC_Inferior_Perc = NULL,
    IC_Superior_Perc = NULL
  ) %>%
  
  select(
    Variavel,
    Categoria, 
    `Proporção (%)` = Proporcao_Perc, 
    `IC (95%)`, 
    `CV (%)` = CV_Perc
  )

codigo_latex <- kable(
  tabela_latex, 
  format = "latex", 
  booktabs = TRUE, 
  escape = FALSE,
  align = "llccc" 
)

codigo_latex <- gsub("\\\\\\\\", "\\\\\\\\*", codigo_latex)

cat(codigo_latex)

#--------------------Análise Descritiva Regiões--------------------#

################
#Centro-Oeste
################

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = co,
  na.rm = TRUE)

tabela_perfil_populacao_CO <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  co,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente_co <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  co,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente_co <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral_co <- tabela_perfil_populacao_insuficiente_co %>% 
  left_join(tabela_perfil_populacao_suficiente_co, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao_CO, by = "Categoria")

names(tabela_pop_geral_co) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                             "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                             "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao_CO, tabela_perfil_populacao_insuficiente_co, tabela_perfil_populacao_suficiente_co)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral_co

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

################
#Norte
################

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = NO,
  na.rm = TRUE)

tabela_perfil_populacao_NO <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  NO,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente_NO <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  NO,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente_NO <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral_NO <- tabela_perfil_populacao_insuficiente_NO %>% 
  left_join(tabela_perfil_populacao_suficiente_NO, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao_NO, by = "Categoria")

names(tabela_pop_geral_NO) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                                "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                                "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao_NO, tabela_perfil_populacao_insuficiente_NO, tabela_perfil_populacao_suficiente_NO)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral_NO

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

################
#Nordeste
################

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = NE,
  na.rm = TRUE)

tabela_perfil_populacao_NE <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  NE,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente_NE <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  NE,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente_NE <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral_NE <- tabela_perfil_populacao_insuficiente_NE %>% 
  left_join(tabela_perfil_populacao_suficiente_NE, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao_NE, by = "Categoria")

names(tabela_pop_geral_NE) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                                "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                                "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao_NE, tabela_perfil_populacao_insuficiente_NE, tabela_perfil_populacao_suficiente_NE)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral_NE

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

################
#Sul
################

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = S,
  na.rm = TRUE)

tabela_perfil_populacao_S <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  S,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente_S <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  S,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente_S <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral_S <- tabela_perfil_populacao_insuficiente_S %>% 
  left_join(tabela_perfil_populacao_suficiente_S, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao_S, by = "Categoria")

names(tabela_pop_geral_S) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                                "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                                "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao_S, tabela_perfil_populacao_insuficiente_S, tabela_perfil_populacao_suficiente_S)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral_S

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

################
#Sudeste
################

# Perfil populacional

perfil_populacao <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = SE,
  na.rm = TRUE)

tabela_perfil_populacao_SE <- data.frame(
  Categoria = names(coef(perfil_populacao)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao)), 2))

rm(perfil_populacao)

# Perfil populacional da população insuficientemente ativa

insuficientementeAtivos <- subset(
  SE,
  insuficientemente_ativo == 1)

perfil_populacao_insuficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = insuficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_insuficiente_SE <- data.frame(
  Categoria = names(coef(perfil_populacao_insuficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_insuficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_insuficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_insuficiente)), 2))

rm(insuficientementeAtivos, perfil_populacao_insuficiente)

# Perfil populacional da população suficientemente ativa

suficientementeAtivos <- subset(
  SE,
  suficientemente_ativo == 1)

perfil_populacao_suficiente <- svymean(
  x = ~C006 + Idade + C009 + C011 + C01001 + VDD004A + VDF004 + condicao_trabalho + V0026 + doenca_cronica + N001 + N00101,
  design = suficientementeAtivos,
  na.rm = TRUE)

tabela_perfil_populacao_suficiente_SE <- data.frame(
  Categoria = names(coef(perfil_populacao_suficiente)),
  `Estimativa (%)` = round(100 * as.numeric(coef(perfil_populacao_suficiente)), 2),
  `IC 95% inferior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 1], 2),
  `IC 95% superior (%)` = round(100 * confint(perfil_populacao_suficiente)[, 2], 2),
  `CV (%)` = round(100 * as.numeric(cv(perfil_populacao_suficiente)), 2))

rm(suficientementeAtivos, perfil_populacao_suficiente)

# Juntando as três tabelas acima

tabela_pop_geral_SE <- tabela_perfil_populacao_insuficiente_SE %>% 
  left_join(tabela_perfil_populacao_suficiente_SE, by = "Categoria") %>% 
  left_join(tabela_perfil_populacao_SE, by = "Categoria")

names(tabela_pop_geral_SE) <- c("Categorias", "Prop - insuf", "IC Inferior - insuf", "IC Superior - insuf", "CV - Insuf",
                                "Prop - suf", "IC Inferior - suf", "IC Superior - suf", "CV - suf",
                                "Prop - geral", "IC Inferior - geral", "IC Superior - geral", "CV - geral")

rm(tabela_perfil_populacao_SE, tabela_perfil_populacao_insuficiente_SE, tabela_perfil_populacao_suficiente_SE)

# Ajustando tabela

ordem_nivel <- c(
  "Muito boa", "Boa", "Regular", "Ruim", "Muito ruim", "Ignorado")

tabela_latex <- tabela_pop_geral_SE

idx <- grep("^N001(?!01)", tabela_latex$Categorias, perl = TRUE)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N001"),
    ordem_nivel
  ))],
]

idx <- grep("^N00101", tabela_latex$Categorias)

tabela_latex[idx, ] <- tabela_latex[
  idx[order(match(
    str_remove(tabela_latex$Categorias[idx], "^N00101(01)?"),
    ordem_nivel
  ))],
]

indicadores <- c(
  "C006", "C009", "Idade", "C011",
  "doenca_cronica", "C01001",
  "VDD004A", "condicao_trabalho",
  "V0026", "N001", "N00101", "VDF004"
)

tabela_latex <- tabela_latex %>%
  mutate(
    Categorias = str_remove(Categorias, "^N00101(01)?"),
    Categorias = str_remove(
      Categorias,
      paste0("^(", paste(indicadores, collapse = "|"), ")")
    ),
    Categorias = paste0("\\AltRow \\hspace*{1.5em} ", Categorias),
    
    across(
      -Categorias,
      ~ str_replace_all(sprintf("%.2f", .), "\\.", ",")
    ),
    
    `IC Inferior - insuf` = paste0(
      "[",`IC Inferior - insuf`, "; ", `IC Superior - insuf`,"]"
    ),
    `IC Superior - insuf` = NULL,
    
    `IC Inferior - suf` = paste0(
      "[",`IC Inferior - suf`, "; ", `IC Superior - suf`,"]"
    ),
    `IC Superior - suf` = NULL,
    
    `IC Inferior - geral` = paste0(
      "[",`IC Inferior - geral`, "; ", `IC Superior - geral`,"]"
    ),
    `IC Superior - geral` = NULL
  )

apply(tabela_latex, 1, function(x)
  cat(paste(x, collapse = " & "), "\\\\\n")
)

#--------------------Gráficos--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = adultosPNS,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  ) +
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 14,
      color = "black",
      lineheight = 0.9
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_intrução.png", plot = g4, width = 12, height = 6.5, dpi = 300)

#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 14,
      color = "black",
      lineheight = 0.9
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_salário.png", plot = g6, width = 12, height = 6.5, dpi = 300)

#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_estado_civil.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 17)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_força_trabalho.png", plot = g8, width = 6, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_doença_crônica.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_Idade.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_conjuge.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/Brasil/grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

#--------------------Gráficos Centro-Oeste--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = co,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente_co <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente_co) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_racacor-CO.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_sexo-CO.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6.5) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  )+
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_intrução-CO.png", plot = g4, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_salário-CO.png", plot = g6, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_estado_civil-CO.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_força_trabalho-CO.png", plot = g8, width = 10, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_localidade-CO.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_doença_crônica_CO.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_Idade-CO.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_conjuge-CO.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente_co %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/CO/grafico_N001-CO.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

#  limpando

rm(tabela_perfil_populacao_insuficiente_co)

#--------------------Gráficos Norte--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = NO,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente_NO <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente_NO) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_racacor-NO.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_sexo-NO.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6.5) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  )+
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_intrução-NO.png", plot = g4, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_salário-NO.png", plot = g6, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_estado_civil-NO.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_força_trabalho-NO.png", plot = g8, width = 10, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_localidade-NO.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_doença_crônica-NO.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_Idade-NO.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_conjuge-NO.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente_NO %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NO/grafico_N001-NO.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

rm(tabela_perfil_populacao_insuficiente_NO)

#--------------------Gráficos Nordeste--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = NE,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente_NE <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente_NE) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_racacor-NE.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_sexo-NE.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6.5) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  )+
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_intrução-NE.png", plot = g4, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_salário-NE.png", plot = g6, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_estado_civil-NE.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_força_trabalho-NE.png", plot = g8, width = 10, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_localidade-NE.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_doença_crônica-NE.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_Idade-NE.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_conjuge-NE.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente_NE %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/NE/grafico_N001-NE.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

rm(tabela_perfil_populacao_insuficiente_NE)

#--------------------Gráficos Sul--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = S,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente_S <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente_S) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_racacor-S.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_sexo-S.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6.5) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  )+
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_intrução-S.png", plot = g4, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_salário-S.png", plot = g6, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_estado_civil-S.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_força_trabalho-S.png", plot = g8, width = 10, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_localidade-S.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_doença_crônica-S.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_Idade-S.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_conjuge-S.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente_S %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/S/grafico_N001-S.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

rm(tabela_perfil_populacao_insuficiente_S)

#--------------------Gráficos Sudeste--------------------#

# Tabelas para os gráficos

variaveis <- c(
  "C006", "C009", "Idade", "C011", "doenca_cronica",
  "C01001", "VDD004A", "condicao_trabalho",
  "VDF004", "GR", "V0026", "N001", "N00101"
)

resultados <- lapply(variaveis, function(var) {
  
  resultado <- svyby(
    formula = ~insuficientemente_ativo,
    by = as.formula(paste0("~", var)),
    design = SE,
    FUN = svymean,
    na.rm = TRUE,
    vartype = c("ci", "cv")
  )
  
  data.frame(
    Categoria = paste0(var, resultado[[var]]),
    `Estimativa (%)` = round(
      100 * resultado$insuficientemente_ativo, 2
    ),
    `IC 95% inferior (%)` = round(
      100 * resultado$ci_l, 2
    ),
    `IC 95% superior (%)` = round(
      100 * resultado$ci_u, 2
    ),
    `CV (%)` = round(
      100 * resultado$cv, 2
    )
  )
})

tabela_perfil_populacao_insuficiente_SE <- do.call(
  rbind,
  resultados
)

rownames(tabela_perfil_populacao_insuficiente_SE) <- NULL

#Gráfico para os insuficientes por raça e cor

grafico_C009 <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^C009", Categoria)) %>%
  mutate(Categoria = gsub("^C009", "", Categoria))

g2 <- ggplot(
  grafico_C009,
  aes(
    x = reorder(Categoria, -Estimativa....),
    y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  labs(
    x = "Raça/Cor",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_C009$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C009)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_racacor-SE.png", plot = g2, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_racacor.png", plot = g2, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por sexo

grafico_C006 <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^C006", Categoria)) %>%
  mutate(Categoria = gsub("^C006", "", Categoria))

g3 <- ggplot(grafico_C006, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  labs(
    x = "Sexo",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_C006$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_C006)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_sexo-SE.png", plot = g3, width = 6, height = 4, dpi = 300)
#ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_sexo.png", plot = g3, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por intrução

grafico_instrucao <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^VDD004A", Categoria)) %>%
  mutate(Categoria = gsub("^VDD004A", "", Categoria))

ordem_desejada <- c(
  "Sem instrução", 
  "Fundamental incompleto ou equivalente", 
  "Fundamental completo ou equivalente", 
  "Médio incompleto ou equivalente", 
  "Médio completo ou equivalente", 
  "Superior incompleto ou equivalente", 
  "Superior completo"
)

grafico_instrucao <- grafico_instrucao %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g4 <- ggplot(grafico_instrucao, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,        
    color = "black",    
    fontface = "bold",
    size = 6.5) +
  scale_x_discrete(
    labels = c(
      "Sem instrução" =
        "Sem\ninstrução",
      
      "Fundamental incompleto ou equivalente" =
        "Fundamental\nincompleto\nou equivalente",
      
      "Fundamental completo ou equivalente" =
        "Fundamental\ncompleto\nou equivalente",
      
      "Médio incompleto ou equivalente" =
        "Médio\nincompleto\nou equivalente",
      
      "Médio completo ou equivalente" =
        "Médio\ncompleto\nou equivalente",
      
      "Superior incompleto ou equivalente" =
        "Superior\nincompleto\nou equivalente",
      
      "Superior completo" =
        "Superior\ncompleto"
    )
  )+
  labs(
    x = "Nível de instrução", 
    y = "Prevalência (%)") +
  ylim(0, max(grafico_instrucao$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_instrucao)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_intrução-SE.png", plot = g4, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_instrução.png", plot = g4, width = 15, height = 8, dpi = 300)

#Gráfico para os insuficientes por salário

grafico_salario <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^VDF004", Categoria)) %>%
  mutate(Categoria = gsub("^VDF004", "", Categoria))

ordem_desejada <- c(
  "Até ¼ salário mínimo", 
  "Mais de ¼ até ½ salário mínimo", 
  "Mais de ½ até 1 salário mínimo", 
  "Mais de 1 até 2 salários mínimos", 
  "Mais de 2 até 3 salários mínimos", 
  "Mais de 3 até 5 salários mínimos", 
  "Mais de 5 salários mínimos"
)

grafico_salario <- grafico_salario %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g6 <- ggplot(grafico_salario, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = c(
      "Até ¼ salário mínimo" =
        "Até ¼\nsalário mínimo",
      
      "Mais de ¼ até ½ salário mínimo" =
        "Mais de ¼\naté ½ salário\nmínimo",
      
      "Mais de ½ até 1 salário mínimo" =
        "Mais de ½\naté 1 salário\nmínimo",
      
      "Mais de 1 até 2 salários mínimos" =
        "Mais de 1\naté 2 salários\nmínimos",
      
      "Mais de 2 até 3 salários mínimos" =
        "Mais de 2\naté 3 salários\nmínimos",
      
      "Mais de 3 até 5 salários mínimos" =
        "Mais de 3\naté 5 salários\nmínimos",
      
      "Mais de 5 salários mínimos" =
        "Mais de 5\nsalários mínimos"
    )
  ) +
  
  labs(
    x = "Renda domiciliar per capita",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_salario$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_salario)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_salário-SE.png", plot = g6, width = 14, height = 6.5, dpi = 300)
#ggsave("grafico_salário.png", plot = g6, width = 15, height = 8, dpi = 300) 

#Gráfico para os insuficientes por estado civil

grafico_estado_civil <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^C011", Categoria)) %>%
  mutate(Categoria = gsub("^C011", "", Categoria))

g7 <- ggplot(grafico_estado_civil, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 6) +
  scale_x_discrete(
    labels = c(
      "Viúvo(a)" = "Viúvo(a)",
      "Casado(a)" = "Casado(a)",
      "Divorciado(a) ou desquitado(a) ou separado(a) judicialmente" =
        "Divorciado(a)/\ndesquitado(a)/\nseparado(a)\njudicialmente",
      "Solteiro(a)" = "Solteiro(a)"
    )
  ) +
  labs(
    x = "Estado civil",
    y = "Prevalência (%)"
  ) +
  ylim(
    0,
    max(grafico_estado_civil$IC.95..superior....) + 10
  ) +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.85
    )
  )

rm(grafico_estado_civil)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_estado_civil-SE.png", plot = g7, width = 6, height = 4.3, dpi = 300)
#ggsave("grafico_ec.png", plot = g7, width = 6, height = 4.3, dpi = 300)

#Gráfico para os insuficientes por ocupação

grafico_forca <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^condicao_trabalhoPessoas", Categoria)) %>%
  mutate(Categoria = gsub("^condicao_trabalhoPessoas", "", Categoria))

ordem_desejada <- c(
  " fora da força de trabalho",
  " na força de trabalho / Pessoas desocupadas",
  " na força de trabalho / Pessoas Ocupadas"
)

grafico_forca <- grafico_forca %>%
  mutate(Categoria = factor(Categoria, levels = ordem_desejada))

g8 <- ggplot(
  grafico_forca,
  aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)
) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(
      ymin = IC.95..inferior....,
      ymax = IC.95..superior....
    ),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(
      y = IC.95..superior....,
      label = sprintf("%.2f%%", Estimativa....)
    ),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6.5
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      dplyr::case_when(
        grepl("fora da força de trabalho", x, ignore.case = TRUE) ~
          "Fora da força de\ntrabalho",
        
        grepl("desocupad", x, ignore.case = TRUE) ~
          "Desocupado(a)",
        
        grepl("ocupad", x, ignore.case = TRUE) ~
          "Ocupado(a)",
        
        TRUE ~ x
      )
    }
  ) +
  
  labs(
    x = "Situação ocupacional",
    y = "Prevalência (%)"
  ) +
  
  ylim(
    0,
    max(grafico_forca$IC.95..superior....) + 10
  ) +
  
  theme_minimal(base_size = 18) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 24,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 24,
      face = "bold",
      color = "black",
      margin = margin(t = 15)
    ),
    
    axis.text.y = element_text(
      size = 20,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 18,
      color = "black",
      lineheight = 0.85
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

rm(grafico_forca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_força_trabalho-SE.png", plot = g8, width = 10, height = 4, dpi = 300)
# ggsave("grafico_força_trabalho.png", plot = g8, width = 10, height = 4.5, dpi = 300)

#Gráfico para os insuficientes por localidade

grafico_localidade <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^V0026", Categoria)) %>%
  mutate(Categoria = gsub("^V0026", "", Categoria))

g9 <- ggplot(grafico_localidade, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de domicílio",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_localidade$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_localidade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_localidade-SE.png", plot = g9, width = 6, height = 4, dpi = 300)
#ggsave("grafico_localidade.png", plot = g9, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por doença crônica

grafico_doenca <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^doenca_cronica", Categoria)) %>%
  mutate(Categoria = gsub("^doenca_cronica", "", Categoria))

g10 <- ggplot(grafico_doenca, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Doença crônica",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_doenca$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_doenca)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_doença_crônica-SE.png", plot = g10, width = 6, height = 4, dpi = 300)
#ggsave("grafico_dc.png", plot = g10, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por idade

grafico_idade <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^Idade", Categoria)) %>%
  mutate(Categoria = gsub("^Idade", "", Categoria))

ordem_idades <- c(
  "De 18 a 24 anos",
  "De 25 a 39 anos",
  "De 40 a 59 anos",
  "60 anos ou mais"
)

grafico_idade <- grafico_idade %>%
  mutate(Categoria = factor(Categoria, levels = ordem_idades))

g11 <- ggplot(grafico_idade, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,
    color = "black",
    fontface = "bold",
    size = 6
  ) +
  
  scale_x_discrete(
    labels = c(
      "De 18 a 24 anos" = "De 18 a\n24 anos",
      "De 25 a 39 anos" = "De 25 a\n39 anos",
      "De 40 a 59 anos" = "De 40 a\n59 anos",
      "60 anos ou mais" = "60 anos\nou mais"
    )
  ) +
  
  labs(
    x = "Idade",
    y = "Prevalência (%)"
  ) +
  
  ylim(0, max(grafico_idade$IC.95..superior....) + 10) +
  
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.y = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 20,
      face = "bold",
      color = "black",
      margin = margin(t = 12)
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 15,
      color = "black",
      lineheight = 0.9
    )
  )



rm(grafico_idade)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_Idade-SE.png", plot = g11, width = 6, height = 4, dpi = 300)
#ggsave("grafico_idade.png", plot = g11, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por mora com conjuge

grafico_conjuge <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^C01001", Categoria)) %>%
  mutate(Categoria = gsub("^C01001", "", Categoria))

g12 <- ggplot(grafico_conjuge, aes(x = reorder(Categoria, -Estimativa....), y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Situação de coabitação",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_conjuge$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_conjuge)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_conjuge-SE.png", plot = g12, width = 6, height = 4, dpi = 300)
#ggsave("grafico_mcc.png", plot = g12, width = 6, height = 4, dpi = 300)

#Gráfico para os insuficientes por como avalia sua saúde (N001)

grafico_N001 <- tabela_perfil_populacao_insuficiente_SE %>%
  filter(grepl("^N001", Categoria) & !grepl("^N00101", Categoria)) %>%
  mutate(Categoria = gsub("^N001", "", Categoria))

ordem_saude <- c(
  "Muito boa", 
  "Boa", 
  "Regular", 
  "Ruim", 
  "Muito ruim"
)

grafico_N001 <- grafico_N001 %>%
  mutate(Categoria = factor(Categoria, levels = ordem_saude))

g14 <- ggplot(grafico_N001, aes(x = Categoria, y = Estimativa....)) +
  geom_col(fill = "#4472C4") +
  geom_errorbar(
    aes(ymin = IC.95..inferior...., ymax = IC.95..superior....),
    width = 0.2,
    linewidth = 0.8,
    color = "black"
  ) +
  geom_text(
    aes(y = IC.95..superior...., label = sprintf("%.2f%%", Estimativa....)),
    vjust = -0.5,       
    color = "black",    
    fontface = "bold",
    size = 4) +
  labs(
    x = "Estado de saúde geral",
    y = "Prevalência (%)") +
  ylim(0, max(grafico_N001$IC.95..superior....) + 10) + 
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    
    axis.title = element_text(
      size = 20,
      face = "bold",
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 17,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 17,
      color = "black"
    )
  )

rm(grafico_N001)

ggsave("C:/Users/User/OneDrive/Desktop/TCC/Relatório final/Gráficos/SE/grafico_N001-SE.png", plot = g14, width = 6, height = 4, dpi = 300)
#ggsave("grafico_N001.png", plot = g14, width = 6, height = 4, dpi = 300)

rm(tabela_perfil_populacao_insuficiente_SE)

#--------------------Limpando--------------------#

rm(resultados, tabela_insuficiente, tabela_latex, tabela_pop_geral, tabela_pop_geral_co, tabela_pop_geral_NE, tabela_pop_geral_NO,
   tabela_pop_geral_S, tabela_pop_geral_SE, tabela_tempo_total, tabela_tempo_total_co, tabela_tempo_total_NE, tabela_tempo_total_NO,
   tabela_tempo_total_S, tabela_tempo_total_SE, design, figura1_co, figura1_NE, figura1_NO, figura1_S, figura1_SE, figura2_co,
   figura2_NE, figura2_NO, figura2_S, figura2_SE, g5, idx, indicadores, ordem_desejada, ordem_idades, ordem_nivel, ordem_saude, variaveis,
   tabela_perfil_populacao_insuficiente_co, tabela_perfil_populacao_insuficiente_NE, tabela_perfil_populacao_insuficiente_NO,
   tabela_perfil_populacao_insuficiente_S, tabela_perfil_populacao_insuficiente_SE)

#--------------------Regressão--------------------#

##########
#Brasil
##########

adultosPNS <- update(
  adultosPNS,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)

adultosPNS <- update(
  adultosPNS,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  GR = relevel(as.factor(GR), ref = "Sudeste"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_BR <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + GR + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = adultosPNS, 
  family = quasipoisson(link = "log")
)

summary(model_BR)
round(exp(cbind(coef(model_BR), confint(model_BR))),2)  

vif(model_BR)

# teste de wald global

teste_wald_global <- regTermTest(
  model_BR,
  ~ C006 + C009 + Idade + VDD004A_agrupada +
    GR + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global

# Teste de wald por variável

#Sexo

regTermTest(model_BR, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_BR, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_BR, ~ Idade, method = "Wald") #significativo

#Escolaridade

regTermTest(model_BR, ~ VDD004A_agrupada, method = "Wald") #não significativo

#Região

regTermTest(model_BR, ~ GR, method = "Wald") #significativo

#salário

regTermTest(model_BR, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_BR, ~ V0026, method = "Wald") #significativo

#Doença crônica

regTermTest(model_BR, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_BR, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_BR, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_BR, ~ N001, method = "Wald") #significativo

#Modelo BR final

model_BR_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + GR + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = adultosPNS, 
  family = quasipoisson(link = "log")
)

summary(model_BR_final)
round(exp(cbind(coef(model_BR_final), confint(model_BR_final))),2)  

vif(model_BR_final)

# teste de wald global final

teste_wald_global_f <- regTermTest(
  model_BR_final,
  ~ C006 + C009 + Idade +
    GR + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_f

# Teste de wald por variável

#Sexo

regTermTest(model_BR_final, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_BR_final, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_BR_final, ~ Idade, method = "Wald") #significativo

#Região

regTermTest(model_BR_final, ~ GR, method = "Wald") #significativo

#salário

regTermTest(model_BR_final, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_BR_final, ~ V0026, method = "Wald") #significativo

#Doença crônica

regTermTest(model_BR_final, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_BR_final, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_BR_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_BR_final, ~ N001, method = "Wald") #significativo

##########
#CO
##########

co <- update(
  co,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)

co <- update(
  co,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_Co <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = co, 
  family = quasipoisson(link = "log")
)

summary(model_Co)
round(exp(cbind(coef(model_Co), confint(model_Co))),2)  

vif(model_Co)

# teste de wald global

teste_wald_global_Co <- regTermTest(
  model_Co,
  ~ C006 + C009 + Idade + VDD004A_agrupada + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_Co

# Teste de wald por variável CO

#Sexo

regTermTest(model_Co, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_Co, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_Co, ~ Idade, method = "Wald") #Não significativo

#Escolaridade

regTermTest(model_Co, ~ VDD004A_agrupada, method = "Wald") #não significativo

#salário

regTermTest(model_Co, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_Co, ~ V0026, method = "Wald") #Não significativo

#Doença crônica

regTermTest(model_Co, ~ doenca_cronica, method = "Wald") #Não significativo

#Mora com o conjugê

regTermTest(model_Co, ~ C01001, method = "Wald") #Não significativo

#Condição trabalho

regTermTest(model_Co, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_Co, ~ N001, method = "Wald") #significativo

#modelo CO final

model_Co_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade +
    VDF004 + V0026 +
    condicao_trabalho + N001,
  design = co,
  family = quasipoisson(link = "log")
)

summary(model_Co_final)
round(exp(cbind(coef(model_Co_final), confint(model_Co_final))),2)  

vif(model_Co_final)

# teste de wald global CO final

teste_wald_global_Co_final <- regTermTest(
  model_Co_final,
  ~ C006 + C009 + Idade +
    VDF004 + V0026 +
    condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_Co_final

# Teste de wald por variável CO final

#Sexo

regTermTest(model_Co_final, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_Co_final, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_Co_final, ~ Idade, method = "Wald") #significativo

#salário

regTermTest(model_Co_final, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_Co_final, ~ V0026, method = "Wald") #Significativo

#Condição trabalho

regTermTest(model_Co_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_Co_final, ~ N001, method = "Wald") #significativo

##########
#NE
##########

NE <- update(
  NE,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)


NE <- update(
  NE,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_NE <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = NE, 
  family = quasipoisson(link = "log")
)

summary(model_NE)
round(exp(cbind(coef(model_NE), confint(model_NE))),2)  

vif(model_NE)

# teste de wald global NE

teste_wald_global_NE <- regTermTest(
  model_NE,
  ~ C006 + C009 + Idade + VDD004A_agrupada + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_NE

# Teste de wald por variável NE

#Sexo

regTermTest(model_NE, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_NE, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_NE, ~ Idade, method = "Wald") #Significativo

#Escolaridade

regTermTest(model_NE, ~ VDD004A_agrupada, method = "Wald") #Significativo

#salário

regTermTest(model_NE, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_NE, ~ V0026, method = "Wald") #significativo

#Doença crônica

regTermTest(model_NE, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_NE, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_NE, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_NE, ~ N001, method = "Wald") #significativo

#modelo final
model_NE_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = NE, 
  family = quasipoisson(link = "log")
)

summary(model_NE_final)
round(exp(cbind(coef(model_NE_final), confint(model_NE_final))),2)  

vif(model_NE_final)

# teste de wald global NE

teste_wald_global_NE_final <- regTermTest(
  model_NE_final,
  ~ C006 + C009 + Idade + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_NE_final

# Teste de wald por variável NE

#Sexo

regTermTest(model_NE_final, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_NE_final, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_NE_final, ~ Idade, method = "Wald") #Significativo

#salário

regTermTest(model_NE_final, ~ VDF004, method = "Wald") #significativo

#Situação de domicílio

regTermTest(model_NE_final, ~ V0026, method = "Wald") #significativo

#Doença crônica

regTermTest(model_NE_final, ~ doenca_cronica, method = "Wald") #Significativo

#Mora com o conjugê

regTermTest(model_NE_final, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_NE_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_NE_final, ~ N001, method = "Wald") #significativo


##########
#NO
##########

NO <- update(
  NO,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)

NO <- update(
  NO,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_NO <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = NO, 
  family = quasipoisson(link = "log")
)

summary(model_NO)
round(exp(cbind(coef(model_NO), confint(model_NO))),2)  

vif(model_NO)

# teste de wald global NO

teste_wald_global_NO <- regTermTest(
  model_NO,
  ~ C006 + C009 + Idade + VDD004A_agrupada + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_NO

# Teste de wald por variável NO

#Sexo

regTermTest(model_NO, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_NO, ~ C009, method = "Wald") #não significativo

#Idade

regTermTest(model_NO, ~ Idade, method = "Wald") #Significativo

#Escolaridade

regTermTest(model_NO, ~ VDD004A_agrupada, method = "Wald") #não Significativo

#salário

regTermTest(model_NO, ~ VDF004, method = "Wald") #não significativo

#Situação de domicílio

regTermTest(model_NO, ~ V0026, method = "Wald") #não significativo

#Doença crônica

regTermTest(model_NO, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_NO, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_NO, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_NO, ~ N001, method = "Wald") #significativo

model_NO_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + Idade + doenca_cronica + C01001 +
    condicao_trabalho + N001,
  design = NO,
  family = quasipoisson(link = "log")
)

summary(model_NO_final)
round(exp(cbind(coef(model_NO_final), confint(model_NO_final))),2)

vif(model_NO_final)

# teste de wald global NO final

teste_wald_global_NO_final <- regTermTest(
  model_NO_final,
  ~ C006 + Idade + doenca_cronica + C01001 +
    condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_NO_final

# Teste de wald por variável NO

#Sexo

regTermTest(model_NO_final, ~ C006, method = "Wald") #significativo

#Idade

regTermTest(model_NO_final, ~ Idade, method = "Wald") #Significativo

#Doença crônica

regTermTest(model_NO_final, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_NO_final, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_NO_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_NO_final, ~ N001, method = "Wald") #significativo

##########
#S
##########

S <- update(
  S,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)

S <- update(
  S,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_S <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = S, 
  family = quasipoisson(link = "log")
)

summary(model_S)
round(exp(cbind(coef(model_S), confint(model_S))),2)  

vif(model_S)

# teste de wald global S

teste_wald_global_S <- regTermTest(
  model_S,
  ~ C006 + C009 + Idade + VDD004A_agrupada + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_S

# Teste de wald por variável S

#Sexo

regTermTest(model_S, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_S, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_S, ~ Idade, method = "Wald") #Significativo

#Escolaridade

regTermTest(model_S, ~ VDD004A_agrupada, method = "Wald") #não Significativo

#salário

regTermTest(model_S, ~ VDF004, method = "Wald") #não significativo

#Situação de domicílio

regTermTest(model_S, ~ V0026, method = "Wald") #não significativo

#Doença crônica

regTermTest(model_S, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_S, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_S, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_S, ~ N001, method = "Wald") #significativo

model_S_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = S, 
  family = quasipoisson(link = "log")
)

summary(model_S_final)
round(exp(cbind(coef(model_S_final), confint(model_S_final))),2)  

vif(model_S_final)

# teste de wald global S final

teste_wald_global_S_final <- regTermTest(
  model_S_final,
  ~ C006 + C009 + Idade + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_S_final

# Teste de wald por variável S

#Sexo

regTermTest(model_S_final, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_S_final, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_S_final, ~ Idade, method = "Wald") #Significativo

#Doença crônica

regTermTest(model_S_final, ~ doenca_cronica, method = "Wald") #significativo

#Mora com o conjugê

regTermTest(model_S_final, ~ C01001, method = "Wald") #significativo

#Condição trabalho

regTermTest(model_S_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_S_final, ~ N001, method = "Wald") #significativo

##########
#SE
##########

SE <- update(
  SE,
  VDD004A_agrupada = factor(
    case_when(
      as.character(VDD004A) %in% c(
        "Sem instrução", 
        "Fundamental incompleto ou equivalente"
      ) ~ "Sem instrução / Fundamental incompleto",
      
      as.character(VDD004A) %in% c(
        "Fundamental completo ou equivalente", 
        "Médio incompleto ou equivalente"
      ) ~ "Fundamental completo / Médio incompleto",
      
      as.character(VDD004A) %in% c(
        "Superior incompleto ou equivalente", 
        "Superior completo"
      ) ~ "Superior completo ou incompleto",
      
      TRUE ~ as.character(VDD004A)
    ),
    levels = c(
      "Sem instrução / Fundamental incompleto",
      "Fundamental completo / Médio incompleto",
      "Médio completo ou equivalente",
      "Superior completo ou incompleto"
    )
  )
)

SE <- update(
  SE,
  C006 = relevel(as.factor(C006), ref = "Homem"),
  C009 = relevel(as.factor(C009), ref = "Parda"),
  Idade = relevel(as.factor(Idade), ref = "De 18 a 24 anos"),
  VDD004A_agrupada = relevel(as.factor(VDD004A_agrupada), ref = "Superior completo ou incompleto"),
  VDF004 = relevel(as.factor(VDF004), ref = "Mais de 5 salários mínimos"),
  #C011 = relevel(as.factor(C011), ref = "Solteiro(a)"),
  V0026 = relevel(as.factor(V0026), ref = "Urbano"),
  doenca_cronica = relevel(as.factor(doenca_cronica), ref = "Não"),
  C01001 = relevel(as.factor(C01001), ref = "Não"),
  condicao_trabalho = relevel(as.factor(condicao_trabalho), ref = "Pessoas na força de trabalho / Pessoas Ocupadas"),
  N001 = relevel(as.factor(N001), ref = "Muito boa")
)

model_SE <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + VDD004A_agrupada + 
    VDF004 + V0026 + doenca_cronica + C01001 + 
    condicao_trabalho + N001,
  design = SE, 
  family = quasipoisson(link = "log")
)

summary(model_SE)
round(exp(cbind(coef(model_SE), confint(model_SE))),2)  

vif(model_SE)

# teste de wald global SE

teste_wald_global_SE <- regTermTest(
  model_SE,
  ~ C006 + C009 + Idade + VDD004A_agrupada + VDF004 + V0026 + doenca_cronica +
    C01001 + condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_SE

# Teste de wald por variável SE

#Sexo

regTermTest(model_SE, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_SE, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_SE, ~ Idade, method = "Wald") #Significativo

#Escolaridade

regTermTest(model_SE, ~ VDD004A_agrupada, method = "Wald") #não Significativo

#salário

regTermTest(model_SE, ~ VDF004, method = "Wald") #não significativo

#Situação de domicílio

regTermTest(model_SE, ~ V0026, method = "Wald") #não significativo

#Doença crônica

regTermTest(model_SE, ~ doenca_cronica, method = "Wald") #não significativo

#Mora com o conjugê

regTermTest(model_SE, ~ C01001, method = "Wald") #não significativo

#Condição trabalho

regTermTest(model_SE, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_SE, ~ N001, method = "Wald") #significativo

model_SE_final <- svyglm(
  formula = insuficientemente_ativo ~ C006 + C009 + Idade + 
    condicao_trabalho + N001,
  design = SE, 
  family = quasipoisson(link = "log")
)

summary(model_SE_final)
round(exp(cbind(coef(model_SE_final), confint(model_SE_final))),2)  

vif(model_SE_final)

# teste de wald global SE

teste_wald_global_SE_final <- regTermTest(
  model_SE_final,
  ~ C006 + C009 + Idade + 
    condicao_trabalho + N001,
  method = "Wald"
)

teste_wald_global_SE_final

# Teste de wald por variável SE final

#Sexo

regTermTest(model_SE_final, ~ C006, method = "Wald") #significativo

#Raça

regTermTest(model_SE_final, ~ C009, method = "Wald") #significativo

#Idade

regTermTest(model_SE_final, ~ Idade, method = "Wald") #Significativo

#Condição trabalho

regTermTest(model_SE_final, ~ condicao_trabalho, method = "Wald") #significativo

#Autoavaliação de saúde

regTermTest(model_SE_final, ~ N001, method = "Wald") #significativo

#-------------------Curvas ROC--------------------#

##########
#BR
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_BR))
y <- as.numeric(model_BR$y)
w <- as.numeric(model_BR$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_br <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_br <- WeightedAUC(curva_roc_br)
auc_br

grafico_roc_br <- ggplot(curva_roc_br, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_br),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_br
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_br.png", plot = grafico_roc_br, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_BR_final))
y <- as.numeric(model_BR_final$y)
w <- as.numeric(model_BR_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_br_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_br_final <- WeightedAUC(curva_roc_br_final)
auc_br_final

grafico_roc_br_final <- ggplot(curva_roc_br_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_br_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_br_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_br_final.png", plot = grafico_roc_br_final, width = 4.4, height = 3.45, dpi = 300)
rm(y, w, p, ok)

##########
#CO
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_Co))
y <- as.numeric(model_Co$y)
w <- as.numeric(model_Co$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_co <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_co <- WeightedAUC(curva_roc_co)
auc_co

grafico_roc_co <- ggplot(curva_roc_co, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_co),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_co
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_co.png", plot = grafico_roc_co, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_Co_final))
y <- as.numeric(model_Co_final$y)
w <- as.numeric(model_Co_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_co_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_co_final <- WeightedAUC(curva_roc_co_final)
auc_co_final

grafico_roc_co_final <- ggplot(curva_roc_co_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_co_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_co_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_co_final.png", plot = grafico_roc_co_final, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

##########
#NO
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_NO))
y <- as.numeric(model_NO$y)
w <- as.numeric(model_NO$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_NO <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_NO <- WeightedAUC(curva_roc_NO)
auc_NO

grafico_roc_NO <- ggplot(curva_roc_NO, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_NO),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_NO
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_NO.png", plot = grafico_roc_NO, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_NO_final))
y <- as.numeric(model_NO_final$y)
w <- as.numeric(model_NO_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_NO_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_NO_final <- WeightedAUC(curva_roc_NO_final)
auc_NO_final

grafico_roc_NO_final <- ggplot(curva_roc_NO_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_NO_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_NO_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_NO_final.png", plot = grafico_roc_NO_final, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

##########
#NE
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_NE))
y <- as.numeric(model_NE$y)
w <- as.numeric(model_NE$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_NE <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_NE <- WeightedAUC(curva_roc_NE)
auc_NE

grafico_roc_NE <- ggplot(curva_roc_NE, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_NE),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_NE
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_NE.png", plot = grafico_roc_NE, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_NE_final))
y <- as.numeric(model_NE_final$y)
w <- as.numeric(model_NE_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_NE_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_NE_final <- WeightedAUC(curva_roc_NE_final)
auc_NE_final

grafico_roc_NE_final <- ggplot(curva_roc_NE_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_NE_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_NE_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_NE_final.png", plot = grafico_roc_NE_final, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

##########
#S
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_S))
y <- as.numeric(model_S$y)
w <- as.numeric(model_S$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_S <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_S <- WeightedAUC(curva_roc_S)
auc_S

grafico_roc_S <- ggplot(curva_roc_S, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_S),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_S
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_S.png", plot = grafico_roc_S, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_S_final))
y <- as.numeric(model_S_final$y)
w <- as.numeric(model_S_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_S_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_S_final <- WeightedAUC(curva_roc_S_final)
auc_S_final

grafico_roc_S_final <- ggplot(curva_roc_S_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_S_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_S_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_S_final.png", plot = grafico_roc_S_final, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

##########
#SE
##########

#Geral

# Valores do modelo
p <- as.numeric(fitted(model_SE))
y <- as.numeric(model_SE$y)
w <- as.numeric(model_SE$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_SE <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_SE <- WeightedAUC(curva_roc_SE)
auc_SE

grafico_roc_SE <- ggplot(curva_roc_SE, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_SE),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_SE
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_SE.png", plot = grafico_roc_SE, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)

#Final

# Valores do modelo
p <- as.numeric(fitted(model_SE_final))
y <- as.numeric(model_SE_final$y)
w <- as.numeric(model_SE_final$prior.weights)

# Verificar os pesos
sum(w == 0, na.rm = TRUE)
sum(w < 0, na.rm = TRUE)
# Interromper caso existam pesos negativos ou inválidos
if (any(w < 0, na.rm = TRUE) || any(!is.finite(w))) {
  stop("Existem pesos negativos ou inválidos. Verifique os pesos.")
}

# Manter observações válidas e pesos positivos
ok <- is.finite(p) & is.finite(y) & w > 0

# Calcular a curva ROC ponderada
curva_roc_SE_final <- WeightedROC(
  guess = p[ok],
  label = y[ok],
  weight = w[ok]
)

# Calcular a AUC
auc_SE_final <- WeightedAUC(curva_roc_SE_final)
auc_SE_final

grafico_roc_SE_final <- ggplot(curva_roc_SE_final, aes(x = FPR, y = TPR)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "gray20",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_line(
    color = "#4472C4",
    linewidth = 1.5,
    linetype = "solid",
    lineend = "round",
    linejoin = "round"
  ) +
  labs(
    subtitle = gsub(".", ",",
                    sprintf("AUC = %.3f", auc_SE_final),
                    fixed = TRUE),
    x = "1 - Especificidade",
    y = "Sensibilidade"
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.subtitle = element_text(
      hjust = 0.5,
      face = "bold",
      color = "#4472C4",
      size = 20,
      margin = margin(b = 10)
    ),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 0.7),
    plot.margin = margin(7, 25, 7, 9)
  )

grafico_roc_SE_final
ggsave("C:/Users/maria/OneDrive/Área de Trabalho/TCC/grafico_roc_SE_final.png", plot = grafico_roc_SE_final, width = 4.4, height = 3.45, dpi = 300)
rm(p, y, w, ok)
