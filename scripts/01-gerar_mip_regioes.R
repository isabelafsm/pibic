# Carregando os pacotes ---------------------------------------------------

library(readxl)
library(openxlsx)
library(dplyr)
library(tibble)
library(purrr)


# Importando as funções ---------------------------------------------------

source("R/01-criacao_da_matriz.R")

# Importando os dados -----------------------------------------------------

mip_27r_68s <- read_xlsx("dados/mip27r_68s.xlsx", sheet = 1, range = "A1:BXX1851") 

mip_27r_68s <- column_to_rownames(mip_27r_68s, var = "...1")

# Vetor com os setores 

setores <- read_xlsx("dados/mip27r_68s.xlsx", sheet = 2)

# Vetor com as regiões e seus códigos

regiao <- c(
  Norte = 1,
  Nordeste = 2,
  Sudeste = 3,
  Sul = 4,
  Centro_Oeste = 5
)

# Matriz de consumo intermediário -----------------------------------------

# 1- Separando a matriz 1836x1836

consumo_intermediario_1836x1836 <- mip_27r_68s[1:1836, 1:1836]

# 2- Gerando a matriz auxiliar 1

aux_1 <- funcao_auxiliar_1(consumo_intermediario_1836x1836, regiao["Centro_Oeste"])

# 3- Gerando a matriz soma linhas

soma_linhas <- aux_1 %*% as.matrix(consumo_intermediario_1836x1836)


# 4- Gerando a matriz auxiliar 2

aux_2 <- funcao_auxiliar_2(consumo_intermediario_1836x1836, regiao["Centro_Oeste"])


# 5- Gerando a matriz de consumo intermediário 136x136

consumo_intermediario_136x136 <- soma_linhas %*% aux_2


# Matriz de demanda final (exc. importações e impostos) -------------------

demanda_final_1836x12 <- mip_27r_68s[1:1836, 1837:1998]

demanda_final_136x12 <- funcao_demanda_final_1(demanda_final_1836x12, regiao["Centro_Oeste"])


# Criando a matriz das importações, impostos e VA --------------------------

m_imp_va_13x1836 <- mip_27r_68s[1837:1849, 1:1836]

m_imp_va_13x136 <- funcao_m_impostos_va(m_imp_va_13x1836)


# Criando a matriz de demanda final para o VA -----------------------------

demanda_final_13x162 <- mip_27r_68s[1837:1849, 1837:1998]

demanda_final_13x12 <- funcao_demanda_final_2(demanda_final_13x162, regiao["Centro_Oeste"])


# Gerando a matriz insumo-produto regiao x resto do BR --------------------

mip_final <- funcao_mip_final(consumo_intermediario_136x136, demanda_final_136x12, m_imp_va_13x136, demanda_final_13x12 )

# Adicionando a identificação dos setores

mip_final_exp <- as.data.frame(mip_final) 

# Exportando a matriz 
write.xlsx(mip_final, "dados_output/mip_final_centro_oeste.xlsx", colNames = TRUE, rowNames = TRUE)
