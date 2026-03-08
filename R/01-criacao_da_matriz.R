
# 1- Criação da matriz auxiliar 1 -----------------------------------------

funcao_auxiliar_1 <- function(matriz_original, codigo_regiao) {
nomes_cols_orig <- colnames(matriz_original)
  n_setores <- 68
  n_total_cols <- ncol(matriz_original)
  
  # 1- Nomes das linhas
  nomes_setores <- paste0("set", 1:n_setores)
  nomes_linhas <- c(
    paste0("Reg", codigo_regiao, "_", nomes_setores),
    paste0("RestoBrasil_", nomes_setores)
  )
  
  # 2- Inicializar matriz com zeros
  matriz_aux <- matrix(0, nrow = 136, ncol = n_total_cols,
                       dimnames = list(nomes_linhas, nomes_cols_orig))
  
  # 3- Identificar quais colunas pertencem à região de interesse (ex: Nordeste começa com 2)
 
  is_da_regiao <- substr(nomes_cols_orig, 4, 4) == as.character(codigo_regiao)
  
  # 4- Preenchimento
  for(s in 1:n_setores) {
    padrao_setor <- paste0("_set", s, "$")
    is_do_setor <- grepl(padrao_setor, nomes_cols_orig)
    
    # Colunas que representam a região de interesse e o setor S
    idx_regiao <- which(is_da_regiao & is_do_setor)
    if(length(idx_regiao) > 0) {
      matriz_aux[s, idx_regiao] <- 1
    }
    
    # Colunas que representam o resto do Brasil e o setor S
    idx_resto <- which(!is_da_regiao & is_do_setor)
    if(length(idx_resto) > 0) {
      matriz_aux[s + n_setores, idx_resto] <- 1
    }
  }
  
  return(matriz_aux)
}




# 2- Criação da matriz auxiliar 2 -----------------------------------------

funcao_auxiliar_2 <- function(matriz_original, codigo_regiao) {
  
  nomes_cols_orig <- colnames(matriz_original)
  n_setores <- 68
  n_total_linhas_orig <- nrow(matriz_original)
  
  # 1- Nomes das novas colunas agregadas (136)
  nomes_setores <- paste0("set", 1:n_setores)
  nomes_novas_cols <- c(
    paste0("Reg", codigo_regiao, "_", nomes_setores),
    paste0("RestoBrasil_", nomes_setores)
  )
  
  # 2- Inicializar matriz 1836 x 136 com zeros
  # Invertemos: 1836 linhas (estados) e 136 colunas (regiões agregadas)
  matriz_aux_col <- matrix(0, 
                           nrow = n_total_linhas_orig, 
                           ncol = 136,
                           dimnames = list(nomes_cols_orig, nomes_novas_cols))
  
  # 3- Identificar a região (dígito IBGE no 4º caractere de "regXX_...")
  is_da_regiao <- substr(nomes_cols_orig, 4, 4) == as.character(codigo_regiao)
  
  # 4- Preenchimento
  for(s in 1:n_setores) {
    padrao_setor <- paste0("_set", s, "$")
    is_do_setor <- grepl(padrao_setor, nomes_cols_orig)
    
    # Índices das LINHAS da matriz auxiliar que correspondem ao setor 's'
    idx_regiao <- which(is_da_regiao & is_do_setor)
    idx_resto  <- which(!is_da_regiao & is_do_setor)
    
    # No bloco da região de interesse (Colunas 1 a 68)
    if(length(idx_regiao) > 0) {
      matriz_aux_col[idx_regiao, s] <- 1
    }
    
    # No bloco do Resto do Brasil (Colunas 69 a 136)
    if(length(idx_resto) > 0) {
      matriz_aux_col[idx_resto, s + n_setores] <- 1
    }
  }
  
  return(matriz_aux_col)
}




# 3- Criação da matriz 1 de demanda final ---------------------------------

funcao_demanda_final_1 <- function(matriz_original, codigo_regiao) {
   
   # 1- Gerar a matriz demanda_final_136x162 e padronizar nome das colunas
   demanda_final_136x162 <- aux_1 %*% as.matrix(matriz_original)
   
   nomes_antigos <- colnames(demanda_final_136x162)
   
   colnames(demanda_final_136x162) <- paste0(
      substr(nomes_antigos, 1, 4),
      substr(nomes_antigos, 6, nchar(nomes_antigos))
   )
   
   nomes_cols_orig <- colnames(demanda_final_136x162)
   nomes_linhas_orig <- rownames(demanda_final_136x162)
  
  # 2- Definir os 6 componentes da demanda final
  componentes <- c("expo", "cadm", "cisf", "cfam", "fbcf", "vest")
  
  # 3- Definir os nomes das 12 novas colunas (Região Alvo vs Resto)
  novos_nomes_cols <- c(
    paste0("Reg", codigo_regiao, "_", componentes),
    paste0("RestoBrasil_", componentes)
  )
  
  # 4- Inicializar a matriz 136 x 12
  matriz_agg <- matrix(0, nrow = 136, ncol = 12,
                       dimnames = list(nomes_linhas_orig, novos_nomes_cols))
  
  # 5- Loop para somar as colunas correspondentes
  for (i in seq_along(componentes)) {
    comp <- componentes[i]
    
    # Padrão exato da Região de Interesse (ex: "reg2_expo")
    padrao_reg <- paste0("reg", codigo_regiao, "_", comp)
    
    # Padrão para o componente no Resto do Brasil (ex: "_expo" mas não da reg_alvo)
    # Buscamos todos que terminam com o componente e depois filtramos
    todas_do_componente <- which(grepl(paste0("_", comp, "$"), nomes_cols_orig))
    idx_reg   <- which(nomes_cols_orig == padrao_reg)
    idx_resto <- setdiff(todas_do_componente, idx_reg)
    
    # Soma colunas da Região de Interesse
    if(length(idx_reg) > 0) {
      if(length(idx_reg) > 1) {
        matriz_agg[, i] <- rowSums(demanda_final_136x162[, idx_reg])
      } else {
        matriz_agg[, i] <- demanda_final_136x162[, idx_reg]
      }
    }
    
    # Soma colunas do Resto do Brasil
    if(length(idx_resto) > 0) {
      if(length(idx_resto) > 1) {
        matriz_agg[, i + 6] <- rowSums(demanda_final_136x162[, idx_resto])
      } else {
        matriz_agg[, i + 6] <- demanda_final_136x162[, idx_resto]
      }
    }
  }
  
  return(matriz_agg)
}




# 4- Criação dos vetores de M, impostos e VA ------------------------------

funcao_m_impostos_va <- function(matriz_original){
   
   # 1- "Limpando" os nomes das linhas
   row.names(m_imp_va_13x1836) <- substr(row.names(m_imp_va_13x1836), 3, nchar(row.names(m_imp_va_13x1836)))
   
   # 2-  Criando os 13 vetores
   lista_vetores <- m_imp_va_13x1836 |> 
      split(seq(nrow(m_imp_va_13x1836))) |> 
      setNames(rownames(m_imp_va_13x1836))
   
   # 3- Multiplicando cada vetor pela auxiliar 2
   lista_resultados <- map(lista_vetores, ~ as.matrix(.x) %*% aux_2)
   
   
   # 4-  Empilhando os resultados em uma matriz
   m_imp_va_13x136 <- do.call(rbind, lista_resultados)
   
   return(m_imp_va_13x136)
}





# 5- Criação da matriz 2 de demanda final ---------------------------------

funcao_demanda_final_2 <- function(matriz_original, codigo_regiao) {
   
   # 1. Ajustar os nomes das linhas e colunas
   
   row.names(matriz_original) <- substr(row.names(matriz_original), 3, nchar(row.names(matriz_original)))
   
   
   nomes <- paste0(
      substr(colnames(matriz_original), 1, 4),
      substr(colnames(matriz_original), 6, nchar(colnames(matriz_original)))
   )
   
   colnames(matriz_original) <- nomes
   
   
   nomes_cols_orig <- colnames(matriz_original)
   nomes_linhas_orig <- rownames(matriz_original)
   
   # 2. Definir os 6 componentes da demanda final
   componentes <- c("expo", "cadm", "cisf", "cfam", "fbcf", "vest")
   
   # 3. Definir os nomes das 12 novas colunas (Região Alvo vs Resto)
   novos_nomes_cols <- c(
      paste0("Reg", codigo_regiao, "_", componentes),
      paste0("RestoBrasil_", componentes)
   )
   
   # 4. Inicializar a matriz 13 x 12
   matriz_agg <- matrix(0, nrow = 13, ncol = 12,
                        dimnames = list(nomes_linhas_orig, novos_nomes_cols))
   
   # 5. Loop para somar as colunas correspondentes
   for (i in seq_along(componentes)) {
      comp <- componentes[i]
      
      # Padrão exato da Região de Interesse (ex: "reg2_expo")
      padrao_reg <- paste0("reg", codigo_regiao, "_", comp)
      
      # Padrão para o componente no Resto do Brasil (ex: "_expo" mas não da reg_alvo)
      # Buscamos todos que terminam com o componente e depois filtramos
      todas_do_componente <- which(grepl(paste0("_", comp, "$"), nomes_cols_orig))
      idx_reg   <- which(nomes_cols_orig == padrao_reg)
      idx_resto <- setdiff(todas_do_componente, idx_reg)
      
      # Soma colunas da Região de Interesse
      if(length(idx_reg) > 0) {
         if(length(idx_reg) > 1) {
            matriz_agg[, i] <- rowSums(matriz_original[, idx_reg])
         } else {
            matriz_agg[, i] <- matriz_original[, idx_reg]
         }
      }
      
      # Soma colunas do Resto do Brasil
      if(length(idx_resto) > 0) {
         if(length(idx_resto) > 1) {
            matriz_agg[, i + 6] <- rowSums(matriz_original[, idx_resto])
         } else {
            matriz_agg[, i + 6] <- matriz_original[, idx_resto]
         }
      }
   }
   
   return(matriz_agg)
}


# 6- Geração da MIP regiao x resto do brasil ------------------------------

funcao_mip_final <- function(m_ci, m_df1, m_v, m_df2) {
   
   passo_1 <- cbind(m_ci, m_df1)
   
   passo_2 <- cbind(m_v, m_df2)
   
   passo_3 <- rbind(passo_1, passo_2)
   
   # Criando a coluna de demanda final
   passo_4 <- cbind(passo_3, 
                    Demanda_final = rowSums(passo_3[, 137:148]))
   
   # Criando a coluna de demanda total
   passo_5 <- cbind(passo_4, 
                    Demanda_total = rowSums(passo_4[, 1:148]))
   
   # Criando a linha de produção total
   passo_6 <- rbind(passo_5,
                    Producao_total = colSums(passo_5))
   
   # Adicionando os nomes das regiões
   
   
   # Adicionando os nomes dos setores
   
   
   
   return(passo_6)
}
