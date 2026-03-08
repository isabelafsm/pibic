
# Teste soma total (consistência global) 

Z_1836x1836 <- mip_27r_68s

Z_agregada_136x136 <- mip_final[, c(1:148, 150)]

soma_original <- sum(Z_1836x1836, na.rm = TRUE)
soma_agregada <- sum(Z_agregada_136x136, na.rm = TRUE)


# Teste setorial

Z_1836x1836 <- as.matrix(mip_27r_68s[1:1836, 1:1836])

vbp_cols_orig <- colSums(Z_1836x1836)

Z_agregada_136x136 <- mip_final[1:136, 1:136]

vbp_cols_agregado_calculado <- colSums(Z_1836x1836 %*% aux_2)
vbp_cols_agregado_real <- colSums(Z_agregada_136x136)

all.equal(vbp_cols_agregado_calculado, vbp_cols_agregado_real)


# Teste do bloco Nordeste (verificando se a soma do bloco Nordeste comprando do Nordeste é igual à soma das transações entre os estados do Nordeste na matriz original)


intra_nordeste_agg <- sum(Z_agregada_136x136[1:68, 1:68])

cols_ne <- grep("^reg5", colnames(Z_1836x1836))
rows_ne <- grep("^reg5", rownames(Z_1836x1836))
intra_nordeste_orig <- sum(Z_1836x1836[rows_ne, cols_ne])
