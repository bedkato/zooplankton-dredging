##################################################### ÍNDICES DE DIVERSIDADE ####################################################

# Hill q = 0 (Riqueza)
hillq0 <- hill_taxa(matriz, q = 0)

# Hill q = 1 (Shannon)
hillq1 <- hill_taxa(matriz, q = 1)

# Hill q = 2 (Simpson)
hillq2 <- hill_taxa(matriz, q = 2)


##################################################### TABELA DE ÍNDICES ####################################################

indices <- data.frame(
  
  AMOSTRA = meta$AMOSTRA,
  DATA = meta$DATA,
  PONTO = meta$PONTO,
  LAGO = meta$LAGO,
  AMBIENTE = meta$AMBIENTE,
  TEMPO = meta$TEMPO,
  GRUPO = meta$GRUPO,
  PERIODO = meta$PERIODO,
  
  riqueza = hillq0,
  densidade_total = rowSums(matriz),
  
  hill_shannon = hillq1,
  hill_simpson = hillq2
  
)

str(indices)

##################################################### SUBCONJUNTOS ####################################################

# Apenas período impactado
indices_impacto <- indices %>%
  filter(PERIODO != "Antes")

# Apenas áreas dragadas
indices_dragado <- indices %>%
  filter(GRUPO == "Dragado")


##################################################### VERIFICAÇÃO DOS DADOS ####################################################

table(indices$GRUPO, indices$PERIODO)

table(indices$PONTO, indices$PERIODO)

##################################################### TESTE DE NORMALIDADE ####################################################

shapiro.test(indices$riqueza)

shapiro.test(indices$hill_shannon)

shapiro.test(indices$hill_simpson)
