
##################################################### PREPARAÇÃO DOS DADOS ####################################################

# TABELA WIDE
{

wide <- long %>%
  pivot_wider(
    names_from = ESPECIES,
    values_from = DENSIDADE
  ) %>%
  mutate(
    PONTO = factor(PONTO),
    LAGO = factor(LAGO),
    AMBIENTE = factor(AMBIENTE),
    TEMPO = factor(TEMPO),
    DATA = as.Date(DATA)
  )

str(wide)}

# MATRIZ DE COMUNIDADE
{matriz <- wide %>%
    select(
      -DATA,
      -PONTO,
      -LAGO,
      -AMBIENTE,
      -TEMPO
    ) %>%
    column_to_rownames("AMOSTRA") %>%
    as.matrix()
  
  # remover amostras com NA
  
  matriz <- matriz[
    complete.cases(matriz),
    ,
    drop = FALSE
  ]
  
  # remover espécies ausentes
  
  matriz <- matriz[
    ,
    colSums(matriz) > 0,
    drop = FALSE
  ]}

# TRANSFORMAÇÃO DE HELLINGER
{matriz_hel <- decostand(
  matriz,
  method = "hellinger"
)
  
  colnames(matriz_hel) <- sub(
    "^(Cla|Cop|Rot)\\.",
    "",
    colnames(matriz_hel)
  )
  
  colnames(matriz_hel)[
    colnames(matriz_hel) == "Con.Nat"
  ] <- "Con.nat"}

##################################################### METADADOS ####################################################

meta <- wide %>%
  select(
    AMOSTRA,
    DATA,
    PONTO,
    LAGO,
    AMBIENTE,
    TEMPO
  ) %>%
  distinct() %>%
  filter(
    AMOSTRA %in% rownames(matriz)
  ) %>%
  arrange(
    match(
      AMOSTRA,
      rownames(matriz)
    )
  )

stopifnot(
  all(meta$AMOSTRA == rownames(matriz))
)

meta <- meta %>%
  mutate(
    
    DATA = as.Date(DATA),
    
    GRUPO = case_when(
      
      PONTO %in% c(
        "1.1",
        "1.2",
        "2.2"
      ) ~ "Dragado",
      
      PONTO %in% c(
        "2.1",
        "3.1"
      ) ~ "Não dragado"
      
    ),
    
    PERIODO = case_when(
      
      DATA < as.Date("2023-11-09") ~ "Antes",
      
      DATA <= as.Date("2024-04-15") ~ "Durante",
      
      TRUE ~ "Depois"
      
    )
    
  ) %>%
  mutate(
    
    GRUPO = factor(
      GRUPO,
      levels = c(
        "Não dragado",
        "Dragado"
      )
    ),
    
    PERIODO = factor(
      PERIODO,
      levels = c(
        "Antes",
        "Durante",
        "Depois"
      )
    )
    
  )


# transformação log
matriz_tr <- log1p(matriz)

# garantir fatores
meta$TEMPO <- factor(meta$TEMPO,
                     levels=c("BEFORE",
                              "DURING",
                              "AFTER"))

meta$AMBIENTE <- factor(meta$AMBIENTE)

meta$GRUPO <- factor(meta$GRUPO)


##################################################### PARÂMETROS LIMNOLÓGICOS ####################################################


parametros_df <- parametros_df %>%
  rename(
    
    Temp. = Temp,
    Turb. = Turb,
    Cor.V = Corv,
    TDS = Std,
    Cond. = Cond,
    Fe.S = Fe,
    P.T = P,
    Mn. = Mn,
    DQO = D.Q.O.
    
  ) %>%
  mutate(
    
    DATA = as.Date(DATA),
    
    PONTO = factor(PONTO),
    
    across(
      c(
        Temp.,
        O.D,
        Turb.,
        Cor.V,
        pH,
        TDS,
        Cond.,
        Fe.S,
        P.T,
        Mn.,
        NO3,
        NH3,
        DQO,
        Ciano
      ),
      as.numeric
    ),
    
    amostra = paste(
      DATA,
      PONTO,
      sep = "_"
    )
    
  )


##################################################### SINCRONIZAR PARÂMETROS E MATRIZ ####################################################

amostras <- rownames(matriz)

parametros_df <- parametros_df %>%
  filter(
    amostra %in% amostras
  )

parametros_df <- parametros_df[
  match(
    amostras,
    parametros_df$amostra
  ),
]

rownames(parametros_df) <- amostras

stopifnot(
  all(
    rownames(parametros_df) ==
      rownames(matriz)
  )
)

sum(
  duplicated(
    parametros_df$amostra
  )
)
##################################################### DISTÂNCIA BRAY-CURTIS ####################################################

dist_bc <- vegdist(
  matriz_tr,
  method="bray"
)
