##################################################### RDAs ####################################################

NOVA {
  
  parametros_df2 <- parametros_df %>% 
    select(-DATA, -PONTO, -amostra, -AMOSTRA2)
  
  cap_global <- capscale(matriz_hel ~ ., data = parametros_df2, sqrt.dist = T) #global
  anova(cap_global) ####deve ser significativo
  
  cap_null <- capscale(matriz_hel ~ 1, parametros_df2, sqrt.dist = T)
  
  cap_step <- ordiR2step(
    cap_null,
    scope = formula(cap_global),
    direction = "forward",
    permutations = 999
  )
  cap_step$anova # Transparência selecionadas
  
  rda_final <- rda(matriz_hel ~ `Temp.` + DQO, data = parametros_df2)
  RsquareAdj(rda_final)  #0.04828517
  
  anova.cca(rda_final, permutations = 49999)
  anova.cca(rda_final, by = "terms", permutations = 49999)
  plot(rda_final)
  
  ggord(rda_final) #para saber % de explicação de cada eixo
  
  plot_rda_global <- ggord(rda_final, ptslab = TRUE, size = 1, addsize = 3, repel = TRUE) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_vline(xintercept = 0, linetype = 2) +
    labs(caption = "RDA – Zooplankton community and env_dragironmental variables") +
    theme_classic()
  plot_rda_global
  
  plot_rda_global1 <- ggord(rda_final, ptslab = TRUE, size = 1, addsize = 2, repel = TRUE) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_vline(xintercept = 0, linetype = 2) + 
    scale_y_continuous(limits = c(-1.2, 1.2)) +
    scale_x_continuous(limits = c(-1.2, 1.2)) +
    labs(caption = "R² = 0.067", x = "RDA1 (75.96%)", y = "RDA2 (24.04%)") + 
    theme_classic2() +
    theme(
      axis.text.x = element_text(colour = "black"),
      axis.text.y = element_text(colour = "black")
    )
}
plot_rda_global1 

#GRUPO
{
  parametros_grupo <- parametros_df %>%
    mutate(TRATAMENTO = case_when(
      PONTO %in% c("1.1", "1.2", "2.2") ~ "Dragado",
      PONTO %in% c("2.1", "3.1") ~ "Não dragado"
    ))
  
  dados_all <- cbind(meta, parametros_df2)
  
  # Separar
  dados_dragado     <- dados_all[dados_all$GRUPO == "Dragado", ]
  dados_nao_dragado <- dados_all[dados_all$GRUPO == "Não dragado", ]
  
  # índice lógico
  idx_drag  <- meta$GRUPO == "Dragado"
  idx_ndrag <- meta$GRUPO == "Não dragado"
  
  # comunidade
  comm_drag  <- matriz_hel[idx_drag, ]
  comm_ndrag <- matriz_hel[idx_ndrag, ]
  
  # ambiente
  env_drag_drag  <- parametros_df2[idx_drag, ]
  env_drag_ndrag <- parametros_df2[idx_ndrag, ]
  
  run_rda_forward <- function(comm, env_drag) {
    
    # garantir data.frame
    env_drag <- as.data.frame(env_drag)
    
    # modelo completo
    rda_full <- rda(comm ~ ., data = env_drag)
    
    # modelo nulo
    rda_null <- rda(comm ~ 1, data = env_drag)
    
    # seleção forward
    rda_sel <- ordiR2step(
      rda_null,
      scope = formula(rda_full),
      direction = "forward",
      permutations = 999
    )
    
    return(rda_sel)
  }
  rda_drag  <- run_rda_forward(comm_drag, env_drag_drag)
  rda_ndrag <- run_rda_forward(comm_ndrag, env_drag_ndrag)
  
  any(is.na(comm_ndrag))
  any(is.nan(comm_ndrag))
  any(is.infinite(comm_ndrag))
  
  rownames(comm_ndrag)[1:5]
  rownames(env_drag_ndrag)[1:5]
  #
  
  rda_full_test <- rda(comm_ndrag ~ ., data = env_drag_ndrag)
  rda_null_test <- rda(comm_ndrag ~ 1, data = env_drag_ndrag)
  rda_step_test <- ordiR2step(
    rda_null_test,
    scope = formula(rda_full_test),
    direction = "forward",
    permutations = 999)
  rda_ndrag <- rda_step_test
  RsquareAdj(rda_drag)
  RsquareAdj(rda_ndrag)  
  
  par(mfrow = c(1,2))
  
  # DRAGADO
  bp1  <- vegan::scores(rda_drag, display = "bp", scaling = 2)
  spe  <- vegan::scores(rda_drag, display = "species", scaling = 2)
  sit1 <- vegan::scores(rda_drag, display = "sites", scaling = 2)
  
  sel <- which(abs(spe[,1]) > 0.2 | abs(spe[,2]) > 0.2)
  
  xlim1 <- range(c(sit1[,1], spe[sel,1], bp1[,1])) * 1.3
  ylim1 <- range(c(sit1[,2], spe[sel,2], bp1[,2])) * 1.3
  
  plot(rda_drag, type = "n", scaling = 2, main = "Dragado",
       xlim = xlim1, ylim = ylim1)
  
  points(rda_drag, display = "sites", pch = 19)
  
  # espécies
  text(spe[sel, ], labels = rownames(spe)[sel],
       col = "darkgreen", cex = 0.7)
  
  # setas
  arrows(0, 0, bp1[,1], bp1[,2], col = "red", length = 0.1)
  
  # nomes ACIMA da ponta
  text(bp1[,1], bp1[,2] + 0.05,
       labels = rownames(bp1),
       col = "red", cex = 0.9)
  
  
  # NÃO DRAGADO
  bp2  <- vegan::scores(rda_ndrag, display = "bp", scaling = 2)
  spe2 <- vegan::scores(rda_ndrag, display = "species", scaling = 2)
  sit2 <- vegan::scores(rda_ndrag, display = "sites", scaling = 2)
  
  sel2 <- which(abs(spe2[,1]) > 0.2 | abs(spe2[,2]) > 0.2)
  
  xlim2 <- range(c(sit2[,1], spe2[sel2,1], bp2[,1])) * 1.3
  ylim2 <- range(c(sit2[,2], spe2[sel2,2], bp2[,2])) * 1.3
  
  plot(rda_ndrag, type = "n", scaling = 2, main = "Não dragado",
       xlim = xlim2, ylim = ylim2)
  
  points(rda_ndrag, display = "sites", pch = 19)
  
  text(spe2[sel2, ], labels = rownames(spe2)[sel2],
       col = "darkgreen", cex = 0.7)
  
  arrows(0, 0, bp2[,1], bp2[,2], col = "red", length = 0.1)
  
  text(bp2[,1], bp2[,2] + 0.05,
       labels = rownames(bp2),
       col = "red", cex = 0.9)
}

#TEMPO
parametros_periodo <- parametros_df %>%
  mutate(
    DATA = as.Date(DATA),
    PERIODO = case_when(
      DATA < as.Date("2023-11-09") ~ "Antes",
      DATA >= as.Date("2023-11-09") & DATA <= as.Date("2024-04-15") ~ "Durante",
      DATA > as.Date("2024-04-15") ~ "Depois"
    )
  ) %>%
  mutate(PERIODO = factor(PERIODO, levels = c("Antes", "Durante", "Depois")))

# índices
idx_antes   <- meta$PERIODO == "Antes"
idx_durante <- meta$PERIODO == "Durante"
idx_depois  <- meta$PERIODO == "Depois"

# comunidade
comm_antes   <- matriz_hel[idx_antes, ]
comm_durante <- matriz_hel[idx_durante, ]
comm_depois  <- matriz_hel[idx_depois, ]

# ambiente
env_antes   <- parametros_df2[idx_antes, ]
env_durante <- parametros_df2[idx_durante, ]
env_depois  <- parametros_df2[idx_depois, ]

rda_antes   <- run_rda_forward(comm_antes, env_antes2)
rda_durante <- run_rda_forward(comm_durante, env_durante2)
rda_depois  <- run_rda_forward(comm_depois, env_depois2)

run_rda_forward <- function(comm, env) {
  
  comm <- as.matrix(comm)
  mode(comm) <- "numeric"
  
  env <- as.data.frame(env)
  env <- env[, sapply(env, is.numeric), drop = FALSE]
  
  # alinhar pelos nomes das linhas
  comuns <- intersect(rownames(comm), rownames(env))
  comm <- comm[comuns, , drop = FALSE]
  env  <- env[comuns, , drop = FALSE]
  
  # remover variáveis sem variação
  env <- env[, apply(env, 2, var, na.rm = TRUE) > 0, drop = FALSE]
  
  if (nrow(comm) != nrow(env)) {
    stop("comm e env precisam ter o mesmo número de linhas")
  }
  
  if (ncol(env) == 0) {
    stop("nenhuma variável ambiental válida restou")
  }
  
  # fórmula explícita para evitar erro com 'env'
  form_full <- as.formula(
    paste("comm ~", paste(colnames(env), collapse = " + "))
  )
  
  rda_full <- rda(form_full, data = env)
  rda_null <- rda(comm ~ 1, data = env)
  
  rda_sel <- ordiR2step(
    rda_null,
    scope = form_full,
    direction = "forward",
    permutations = 999
  )
  
  return(rda_sel)
}

rda_full <- rda(comm_antes ~ Temp. + O.D + Turb. + pH, data = env_antes_red)
rda_null <- rda(comm_antes ~ 1, data = env_antes_red)

rda_antes <- ordiR2step(
  rda_null,
  scope = formula(rda_full),
  direction = "forward",
  permutations = 999
)

run_rda_forward <- function(comm, env) {
  
  comm <- as.matrix(comm)
  mode(comm) <- "numeric"
  
  env <- as.data.frame(env)
  env <- env[, sapply(env, is.numeric), drop = FALSE]
  
  # alinhar pelos rownames
  comuns <- intersect(rownames(comm), rownames(env))
  comm <- comm[comuns, , drop = FALSE]
  env  <- env[comuns, , drop = FALSE]
  
  # remover variáveis sem variação
  env <- env[, apply(env, 2, var, na.rm = TRUE) > 0, drop = FALSE]
  
  if (nrow(comm) != nrow(env)) {
    stop("comm e env precisam ter o mesmo número de linhas")
  }
  
  if (ncol(env) == 0) {
    stop("nenhuma variável ambiental válida restou")
  }
  
  # montar fórmula explicitamente
  vars <- colnames(env)
  form_full <- as.formula(
    paste("comm ~", paste(vars, collapse = " + "))
  )
  
  rda_full <- rda(form_full, data = env)
  rda_null <- rda(comm ~ 1, data = env)
  
  rda_sel <- ordiR2step(
    rda_null,
    scope = form_full,
    direction = "forward",
    permutations = 999
  )
  
  return(rda_sel)
}

rda_full_durante <- rda(comm_durante ~ ., data = env_durante2)
rda_null_durante <- rda(comm_durante ~ 1, data = env_durante2)

rda_durante <- ordiR2step(
  rda_null_durante,
  scope = formula(rda_full_durante),
  direction = "forward",
  permutations = 999
)

rda_full_depois <- rda(comm_depois ~ ., data = env_depois2)
rda_null_depois <- rda(comm_depois ~ 1, data = env_depois2)

rda_depois <- ordiR2step(
  rda_null_depois,
  scope = formula(rda_full_depois),
  direction = "forward",
  permutations = 999)


par(mfrow = c(1,3))

###### ANTES
spe1 <- as.matrix(vegan::scores(rda_antes, display = "species", scaling = 2))
sit1 <- as.matrix(vegan::scores(rda_antes, display = "sites", scaling = 2))
fit1 <- envfit(rda_antes, env_antes_red[, "Temp.", drop = FALSE], permutations = 999)
vec1 <- fit1$vectors$arrows

sel1 <- which(abs(spe1[,1]) > 0.2 | abs(spe1[,2]) > 0.2)

xlim1 <- range(c(sit1[,1], spe1[sel1,1], vec1[,1])) * 1.2
ylim1 <- range(c(sit1[,2], spe1[sel1,2], vec1[,2])) * 1.2

plot(rda_antes, type = "n", scaling = 2, main = "Antes",
     xlim = xlim1, ylim = ylim1)
points(rda_antes, display = "sites", pch = 19)
text(spe1[sel1, , drop = FALSE],
     labels = rownames(spe1)[sel1],
     col = "darkgreen", cex = 0.7)
arrows(0, 0, vec1[,1], vec1[,2], col = "red", length = 0.1)
text(vec1[,1], vec1[,2], labels = rownames(vec1), col = "red", pos = 3, cex = 0.9)


### DURANTE

spe2 <- as.matrix(vegan::scores(rda_durante, display = "species", scaling = 2))
sit2 <- as.matrix(vegan::scores(rda_durante, display = "sites", scaling = 2))
fit2 <- envfit(rda_durante, env_durante2[, "pH", drop = FALSE], permutations = 999)
vec2 <- fit2$vectors$arrows

sel2 <- which(abs(spe2[,1]) > 0.2 | abs(spe2[,2]) > 0.2)

xlim2 <- range(c(sit2[,1], spe2[sel2,1], vec2[,1])) * 1.2
ylim2 <- range(c(sit2[,2], spe2[sel2,2], vec2[,2])) * 1.2

plot(rda_durante, type = "n", scaling = 2, main = "Durante",
     xlim = xlim2, ylim = ylim2)
points(rda_durante, display = "sites", pch = 19)
text(spe2[sel2, , drop = FALSE],
     labels = rownames(spe2)[sel2],
     col = "darkgreen", cex = 0.7)
arrows(0, 0, vec2[,1], vec2[,2], col = "red", length = 0.1)
text(vec2[,1], vec2[,2], labels = rownames(vec2), col = "red", pos = 3, cex = 0.9)


### DEPOIS

spe3 <- as.matrix(vegan::scores(rda_depois, display = "species", scaling = 2))
sit3 <- as.matrix(vegan::scores(rda_depois, display = "sites", scaling = 2))
fit3 <- envfit(rda_depois, env_depois2[, "DQO", drop = FALSE], permutations = 999)
vec3 <- fit3$vectors$arrows

sel3 <- which(abs(spe3[,1]) > 0.2 | abs(spe3[,2]) > 0.2)

xlim3 <- range(c(sit3[,1], spe3[sel3,1], vec3[,1])) * 1.2
ylim3 <- range(c(sit3[,2], spe3[sel3,2], vec3[,2])) * 1.2

plot(rda_depois, type = "n", scaling = 2, main = "Depois",
     xlim = xlim3, ylim = ylim3)
points(rda_depois, display = "sites", pch = 19)
text(spe3[sel3, , drop = FALSE],
     labels = rownames(spe3)[sel3],
     col = "darkgreen", cex = 0.7)
arrows(0, 0, vec3[,1], vec3[,2], col = "red", length = 0.1)
text(vec3[,1], vec3[,2], labels = rownames(vec3), col = "red", pos = 3, cex = 0.9)

fit1 <- envfit(rda_antes, env_antes_red[, "Temp.", drop = FALSE], permutations = 999)
fit2 <- envfit(rda_durante, env_durante2[, "pH", drop = FALSE], permutations = 999)
fit3 <- envfit(rda_depois, env_depois2[, "DQO", drop = FALSE], permutations = 999)

vec1 <- fit1$vectors$arrows
vec2 <- fit2$vectors$arrows
vec3 <- fit3$vectors$arrows
anova(rda_antes)
anova(rda_durante)
anova(rda_depois)
