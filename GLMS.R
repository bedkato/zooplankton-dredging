##################################################### GLM riq ####################################################


glm_riqueza <- glm(riqueza ~ PERIODO,
                   family = Gamma(link = "log"),
                   data = indices_dragado)

emmeans(glm_riqueza, pairwise ~ PERIODO)
{
  AIC(glm_riqueza)
  
  simulateResiduals(fittedModel = glm_riqueza, plot = TRUE)
  
  box_riq <- ggplot(indices_dragado, aes(x = PERIODO, y = riqueza, fill = PERIODO)) +
    
    geom_boxplot(
      width = 0.6,
      alpha = 0.85,
      outlier.shape = NA
    ) +
    
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    
    scale_fill_manual(values = c(
      "Antes" = "#E69F00",
      "Durante" = "#56B4E9",
      "Depois"  = "#009E73"
    )) +
    
    labs(
      x = "Periodo",
      y = "Riqueza"
    ) +
    
    theme_classic(base_size = 14) +
    
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    ) +
    scale_x_discrete(limits = c("Antes","Durante","Depois"))
  
  print(box_riq)
  
  report(glm_riq)}

#riq para ponto

glm_riq_ponto <- glm(riqueza ~ ponto, 
                     family = poisson,
                     data = indices)

emmeans(glm_riq_ponto, pairwise ~ ponto)
{
  AIC(glm_riq_ponto)
  
  simulateResiduals(fittedModel = glm_riq_ponto, plot = TRUE)
  
  report(glm_riq_ponto)
  
  box_riq_ponto <- ggplot(indices, aes(x = ponto, y = riqueza, fill = ponto)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "1.1" = "#E69F00",
      "1.1" = "#FF4500",
      "2.1" = "#56B4E9",
      "2.2"  = "#6495ED",
      "3.1"  = "#00FF7F"
    )) +
    labs(
      x = "Point",
      y = "Species richness"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold")
    )
  
  print(box_riq_ponto)}
#riq para grupo

glm_riq_grupo <- glm(riqueza ~ GRUPO, 
                     family = poisson(link = "log"),
                     data = indices_impacto)

summary(glm_riq_grupo)
{
  AIC(glm_riq_grupo)
  
  simulateResiduals(fittedModel = glm_riq_grupo, plot = TRUE)
  
  box_riq_grupo <- ggplot(indices_impacto, aes(x = GRUPO, y = riqueza, fill = GRUPO)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "Dragado" = "#E69F00",
      "Não dragado" = "#56B4E9"
    )) +
    labs(
      x = "Grupo",
      y = "Riqueza"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    )
  
  print(box_riq_grupo)
  
  report(glm_riq_grupo)
}

##################################################### GLM hillq1 ####################################################

glm_hillq1 <- glm(hill_shannon ~ PERIODO,
                  family = Gamma(link = "log"),
                  data = indices_dragado)

emmeans(glm_hillq1, pairwise ~ PERIODO)
{
  AIC(glm_hillq1)
  
  simulateResiduals(fittedModel = glm_hillq1, plot = TRUE)
  
  box_hillq1 <- ggplot(indices_dragado, aes(x = PERIODO, y = hill_shannon, fill = PERIODO)) +
    
    geom_boxplot(
      width = 0.6,
      alpha = 0.85,
      outlier.shape = NA
    ) +
    
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    
    scale_fill_manual(values = c(
      "Antes" = "#E69F00",
      "Durante" = "#56B4E9",
      "Depois"  = "#009E73"
    )) +
    
    labs(
      x = "Periodo",
      y = "Diversidade Hill q = 1"
    ) +
    
    theme_classic(base_size = 14) +
    
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    )+
    scale_x_discrete(limits = c("Antes","Durante","Depois"))
  
  print(box_hillq1)
  
  report(glm_hillq1)}

#hillq1 por ponto

glm_hillq1_ponto <- glm(hill_shannon ~ ponto, 
                        family = Gamma,
                        data = indices)

emmeans(glm_hillq1_ponto, pairwise ~ ponto)
{
  AIC(glm_hillq1_ponto)
  
  simulateResiduals(fittedModel = glm_hillq1, plot = TRUE)
  
  box_hillq1_ponto <- ggplot(indices, aes(x = ponto, y = hill_shannon, fill = ponto)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "1.1" = "#E69F00",
      "1.1" = "#FF4500",
      "2.1" = "#56B4E9",
      "2.2"  = "#6495ED",
      "3.1"  = "#00FF7F"
    )) +
    labs(
      x = "Point",
      y = "Hill-Shannon diversity"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black"))
  
  print(box_hillq1_ponto)
  
  report(glm_hillq1_ponto)}

#hillq1 por grupo

glm_hillq1_grupo <- glm(hill_shannon ~ GRUPO, 
                        family = Gamma(link = "log"),
                        data = indices_impacto)

summary(glm_hillq1_grupo)
{
  AIC(glm_hillq1_grupo)
  
  simulateResiduals(fittedModel = glm_hillq1_grupo, plot = TRUE)
  
  box_hillq1_grupo <- ggplot(indices_impacto, aes(x = GRUPO, y = hill_shannon, fill = GRUPO)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "Dragado" = "#E69F00",
      "Não dragado" = "#56B4E9"
    )) +
    labs(
      x = "Grupo",
      y = "Diversidade Hill q = 1"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    )
  
  print(box_hillq1_grupo)
  
  report(glm_hillq1_grupo)
}


##################################################### GLM hillq2 ####################################################
glm_hillq2 <- glm(hill_simpson ~ PERIODO,
                  family = Gamma(link = "log"),
                  data = indices_dragado)

emmeans(glm_hillq2, pairwise ~ PERIODO)
{
  AIC(glm_hillq2)
  
  simulateResiduals(fittedModel = glm_hillq2, plot = TRUE)
  
  box_hillq2 <- ggplot(indices_dragado, aes(x = PERIODO, y = hill_simpson, fill = PERIODO)) +
    
    geom_boxplot(
      width = 0.6,
      alpha = 0.85,
      outlier.shape = NA
    ) +
    
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    
    scale_fill_manual(values = c(
      "Antes" = "#E69F00",
      "Durante" = "#56B4E9",
      "Depois"  = "#009E73"
    )) +
    
    labs(
      x = "Periodo",
      y = "Diversidade Hill q = 2"
    ) +
    
    theme_classic(base_size = 14) +
    
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    ) +
    scale_x_discrete(limits = c("Antes","Durante","Depois"))
  
  print(box_hillq2)
  
  report(glm_hillq2)}

# hillq2 por ponto

glm_hillq2_ponto <- glm(hill_simpson ~ ponto, family = Gamma, data = indices)

emmeans(glm_hillq2_ponto, pairwise ~ ponto)
{
  AIC(glm_hillq2_ponto)
  
  box_hillq2_ponto <- ggplot(indices, aes(x = ponto, y = hill_simpson, fill = ponto)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "1.1" = "#E69F00",
      "1.1" = "#FF4500",
      "2.1" = "#56B4E9",
      "2.2"  = "#6495ED",
      "3.1"  = "#00FF7F"
    )) +
    labs(
      x = "Point",
      y = "Hill-Simpson diversity"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black"))
  
  print(box_hillq2_ponto)
  report(glm_hillq2_ponto)}

# hillq2 por grupo

glm_hillq2_grupo <- glm(hill_simpson ~ GRUPO, 
                        family = Gamma(link = "log"),
                        data = indices_impacto)

summary(glm_hillq2_grupo)
{
  AIC(glm_hillq2_grupo)
  
  simulateResiduals(fittedModel = glm_hillq2_grupo, plot = TRUE)
  
  box_hillq2_grupo <- ggplot(indices_impacto, aes(x = GRUPO, y = hill_simpson, fill = GRUPO)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
    geom_jitter(
      width = 0.15,
      size = 1.8,
      alpha = 0.5,
      color = "gray40"
    ) +
    scale_fill_manual(values = c(
      "Dragado" = "#E69F00",
      "Não dragado" = "#56B4E9"
    )) +
    labs(
      x = "Grupo",
      y = "Diversidade Hill q = 2"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "none",
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    )
  
  print(box_hillq2_grupo)
  
  report(glm_hillq2_grupo)}



box_indices <- box_riq+box_hillq1+box_hillq2
box_indices
box_indices_grupo <- box_riq_grupo+box_hillq1_grupo+box_hillq2_grupo
box_indices_grupo 

##################################################### GLM modelo final ####################################################

resposta ~ GRUPO * PERIODO
{glm_riqueza_gp <- glm(riqueza ~ GRUPO * PERIODO,
                       family = poisson(link = "log"),
                       data = indices)

disp_riqueza <- sum(residuals(glm_riqueza_gp, type = "pearson")^2) / df.residual(glm_riqueza_gp)
disp_riqueza

glm_hillq1_gp <- glm(hill_shannon ~ GRUPO * PERIODO,
                     family = Gamma(link = "log"),
                     data = indices)

glm_hillq2_gp <- glm(hill_simpson ~ GRUPO * PERIODO,
                     family = Gamma(link = "log"),
                     data = indices)

summary(glm_riqueza_gp)
summary(glm_hillq1_gp)
summary(glm_hillq2_gp)

anova(glm_riqueza_gp, test = "Chisq")
anova(glm_hillq1_gp, test = "Chisq")
anova(glm_hillq2_gp, test = "Chisq")

drop1(glm_riqueza_gp, test = "Chisq")
drop1(glm_hillq1_gp, test = "Chisq")
drop1(glm_hillq2_gp, test = "Chisq")

simulateResiduals(fittedModel = glm_riqueza_gp, plot = TRUE)
simulateResiduals(fittedModel = glm_hillq1_gp, plot = TRUE)
simulateResiduals(fittedModel = glm_hillq2_gp, plot = TRUE)

emmeans(glm_riqueza_gp, pairwise ~ GRUPO | PERIODO)
emmeans(glm_hillq1_gp, pairwise ~ GRUPO | PERIODO)
emmeans(glm_hillq2_gp, pairwise ~ GRUPO | PERIODO)

emmeans(glm_riqueza_gp, pairwise ~ PERIODO | GRUPO)
emmeans(glm_hillq1_gp, pairwise ~ PERIODO | GRUPO)
emmeans(glm_hillq2_gp, pairwise ~ PERIODO | GRUPO)

report(glm_riqueza_gp)
report(glm_hillq1_gp)
report(glm_hillq2_gp)}

##################################################### graficos ####################################################

emm_hillq1 <- emmeans(glm_hillq1_gp, ~ GRUPO * PERIODO)
emm_hillq2 <- emmeans(glm_hillq2_gp, ~ GRUPO * PERIODO)
emm_riqueza <- emmeans(glm_riqueza_gp, ~ GRUPO * PERIODO)

df_hillq1 <- as.data.frame(emm_hillq1)
df_hillq2 <- as.data.frame(emm_hillq2)
df_riqueza <- as.data.frame(emm_riqueza)

df_hillq1 <- df_hillq1 %>%
  mutate(
    media = exp(emmean),
    lower = exp(lower.CL),
    upper = exp(upper.CL)
  )

df_hillq2 <- df_hillq2 %>%
  mutate(
    media = exp(emmean),
    lower = exp(lower.CL),
    upper = exp(upper.CL)
  )

df_riqueza <- df_riqueza %>%
  mutate(
    media = exp(emmean),
    lower = exp(asymp.LCL),
    upper = exp(asymp.UCL)
  )



plot_glm <- function(df, ylab) {
  ggplot(df, aes(x = PERIODO, y = media, color = GRUPO, group = GRUPO)) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.1) +
    scale_color_manual(values = c("Não dragado" = "#56B4E9",
                                  "Dragado" = "#E69F00")) +
    labs(
      x = "Período",
      y = ylab,
      color = "Grupo"
    ) +
    theme_classic(base_size = 14) +
    theme(
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black")
    )
}
g_hillq1 <- plot_glm(df_hillq1, "Hill q = 1")
g_hillq1

g_hillq2 <- plot_glm(df_hillq2, "Hill q = 2")
g_hillq2

g_riqueza <- plot_glm(df_riqueza, "Riqueza")
g_riqueza





##################################################### GLM PARAMETROS ####################################################

table(meta$PERIODO)


# 2. Juntar parâmetros ambientais com metadados

parametros_efe <- merge(parametros_df, meta, by = c("DATA", "PONTO"))


# 3. Garantir ordem dos períodos

parametros_efe$PERIODO <- factor(parametros_efe$PERIODO,
                                 levels = c("Antes", "Durante", "Depois"))

# 4. Nomes das variáveis numéricas
#    Ajuste aqui se os nomes no seu banco estiverem diferentes

parametros_num <- c("Temp.", "O.D", "Turb.", "Cor.V", "pH", "TDS", "Cond.",
                    "Fe.S", "P.T", "Mn.", "NO3", "NH3", "DQO", "Ciano")

# 5. Definir famílias por variável

familias <- list(
  "Temp." = "gaussian",
  "pH"    = "gaussian",
  "Ciano" = "negbin",
  "O.D"   = "gamma",
  "Turb." = "gamma",
  "Cor.V" = "gamma",
  "TDS"   = "gamma",
  "Cond." = "gamma",
  "Fe.S"  = "gamma",
  "P.T"   = "gamma",
  "Mn."   = "gamma",
  "NO3"   = "gamma",
  "NH3"   = "gamma",
  "DQO"   = "gamma"
)


# 6. Função para ajustar GLM conforme a variável

ajustar_modelo <- function(data, resposta, preditor = "PERIODO") {
  
  dados <- data %>%
    select(all_of(c(preditor, resposta))) %>%
    rename(Valor = all_of(resposta)) %>%
    filter(!is.na(Valor), !is.na(.data[[preditor]]))
  
  familia_escolhida <- familias[[resposta]]
  
  if (is.null(familia_escolhida)) {
    stop(paste("Família não definida para a variável:", resposta))
  }
  
  # Gamma exige valores > 0
  if (familia_escolhida == "gamma") {
    dados <- dados %>% filter(Valor > 0)
  }
  
  formula_mod <- as.formula(paste("Valor ~", preditor))
  
  modelo <- switch(
    familia_escolhida,
    "gaussian" = glm(formula_mod, family = gaussian(link = "identity"), data = dados),
    "gamma"    = glm(formula_mod, family = Gamma(link = "log"), data = dados),
    "negbin"   = MASS::glm.nb(formula_mod, data = dados)
  )
  
  return(list(
    modelo = modelo,
    dados = dados,
    familia = familia_escolhida
  ))
}


# 7. Função para extrair teste global do modelo

extrair_teste_global <- function(modelo, parametro, familia) {
  
  # teste do efeito de PERIODO via comparação com modelo nulo
  modelo_nulo <- update(modelo, . ~ 1)
  comp <- anova(modelo_nulo, modelo, test = "Chisq")
  
  data.frame(
    Parametro = parametro,
    Familia = familia,
    Deviance = comp$Deviance[2],
    GL = comp$Df[2],
    P_value = comp$`Pr(>Chi)`[2]
  )
}


# 8. Rodar todos os modelos

modelos <- list()
resultados_globais <- list()
posthoc_resultados <- list()
diagnosticos <- list()
extrair_teste_global <- function(modelo, dados, parametro, familia, preditor = "PERIODO") {
  
  formula_nula <- as.formula("Valor ~ 1")
  
  modelo_nulo <- switch(
    familia,
    "gaussian" = glm(
      formula_nula,
      family = gaussian(link = "identity"),
      data = dados
    ),
    
    "gamma" = glm(
      formula_nula,
      family = Gamma(link = "log"),
      data = dados
    ),
    
    "negbin" = MASS::glm.nb(
      formula_nula,
      data = dados
    )
  )
  
  comp <- anova(modelo_nulo, modelo, test = "Chisq")
  
  data.frame(
    Parametro = parametro,
    Familia = familia,
    Deviance = comp$Deviance[2],
    GL = comp$Df[2],
    P_value = comp$`Pr(>Chi)`[2]
  )
}

for (param in parametros_num) {
  
  cat("\n----------------------------------\n")
  cat("Ajustando modelo para:", param, "\n")
  
  ajuste <- tryCatch(
    ajustar_modelo(parametros_efe, resposta = param, preditor = "PERIODO"),
    error = function(e) {
      message("Erro em ", param, ": ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(ajuste)) next
  
  modelo <- ajuste$modelo
  dados_modelo <- ajuste$dados
  familia <- ajuste$familia
  
  modelos[[param]] <- modelo
  
  # Resultado global
  resultados_globais[[param]] <- extrair_teste_global(
    modelo = modelo,
    dados = dados_modelo,
    parametro = param,
    familia = familia,
    preditor = "PERIODO"
  )
  
  # Pós-teste com emmeans
  emm <- tryCatch(
    emmeans(modelo, pairwise ~ PERIODO),
    error = function(e) NULL
  )
  
  if (!is.null(emm)) {
    comparacoes <- as.data.frame(emm$contrasts)
    comparacoes$Parametro <- param
    comparacoes$Familia <- familia
    posthoc_resultados[[param]] <- comparacoes
  }
  
  # Diagnóstico com DHARMa
  diag <- tryCatch(
    simulateResiduals(fittedModel = modelo, plot = FALSE),
    error = function(e) NULL
  )
  
  if (!is.null(diag)) {
    diagnosticos[[param]] <- list(
      simulacao = diag,
      dispersao = tryCatch(testDispersion(diag), error = function(e) NULL),
      uniformidade = tryCatch(testUniformity(diag), error = function(e) NULL),
      outliers = tryCatch(testOutliers(diag), error = function(e) NULL)
    )
  }
}

# 9. Tabelas finais

resultados_df <- bind_rows(resultados_globais) %>%
  arrange(P_value)

posthoc_df <- bind_rows(posthoc_resultados)

print(resultados_df)
print(posthoc_df)


# 10. Ver parâmetros significativos 

significativos <- resultados_df %>%
  filter(P_value < 0.05) %>%
  pull(Parametro)

print(significativos)


# 11. não fazer ainda
{
  relatorios <- lapply(modelos, report)
  relatorios
  
  
  # 12. Diagnóstico gráfico dos modelos
  #     rode individualmente quando quiser inspecionar
  
  # Exemplo:
  # plot(diagnosticos[["Turb."]]$simulacao)
  
  # Ou para todos:
  for (param in names(diagnosticos)) {
    cat("\n==============================\n")
    cat("Diagnóstico:", param, "\n")
    
    print(diagnosticos[[param]]$dispersao)
    print(diagnosticos[[param]]$uniformidade)
    print(diagnosticos[[param]]$outliers)
    
    plot(diagnosticos[[param]]$simulacao)
  }
  
  
  # 13. Unidades para os gráficos
  #     Ajuste os nomes para ficarem idênticos aos do banco
  
  unidades <- c(
    "Temp." = "°C",
    "O.D"   = "mg/L",
    "Turb." = "UNT",
    "Cor.V" = "mg Pt-Co/L",
    "pH"    = "unid. pH",
    "TDS"   = "mg/L",
    "Cond." = "mS/cm",
    "Fe.S"  = "mg/L",
    "P.T"   = "mg/L",
    "Mn."   = "mg/L",
    "NO3"   = "mg/L",
    "NH3"   = "mg/L",
    "DQO"   = "mg/L",
    "Ciano" = "células/mL"
  )
  
  
  # 14. Boxplots das variáveis significativas
  
  plots <- lapply(significativos, function(param) {
    
    ggplot(parametros_efe, aes(x = PERIODO, y = .data[[param]], fill = PERIODO)) +
      geom_boxplot(width = 0.6, alpha = 0.85, outlier.shape = NA) +
      geom_jitter(
        width = 0.15,
        size = 1.8,
        alpha = 0.5,
        color = "gray40"
      ) +
      scale_fill_manual(values = c(
        "Antes" = "#E69F00",
        "Durante" = "#56B4E9",
        "Depois"  = "#009E73"
      )) +
      labs(
        title = param,
        x = "Período",
        y = paste0(param, " (", unidades[param], ")")
      ) +
      theme_classic(base_size = 14) +
      theme(
        legend.position = "none",
        axis.title = element_text(face = "bold"),
        axis.text = element_text(color = "black")
      ) +
      scale_x_discrete(limits = c("Antes", "Durante", "Depois"))
  })
  
  wrap_plots(plots, ncol = 3)
  
  
  # 15. Opcional: médias estimadas por período
  
  medias_estimadas <- lapply(names(modelos), function(param) {
    emm <- emmeans(modelos[[param]], ~ PERIODO)
    df <- as.data.frame(emm)
    df$Parametro <- param
    df
  })
  
  medias_estimadas_df <- bind_rows(medias_estimadas)
  print(medias_estimadas_df)}

#parametros resultado GRUPO.y

parametros_efe$GRUPO.y <- factor(parametros_efe$GRUPO.y,
                                 levels = c("Dragado", "Não dragado"))

# 4. Nomes das variáveis numéricas

parametros_num <- c("Temp.", "O.D", "Turb.", "Cor.V", "pH", "TDS", "Cond.",
                    "Fe.S", "P.T", "Mn.", "NO3", "NH3", "DQO", "Ciano")

# 5. Definir famílias por variável

familias <- list(
  "Temp." = "gaussian",
  "pH"    = "gaussian",
  "Ciano" = "negbin",
  "O.D"   = "gamma",
  "Turb." = "gamma",
  "Cor.V" = "gamma",
  "TDS"   = "gamma",
  "Cond." = "gamma",
  "Fe.S"  = "gamma",
  "P.T"   = "gamma",
  "Mn."   = "gamma",
  "NO3"   = "gamma",
  "NH3"   = "gamma",
  "DQO"   = "gamma"
)


# 6. Função para ajustar GLM conforme a variável

ajustar_modelo <- function(data, resposta, preditor = "GRUPO.y") {
  
  dados <- data %>%
    select(all_of(c(preditor, resposta))) %>%
    rename(Valor = all_of(resposta)) %>%
    filter(!is.na(Valor), !is.na(.data[[preditor]]))
  
  familia_escolhida <- familias[[resposta]]
  
  if (is.null(familia_escolhida)) {
    stop(paste("Família não definida para a variável:", resposta))
  }
  
  # Gamma exige valores > 0
  if (familia_escolhida == "gamma") {
    dados <- dados %>% filter(Valor > 0)
  }
  
  formula_mod <- as.formula(paste("Valor ~", preditor))
  
  modelo <- switch(
    familia_escolhida,
    "gaussian" = glm(formula_mod, family = gaussian(link = "identity"), data = dados),
    "gamma"    = glm(formula_mod, family = Gamma(link = "log"), data = dados),
    "negbin"   = MASS::glm.nb(formula_mod, data = dados)
  )
  
  return(list(
    modelo = modelo,
    dados = dados,
    familia = familia_escolhida
  ))
}


# 7. Função para extrair teste global do modelo

extrair_teste_global <- function(modelo, dados, parametro, familia, preditor = "GRUPO.y") {
  
  formula_nula <- as.formula("Valor ~ 1")
  
  modelo_nulo <- switch(
    familia,
    "gaussian" = glm(
      formula_nula,
      family = gaussian(link = "identity"),
      data = dados
    ),
    
    "gamma" = glm(
      formula_nula,
      family = Gamma(link = "log"),
      data = dados
    ),
    
    "negbin" = MASS::glm.nb(
      formula_nula,
      data = dados
    )
  )
  
  comp <- anova(modelo_nulo, modelo, test = "Chisq")
  
  data.frame(
    Parametro = parametro,
    Familia = familia,
    Deviance = comp$Deviance[2],
    GL = comp$Df[2],
    P_value = comp$`Pr(>Chi)`[2]
  )
}


# 8. Rodar todos os modelos

modelos <- list()
resultados_globais <- list()
posthoc_resultados <- list()
diagnosticos <- list()

for (param in parametros_num) {
  
  cat("\n----------------------------------\n")
  cat("Ajustando modelo para:", param, "\n")
  
  ajuste <- tryCatch(
    ajustar_modelo(parametros_efe, resposta = param, preditor = "GRUPO.y"),
    error = function(e) {
      message("Erro em ", param, ": ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(ajuste)) next
  
  modelo <- ajuste$modelo
  dados_modelo <- ajuste$dados
  familia <- ajuste$familia
  
  modelos[[param]] <- modelo
  
  # Resultado global
  resultados_globais[[param]] <- extrair_teste_global(
    modelo = modelo,
    dados = dados_modelo,
    parametro = param,
    familia = familia,
    preditor = "GRUPO.y"
  )
  
  # Pós-teste com emmeans
  emm <- tryCatch(
    emmeans(modelo, pairwise ~ GRUPO.y),
    error = function(e) NULL
  )
  
  if (!is.null(emm)) {
    comparacoes <- as.data.frame(emm$contrasts)
    comparacoes$Parametro <- param
    comparacoes$Familia <- familia
    posthoc_resultados[[param]] <- comparacoes
  }
  
  # Diagnóstico com DHARMa
  diag <- tryCatch(
    simulateResiduals(fittedModel = modelo, plot = FALSE),
    error = function(e) NULL
  )
  
  if (!is.null(diag)) {
    diagnosticos[[param]] <- list(
      simulacao = diag,
      dispersao = tryCatch(testDispersion(diag), error = function(e) NULL),
      uniformidade = tryCatch(testUniformity(diag), error = function(e) NULL),
      outliers = tryCatch(testOutliers(diag), error = function(e) NULL)
    )
  }
}

# 9. Tabelas finais

resultados_df <- bind_rows(resultados_globais) %>%
  arrange(P_value)

posthoc_df <- bind_rows(posthoc_resultados)

print(resultados_df)
print(posthoc_df)


# 10. Ver parâmetros significativos

significativos <- resultados_df %>%
  filter(P_value < 0.05) %>%
  pull(Parametro)

print(significativos)


dens_total <- densidade_ %>%
  group_by(TRATAMENTO) %>%
  summarise(dens_total = sum(media), .groups = "drop")
modelo <- glm(dens_total ~ TRATAMENTO, 
              data = dens_total,
              family = Gamma(link = "log"))
summary(modelo)
