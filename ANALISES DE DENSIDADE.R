##################################################### DENSIDADE MÉDIA DOS GRUPOS ####################################################


ggplot(prop_grupos,
       aes(x = DATA, y = dens_total, color = grupo, group = grupo)) +
  
  geom_rect(
    data = dragagem_periodo,
    aes(xmin = xmin, xmax = xmax,
        ymin = ymin, ymax = ymax,
        fill = Evento),
    inherit.aes = FALSE,
    alpha = 0.2
  ) +
  
  geom_vline(xintercept = as.Date("2023-11-09"),
             linetype = "dashed", linewidth = 0.8) +
  geom_vline(xintercept = as.Date("2024-04-15"),
             linetype = "dashed", linewidth = 0.8) +
  
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  
  facet_grid(TRATAMENTO ~ .) +
  
  scale_color_manual(
    values = c(
      "Cladocera" = "#1b9e77",
      "Copepoda"  = "#d95f02",
      "Rotifera"  = "#7570b3"
    )
  ) +
  
  scale_fill_manual(
    values = c(
      "Período de dragagem" = "grey70"
    )
  ) +
  
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b/%y"
  ) +
  
  labs(
    x = "Data de coleta",
    y = "Densidade (ind. m⁻³)",
    color = "Grupo",
    fill = "Evento"
  ) +
  
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top",
    strip.text = element_text(size = 11)
  )

##################################################### ESPÉCIES REPRESENTATIVAS ####################################################

# Criar TEMPO1 e PERIODO1

long <- long %>%
  mutate(
    DATA = as.Date(DATA),
    
    TEMPO1 = case_when(
      PONTO %in% c("1.1", "1.2", "2.2") ~ "Dragado",
      PONTO %in% c("2.1", "3.1") ~ "Não dragado"
    ),
    
    PERIODO1 = case_when(
      DATA < as.Date("2023-11-09") ~ "Antes",
      DATA <= as.Date("2024-04-15") ~ "Durante",
      TRUE ~ "Depois"
    )
  )

# Top 5 espécies

densidade_especie_grupo <- long %>%
  group_by(TEMPO1, PERIODO1, ESPECIES) %>%
  summarise(
    dens_total = sum(DENSIDADE, na.rm = TRUE),
    .groups = "drop"
  )

top5 <- densidade_especie_grupo %>%
  group_by(TEMPO1, PERIODO1) %>%
  mutate(
    porcentagem = dens_total / sum(dens_total) * 100
  ) %>%
  arrange(desc(porcentagem), .by_group = TRUE) %>%
  slice_head(n = 5) %>%
  ungroup()

# Ordem dos painéis

top5$TEMPO1 <- factor(
  top5$TEMPO1,
  levels = c("Dragado", "Não dragado")
)

top5$PERIODO1 <- factor(
  top5$PERIODO1,
  levels = c("Antes", "Durante", "Depois")
)

# Separar grupos

grupos <- list(
  Dragado_Antes = filter(top5,
                         TEMPO1 == "Dragado",
                         PERIODO1 == "Antes"),
  
  Dragado_Durante = filter(top5,
                           TEMPO1 == "Dragado",
                           PERIODO1 == "Durante"),
  
  Dragado_Depois = filter(top5,
                          TEMPO1 == "Dragado",
                          PERIODO1 == "Depois"),
  
  NaoDragado_Antes = filter(top5,
                            TEMPO1 == "Não dragado",
                            PERIODO1 == "Antes"),
  
  NaoDragado_Durante = filter(top5,
                              TEMPO1 == "Não dragado",
                              PERIODO1 == "Durante"),
  
  NaoDragado_Depois = filter(top5,
                             TEMPO1 == "Não dragado",
                             PERIODO1 == "Depois")
)

# Criar gráficos

cores <- c(
  "Dragado_Antes" = "#E6AB02",
  "Dragado_Durante" = "#1F78B4",
  "Dragado_Depois" = "#33A02C",
  
  "NaoDragado_Antes" = "#F6D55C",
  "NaoDragado_Durante" = "#A6CEE3",
  "NaoDragado_Depois" = "#B2DF8A"
)

plots <- lapply(names(grupos), function(nome){
  
  df <- grupos[[nome]]
  
  ggplot(
    df,
    aes(
      x = reorder(ESPECIES, -porcentagem),
      y = porcentagem
    )
  ) +
    
    geom_col(fill = cores[nome]) +
    
    geom_text(
      aes(label = sprintf("%.1f%%", porcentagem)),
      vjust = -0.5,
      size = 3
    ) +
    
    labs(
      title = paste(unique(df$TEMPO1),
                    "-",
                    unique(df$PERIODO1)),
      x = "Espécies",
      y = "Abundância Relativa (%)"
    ) +
    
    theme_classic() +
    
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        colour = "black",
        size = 10
      ),
      axis.text.y = element_text(
        colour = "black",
        size = 10
      ),
      axis.title = element_text(
        colour = "black",
        size = 11
      ),
      plot.title = element_text(
        hjust = 0.5,
        face = "bold"
      )
    )
})

contrifinal <- wrap_plots(
  plots,
  ncol = 3
) +
  plot_annotation(
    tag_levels = "a"
  )

contrifinal
