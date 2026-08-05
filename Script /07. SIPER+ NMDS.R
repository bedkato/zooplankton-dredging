##################################################### SIMPER####


simper_temp <- simper(
  matriz_drag,
  meta_drag$TEMPO,
  permutations=999
)


summary(simper_temp)


# exemplo Durante x Depois

simper_da <- as.data.frame(
  simper_temp$DURING_AFTER
)


simper_da$especie <- rownames(simper_da)


simper_top <- simper_da %>%
  mutate(
    contrib_perc =
      average/sum(average)*100
  ) %>%
  slice(1:6)



simper_top$especie <- factor(
  simper_top$especie,
  levels=simper_top$especie[
    order(simper_top$contrib_perc)
  ]
)
##################################################### NMDS ####


set.seed(1)

nmds_drag <- metaMDS(
  matriz_drag,
  distance="bray",
  k=2,
  trymax=100
)


scores_nmds <- as.data.frame(
  scores(
    nmds_drag,
    display="sites"
  )
)


scores_nmds$TEMPO <- meta_drag$TEMPO



ggplot(
  scores_nmds,
  aes(
    NMDS1,
    NMDS2,
    color=TEMPO
  )
)+
  
  geom_point(
    size=3
  )+
  
  stat_ellipse(
    level=0.95,
    linewidth=1
  )+
  
  theme_classic()+
  
  labs(
    x="NMDS1",
    y="NMDS2",
    color="Período"
  )
