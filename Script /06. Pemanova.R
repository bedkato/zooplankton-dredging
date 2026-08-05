##################################################### PERMANOVA####

# efeito do ambiente
perm_amb <- adonis2(
  dist_bc ~ AMBIENTE,
  data=meta,
  permutations=999
)

perm_amb


# efeito temporal
perm_tempo <- adonis2(
  dist_bc ~ TEMPO,
  data=meta,
  permutations=999
)

perm_tempo


# modelo completo
perm_amb_tempo <- adonis2(
  dist_bc ~ AMBIENTE * TEMPO,
  data=meta,
  permutations=999
)

perm_amb_tempo

##################################################### ALTERAÇÕES AO LONGO DO TEMPO NAS ÁREAS DRAGADAS####


idx_drag <- meta$LAGO %in% c("1","2")


matriz_drag <- matriz_tr[idx_drag,]

meta_drag <- meta[idx_drag,]


dist_drag <- vegdist(
  matriz_drag,
  method="bray"
)



perm_drag <- adonis2(
  dist_drag ~ TEMPO,
  data=meta_drag,
  permutations=999
)


perm_drag
##################################################### PERMANOVA PAR A PAR####


pares <- combn(
  levels(meta_drag$TEMPO),
  2,
  simplify=FALSE
)


pair_results <- lapply(
  pares,
  function(x){
    
    sel <- meta_drag$TEMPO %in% x
    
    adonis2(
      vegdist(
        matriz_drag[sel,],
        method="bray"
      ) ~ TEMPO,
      data=meta_drag[sel,],
      permutations=999
    )
    
  })


names(pair_results) <- sapply(
  pares,
  paste,
  collapse=" vs "
)


pair_results
