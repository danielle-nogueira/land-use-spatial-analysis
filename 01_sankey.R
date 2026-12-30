# Matriz de transições em formato longo. Cada linha representa uma área em hectares.
sankey <- function(dados, ano_inicial, ano_final, foco = NULL, minimo_pct = 0) {
  stopifnot(all(c("origem", "destino", "ha") %in% names(dados)),
            is.numeric(dados$ha), all(is.finite(dados$ha)), all(dados$ha >= 0),
            ano_final > ano_inicial, minimo_pct >= 0, minimo_pct <= 100)
  for (campo in c("origem", "destino")) {
    dados[[campo]] <- trimws(as.character(dados[[campo]]))
    if (anyNA(dados[[campo]]) || any(!nzchar(dados[[campo]]))) stop("Classe ausente.")
  }
  d <- subset(dados, ha > 0)
  if (!is.null(foco)) d <- d[d$origem %in% foco, ]
  if (!nrow(d)) stop("Nenhuma área para as classes selecionadas.")
  d <- aggregate(ha ~ origem + destino, d, sum)
  d$pct_origem <- 100 * d$ha / ave(d$ha, d$origem, FUN = sum)
  # O denominador inclui as permanências e os fluxos ocultos pelo filtro.
  fluxo <- subset(d, pct_origem >= minimo_pct)
  if (!nrow(fluxo)) stop("Reduza minimo_pct.")
  a <- paste(fluxo$origem, ano_inicial)
  b <- paste(fluxo$destino, ano_final)
  nos <- data.frame(nome = unique(c(a, b)))
  fluxo$inicio <- match(a, nos$nome) - 1L
  fluxo$fim <- match(b, nos$nome) - 1L
  grafico <- networkD3::sankeyNetwork(Links = fluxo, Nodes = nos, Source = "inicio",
      Target = "fim", Value = "ha", NodeID = "nome", units = "ha", fontSize = 14)
  list(grafico = grafico, tabela = d)
}

# Exemplo fictício. Use source() para carregar apenas a função.
if (sys.nframe() == 0L) {
  dados <- data.frame(origem = c("A","A","B","B"), destino = c("A","B","A","B"),
                      ha = c(70, 30, 15, 85))
  resultado <- sankey(dados, 2010, 2020)
  htmlwidgets::saveWidget(resultado$grafico, "exemplo_sankey.html", selfcontained = FALSE)
  write.csv2(resultado$tabela, "exemplo_fluxos.csv", row.names = FALSE)
}
