# 1. Configuração. A legenda CSV2 deve ter codigo, nome e cor hexadecimal.
cfg_sankey <- list(arquivo="dados/transicoes.dbf",legenda="dados/legenda.csv",
  origem="Class_From",destino="Class_To",area="area_ha",excluir=c("0"),
  anos=c(2017,2025),foco="1",minimo_pct=0.05,largura=600,altura=600,
  fonte=16,autocontido=FALSE,saida="resultados")

sankey <- function(cfg=cfg_sankey) {
  stopifnot(length(cfg$anos)==2,diff(cfg$anos)>0,length(cfg$foco)==1,
            cfg$minimo_pct>=0,cfg$minimo_pct<=100)
  # 2. Ler tabela completa, inclusive permanências. Área já em hectares.
  d <- if(tolower(tools::file_ext(cfg$arquivo))=="dbf")
    foreign::read.dbf(cfg$arquivo,as.is=TRUE) else read.csv2(cfg$arquivo,fileEncoding="UTF-8")
  leg <- read.csv2(cfg$legenda,colClasses="character",fileEncoding="UTF-8")
  stopifnot(all(c(cfg$origem,cfg$destino,cfg$area) %in% names(d)),
            all(c("codigo","nome","cor") %in% names(leg)),!anyDuplicated(leg$codigo),
            !anyNA(leg),all(grepl("^#[0-9a-fA-F]{6}$",leg$cor)))
  x <- data.frame(de=trimws(as.character(d[[cfg$origem]])),
                  para=trimws(as.character(d[[cfg$destino]])),ha=d[[cfg$area]])
  x <- subset(x,!is.na(de) & !is.na(para) & de!="" & para!="" &
               !de %in% cfg$excluir & !para %in% cfg$excluir)
  stopifnot(is.numeric(x$ha),all(is.finite(x$ha)),all(x$ha>=0))
  # 3. Consolidar pares e calcular percentuais antes de ocultar fluxos pequenos.
  x <- x[x$de==cfg$foco & x$ha>0,]
  if(!nrow(x)) stop("Classe focal sem área.")
  t <- aggregate(ha~de+para,x,sum)
  t <- t[order(-t$ha),]
  t$pct <- 100*t$ha/sum(t$ha)
  t$mostrar <- t$pct>=cfg$minimo_pct
  if(!all(c(t$de,t$para) %in% leg$codigo)) stop("Complete os códigos da legenda.")
  f <- t[t$mostrar,]
  if(!nrow(f)) stop("Reduza minimo_pct.")
  # 4. Nó inicial separado do destino mesmo quando a classe permanece.
  cod <- c(as.character(cfg$foco),f$para)
  nomes <- leg$nome[match(cod,leg$codigo)]
  nos <- data.frame(label=c(nomes[1],paste0(nomes[-1],"  ",round(f$pct,1),"%")),
                    grupo=paste0("classe_",cod))
  links <- data.frame(inicio=0L,fim=seq_len(nrow(f)),ha=f$ha,grupo=nos$grupo[-1])
  escala <- htmlwidgets::JS(paste0("d3.scaleOrdinal().domain(",
    jsonlite::toJSON(paste0("classe_",leg$codigo)),").range(",jsonlite::toJSON(leg$cor),")"))
  # 5. Espessuras em hectares, cores dos fluxos pela classe final.
  g <- networkD3::sankeyNetwork(Links=links,Nodes=nos,Source="inicio",Target="fim",
    Value="ha",NodeID="label",NodeGroup="grupo",LinkGroup="grupo",colourScale=escala,
    fontSize=cfg$fonte,nodeWidth=24,nodePadding=18,iterations=0,sinksRight=TRUE,
    width=cfg$largura,height=cfg$altura,units="ha")
  g <- htmlwidgets::prependContent(g,htmltools::tags$div(
    style=sprintf("display:flex;justify-content:space-between;width:%dpx;font:bold %dpx Arial",cfg$largura,cfg$fonte),
    htmltools::tags$span(cfg$anos[1]),htmltools::tags$span(cfg$anos[2])))
  # 6. Exportar gráfico e tabela sem perder linhas ocultas.
  dir.create(cfg$saida,recursive=TRUE,showWarnings=FALSE)
  nome <- file.path(cfg$saida,paste("sankey",cfg$foco,cfg$anos[1],cfg$anos[2],sep="_"))
  write.csv2(t,paste0(nome,".csv"),row.names=FALSE)
  htmlwidgets::saveWidget(g,paste0(nome,".html"),selfcontained=cfg$autocontido)
  invisible(list(grafico=g,tabela=t))
}
if(sys.nframe()==0L) sankey()
