# 1. Configuração: uma camada por estado e por delimitação.
config <- list(
  estados = c(PA="dados/PA.gpkg", AP="dados/AP.gpkg"),
  limites = c("175"="dados/minima.gpkg","280"="dados/media.gpkg","500"="dados/maxima.gpkg"),
  anos = c(2017,2025),
  categorias = c("floresta","agropecuaria","vegetacao","nao_vegetada","agua"),
  arquivo = function(k,y) sprintf("dados/grid_%s_%s_lisa.rds",y,k),
  campo = function(k,y) sprintf("perc_%s_%s",k,y),
  id = "id_lisa", snap_m = 1, tolerancia_m = 0.001,
  crs_area = "+proj=laea +lat_0=0 +lon_0=-51 +ellps=GRS80 +units=m +type=crs",
  saida = "resultados"
)

# 2. Conferir a mesma malha, ordem dos IDs e vértices em todas as datas.
preparar <- function(cfg=config) {
  stopifnot(length(cfg$anos)==2, diff(cfg$anos)>0, cfg$snap_m>=0,
            !anyDuplicated(cfg$categorias),length(cfg$categorias)>0)
  ler <- function(k,y) readRDS(cfg$arquivo(k,y))
  ref <- ler(cfg$categorias[1],cfg$anos[1])
  geo <- sf::st_geometry(ref)
  id <- ref[[cfg$id]]
  stopifnot(length(id)==length(geo), !anyNA(id), !anyDuplicated(id),
            sf::st_crs(geo)$units_gdal %in% c("metre","meter"),
            all(sf::st_is_valid(geo)), !any(sf::st_is_empty(geo)))
  xy <- sf::st_coordinates(geo)
  valores <- list()
  for(k in cfg$categorias) for(y in cfg$anos) {
    a <- ler(k,y)
    ab <- sf::st_coordinates(sf::st_transform(sf::st_geometry(a),sf::st_crs(geo)))
    stopifnot(identical(id,a[[cfg$id]]), identical(dim(ab),dim(xy)),
              all(ab[,-(1:2)]==xy[,-(1:2)]),
              max(sqrt(rowSums((ab[,1:2]-xy[,1:2])^2))) < cfg$tolerancia_m)
    v <- a[[cfg$campo(k,y)]]
    stopifnot(is.numeric(v),length(v)==length(id),
              all(v[is.finite(v)]>=0 & v[is.finite(v)]<=100.0001))
    valores[[paste(k,y)]] <- v
  }

  # 3. Selecionar centroides na interseção estado x delimitação.
  camada <- function(f) sf::st_union(sf::st_make_valid(sf::st_transform(
    sf::st_geometry(sf::st_read(f,quiet=TRUE)),cfg$crs_area)))
  est <- lapply(cfg$estados,camada)
  lim <- lapply(cfg$limites,camada)
  pt <- sf::st_centroid(geo)
  sel <- list()
  for(d in names(lim)) {
    usados <- integer()
    for(u in names(est)) {
      r <- sf::st_intersection(est[[u]],lim[[d]])
      ix <- sort(unique(unlist(sf::st_intersects(sf::st_transform(r,sf::st_crs(pt)),pt))))
      if(!length(ix)) stop("Recorte vazio: ",u," ",d)
      if(any(ix %in% usados)) stop("Centroides em dois estados: ",paste(id[intersect(ix,usados)],collapse=", "))
      usados <- c(usados,ix)
      sel[[paste(u,d,sep="_")]] <- ix
    }
  }
  stopifnot(length(sel)>0,length(sel)==length(est)*length(lim))
  # 4. Queen na grade inteira. A restrição ocorre antes da padronização.
  list(id=id,sel=sel,nb=spdep::poly2nb(geo,queen=TRUE,snap=cfg$snap_m),
       valores=valores,cfg=cfg)
}

pesos <- function(b,r,k,y,cache) {
  ix <- b$sel[[r]]
  v <- b$valores[[paste(k,y)]][ix]
  ok <- is.finite(v)
  if(sum(ok)<4 || sd(v[ok])==0) stop("Amostra insuficiente ou constante: ",r,k,y)
  # Reutilizar pesos apenas para os mesmos IDs válidos no mesmo recorte.
  if(!identical(cache$r,r)) {
    cache$r <- r
    cache$itens <- list()
  }
  for(item in cache$itens) if(identical(item$ok,ok)) {
    item$x <- v[ok]
    return(item)
  }
  stopifnot(requireNamespace("spdep",quietly=TRUE))
  nb <- subset(b$nb,seq_along(b$nb) %in% ix[ok])
  iso <- spdep::card(nb)==0
  if(sum(!iso)<4) stop("Poucas células com vizinhos: ",r,k,y)
  item <- list(x=v[ok],ok=ok,iso=iso,w=spdep::nb2listw(nb,style="W",zero.policy=TRUE))
  cache$itens[[length(cache$itens)+1]] <- item
  item
}

salvar <- function(b,tabela,nome) {
  dir.create(b$cfg$saida,recursive=TRUE,showWarnings=FALSE)
  write.csv2(tabela,file.path(b$cfg$saida,paste0(nome,".csv")),row.names=FALSE)
}

# 5. Teste unilateral positivo, variância sob aleatorização, por recorte.
moran_global <- function(b) {
  linhas <- list()
  cache <- new.env()
  for(r in names(b$sel)) for(k in b$cfg$categorias) for(y in b$cfg$anos) {
    a <- pesos(b,r,k,y,cache)
    m <- spdep::moran.test(a$x,a$w,randomisation=TRUE,alternative="greater",
                           zero.policy=TRUE,adjust.n=TRUE)
    linhas[[length(linhas)+1]] <- data.frame(r,k,y,N=length(a$ok),
      validos=sum(a$ok),isolados=sum(a$iso),moran_i=unname(m$estimate[1]),
      esperanca=unname(m$estimate[2]),variancia=unname(m$estimate[3]),
      z=unname(m$statistic),p_valor=m$p.value)
  }
  tab <- do.call(rbind,linhas)
  salvar(b,tab,"global")
  invisible(tab)
}
if(sys.nframe()==0L) moran_global(preparar())
