# 1. Usar exatamente a configuração, seleção e pesos do Moran Global.
source("02_moran_global.R",encoding="UTF-8")
alfa_lisa <- 0.05

lisa <- function(b,alfa=alfa_lisa) {
  stopifnot(alfa>0,alfa<1)
  gr <- c("HH","LL","HL","LH","NS","NAval")
  anual <- matriz <- grupos <- saldo <- list()
  cache <- new.env()
  for(r in names(b$sel)) for(k in b$cfg$categorias) {
    ids <- b$id[b$sel[[r]]]
    N <- length(ids)
    pares <- data.frame(id=ids)
    for(y in b$cfg$anos) {
      # 2. Teste local condicional bilateral. Lag zero não classifica isolados.
      a <- pesos(b,r,k,y,cache)
      z <- as.numeric(scale(a$x))
      lag <- spdep::lag.listw(a$w,z,zero.policy=TRUE)
      m <- spdep::localmoran(a$x,a$w,conditional=TRUE,alternative="two.sided",zero.policy=TRUE)
      p <- m[,5]
      q <- rep("NAval",N)
      q[a$ok] <- ifelse(a$iso | !is.finite(p),"NAval",
        ifelse(p>alfa | z==0 | lag==0,"NS",
               paste0(ifelse(z>0,"H","L"),ifelse(lag>0,"H","L"))))
      stopifnot(all(q %in% gr))
      pares[[paste0("ano",y)]] <- q
      anual[[length(anual)+1]] <- data.frame(r,k,y,N,sem_dado=sum(!a$ok),
        isolados=sum(a$iso),p_indef_com_vizinho=sum(!a$iso & !is.finite(p)),
        as.data.frame.matrix(t(table(factor(q,levels=gr)))))
    }
    # 3. Transições entre os mesmos IDs. Denominador: todas as células.
    x <- pares[[2]]
    y <- pares[[3]]
    na <- x=="NAval" | y=="NAval"
    tt <- as.data.frame(table(origem=factor(x,levels=gr),destino=factor(y,levels=gr)))
    matriz[[length(matriz)+1]] <- data.frame(r,k,tt,pct=100*tt$Freq/N)
    tipo <- ifelse(na,6,ifelse(x==y,5,match(y,c("HH","LL","NS"),nomatch=4)))
    n <- tabulate(tipo,6)
    stopifnot(sum(n)==N)
    grupos[[length(grupos)+1]] <- data.frame(r,k,N,HH=n[1],LL=n[2],NS=n[3],
      outras=n[4],inalterada=n[5],NAval=n[6])
    # 4. Saldo anual em pontos percentuais e alternativa só com pares avaliados.
    for(h in gr[1:2]) {
      n1 <- sum(x==h)
      n2 <- sum(y==h)
      saldo[[length(saldo)+1]] <- data.frame(r,k,h,N,n_inicio=n1,n_fim=n2,
        pp=100*(n2-n1)/N,pp_pares_sobre_total=100*(sum(y==h & !na)-sum(x==h & !na))/N)
    }
    salvar(b,pares,paste0("classes_",r,"_",k))
  }
  # 5. Exportar tabelas sem agregar estados antes dos testes.
  out <- lapply(list(an=anual,mat=matriz,tr=grupos,sal=saldo),function(x) do.call(rbind,x))
  for(nm in names(out)) salvar(b,out[[nm]],nm)
  invisible(out)
}
if(sys.nframe()==0L) lisa(preparar())
