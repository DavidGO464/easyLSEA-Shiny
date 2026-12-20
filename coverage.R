# Heatmap coverage is calculated after analysis. The plotting table already
# contains the package's means, unique lipid counts and chain counts.
coverage_key <- function(lengths, bonds) paste(lengths, bonds, sep=":")

coverage_table <- function(tiles, parsed, cls, target=100, basis="frequency", es=FALSE) {
  txt <- function(en,sp) if (es) sp else en
  validate(need(length(target)==1 && is.finite(target) && target>0 && target<=100,
    txt("Enter a percentage greater than 0 and at most 100.",
        "Ingresa un porcentaje mayor que 0 y menor o igual a 100.")))
  stopifnot(basis %in% c("frequency","abundance"))
  cells <- coverage_key(tiles$cl_f,tiles$cs_f)
  mass <- tiles$n_chain_obs
  source <- "appearances"
  if (basis=="abundance") {
    x <- parsed[parsed$LipidClass %in% cls & !is.na(parsed$logFC),,drop=FALSE]
    source <- if ("AveExpr" %in% names(x)) "2^AveExpr" else "weight"
    raw <- if (source=="2^AveExpr") x$AveExpr else x$weight
    msg <- paste0(cls,txt(" needs valid AveExpr or linear weights for abundance coverage. Select frequency instead.",
                          " requiere AveExpr o pesos lineales válidos para la cobertura por abundancia. Elige frecuencia."))
    validate(need(is.numeric(raw) && length(raw)>0 && all(is.finite(raw)),msg))
    # Rescaling by a class-wide constant preserves all shares and prevents overflow.
    if(source=="2^AveExpr") {
      w <- 2^(raw-max(raw))
      validate(need(all(w>0),msg))
    } else {
      validate(need(all(raw>=0) && max(raw)>0,msg))
      w <- raw/max(raw)
    }
    id <- match(coverage_key(x$analysis_chain_cl,x$analysis_chain_cs),cells)
    stopifnot(!anyNA(id),all(tabulate(id,nbins=length(cells))==tiles$n_chain_obs))
    mass <- as.numeric(tapply(w,factor(id,levels=seq_along(cells)),sum,default=0))
  }
  total <- sum(mass)
  validate(need(is.finite(total) && total>0,paste(cls,txt("has no usable observations.","no tiene observaciones válidas."))))
  # Shortest descending prefix reaching the target, extended to include every
  # cell tied at its boundary. At 100% even observed cells of zero weight stay.
  keep <- rep(TRUE,length(mass))
  if (target<100) {
    ranked <- sort(mass,decreasing=TRUE)
    cutoff <- ranked[which(cumsum(ranked)/total >= (target/100)*(1-1e-13))[1L]]
    keep <- mass >= cutoff*(1-1e-12)
  }
  achieved <- 100*sum(mass[keep])/total
  data.frame(LipidClass=cls,chain=cells,chain_observations=tiles$n_chain_obs,
    unique_lipids=tiles$n_lip_cell,mean_log2FC=tiles$mean_logFC,
    basis=basis,weight_source=source,share_pct=100*mass/total,
    target_pct=target,displayed_pct=achieved,displayed=keep,stringsAsFactors=FALSE)
}

coverage_text <- function(tab, es=FALSE) {
  txt <- function(en,sp) if(es) sp else en
  num <- function(v) format(round(v,2),trim=TRUE,scientific=FALSE,decimal.mark=if(es) "," else ".")
  keep <- tab$displayed
  n <- tab$chain_observations
  a <- tab$displayed_pct[1]
  pct <- if(a<100 && round(a,2)==100) "<100" else num(a)
  basis <- if(tab$basis[1]=="frequency") txt("Frequency","Frecuencia") else
    paste0(txt("Relative signal","Señal relativa")," (",tab$weight_source[1],")")
  paste0(basis," ",pct,"% · ",txt("Target ","Objetivo "),num(tab$target_pct[1]),"% · ",
    sum(n[keep]),"/",sum(n),txt(" chain observations"," apariciones")," · ",
    sum(keep),"/",length(keep),txt(" cells"," celdas"))
}

trim_tiles <- function(g,tab) {
  if(all(tab$displayed)) return(g)
  keys <- tab$chain[tab$displayed]
  trim <- function(d) {
    keep <- coverage_key(d$cl_f,d$cs_f) %in% keys
    droplevels(d[keep,,drop=FALSE])
  }
  g$data <- trim(g$data)
  # Some label layers (e.g. significant counts) carry their own cell table.
  # Give those layers new data without mutating Shiny's cached source plot.
  for(i in seq_along(g$layers)){
    ly <- g$layers[[i]]
    if(is.data.frame(ly$data) && all(c("cl_f","cs_f") %in% names(ly$data)))
      g$layers[[i]] <- ggplot2::ggproto(NULL,ly,data=trim(ly$data))
  }
  g
}
