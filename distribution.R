# Box emphasis is a display choice. Keep the primary decision in Significant.
dist_rules <- function(tab, primary, es=FALSE) {
  pr <- unname(bubble_engine[primary])
  if (!"Concordance" %in% names(tab))
    return(c(primary=paste(if(es) "Prueba principal" else "Primary test",paste0("(",pr,")"))))
  c(both=if(es) "Ambas (KS y fgsea)" else "Both (KS and fgsea)",fgsea="fgsea",ks="KS")
}
dist_flags <- function(z, rule, cutoff) {
  rule <- match.arg(rule,c("both","ks","fgsea","primary"))
  if(rule=="primary") return(z$Significant %in% TRUE)
  # Each method uses its own FDR, even if the other test has a missing FDR.
  ks <- is.finite(z$FDR_KS) & z$FDR_KS < cutoff
  fg <- is.finite(z$FDR_fgsea) & z$FDR_fgsea < cutoff
  switch(rule,both=ks & fg,ks=ks,fgsea=fg)
}
dist_categories <- function(src,z) {
  v <- as.character(src$data$conc)
  if("Concordance" %in% names(z)){
    i <- match(as.character(src$data$Group),z$Group)
    v[!is.finite(z$FDR_KS[i]) | !is.finite(z$FDR_fgsea[i])] <- "Missing FDR"
  }
  v
}
distribution_view <- function(src,z,pr,cutoff,rule,only,unknown,fc,st,es,
                              border,shade,point,key,gap,dark) {
  txt <- function(en,sp) if(es) sp else en
  rules <- dist_rules(z,pr,es)
  if("primary" %in% names(rules) || (pr=="camera" && identical(rule,"primary"))) {
    rule <- "primary"
  } else if(length(rule)!=1L || !rule %in% names(rules)) {
    rule <- "both"
  }
  primary_mode <- identical(rule,"primary")
  dual_label <- identical(rule,"both")
  d <- src$data
  d$conc <- dist_categories(src,z)
  flag <- dist_flags(z,rule,cutoff)
  d$Highlighted <- flag[match(as.character(d$Group),z$Group)] %in% TRUE
  keep <- unknown | !as.character(d$Group) %in% UNKNOWN_GROUPS
  if (only) keep <- keep & d$Highlighted
  d <- d[keep,,drop=FALSE]
  validate(need(nrow(d)>0,txt("No sets match this selection. Choose another highlight.",
                                "Ningún conjunto coincide. Cambia el resaltado.")))
  d$Group <- droplevels(d$Group)
  lab <- z[flag & z$Group %in% levels(d$Group),,drop=FALSE]
  span <- diff(range(d[[fc]]))
  if(span==0) span <- 1
  primary_name <- unname(bubble_engine[pr])
  dual <- "Concordance" %in% names(z)
  pal <- if(dual) c("Both"="#D55E00","fgsea only"="#CC79A7","KS only"="#0072B2",
                    "Neither"="grey60","Missing FDR"="#866BB0") else
                    c("Significant"="#D55E00","Not significant"="grey60")
  clabs <- if(es) c("Both"="Ambas","fgsea only"="Solo fgsea","KS only"="Solo KS",
    "Neither"="Ninguna","Missing FDR"="FDR faltante","Significant"="Significativo",
    "Not significant"="No significativo") else setNames(names(pal),names(pal))
  rule_name <- if(primary_mode) primary_name else unname(rules[rule])
  sub <- paste0(txt("Thick border: ","Borde grueso: "),rule_name," · FDR < ",cutoff,
                txt(" · Primary test: "," · Prueba principal: "),primary_name)
  cap <- if(dual) txt("Each dot represents one lipid. Color indicates which tests passed for the entire set.",
                     "Cada punto representa un lípido. El color indica qué pruebas superó el conjunto.") else
    txt("Dot color indicates significance for the entire set.","El color indica la significación del conjunto.")
  if(dual_label && st$show_labels && nrow(lab))
    cap <- txt("Color shows set-level significance. Values labeled KS and fgsea are FDRs.",
               "El color resume la significación del conjunto. KS y fgsea indican sus respectivos FDR.")
  wrap <- function(x,sz) paste(strwrap(x,width=max(24,floor(st$width*1.12/sz))),collapse="\n")
  g <- ggplot2::ggplot(d,src$mapping) +
    ggplot2::geom_hline(yintercept=0,linetype="dashed",colour="grey45",linewidth=.4)
  for (h in c(FALSE,TRUE)) {
    rows <- d[d$Highlighted==h,,drop=FALSE]
    if(nrow(rows)) g <- g + ggplot2::geom_boxplot(data=rows,
      colour=if(h) border else "grey55", fill=if(h) shade else "white",
      linewidth=if(h) 1.1 else .35,outlier.shape=NA,width=.65)
  }
  g <- g + ggplot2::geom_point(ggplot2::aes(fill=conc),shape=21,colour="grey20",
      stroke=.15,size=point,alpha=.8,position=ggplot2::position_jitter(width=.18,height=0,seed=1L)) +
    ggplot2::scale_fill_manual(values=pal,labels=clabs,name=NULL,drop=TRUE) +
    ggplot2::guides(fill=ggplot2::guide_legend(override.aes=list(size=key,alpha=1))) +
    ggplot2::scale_x_discrete(limits=levels(d$Group)) +
    ggplot2::labs(title=src$labels$title,x=NULL,y=src$labels$y,
       subtitle=wrap(sub,st$subtitle),caption=wrap(cap,10)) + src$theme +
    ggplot2::theme(plot.caption.position="plot",plot.caption=ggplot2::element_text(
        size=10,colour=if(dark) "#E5E7EB" else "#374151",hjust=0))
  if (nrow(lab) && st$show_labels) {
    fmt <- function(x) {
      value <- ifelse(is.finite(x),formatC(x,format="e",digits=1),"NA")
      if(dual_label) sub("e-0","e-",value,fixed=TRUE) else value
    }
    m <- if(primary_mode) pr else rule
    lab$label <- switch(m,
      ks=paste0("FDR=",fmt(lab$FDR_KS),"\nD=",sprintf("%.2f",lab$KS_D)),
      fgsea=paste0("FDR=",fmt(lab$FDR_fgsea),"\nNES=",sprintf("%+.2f",lab$NES)),
      camera=paste0("FDR=",fmt(lab$FDR_primary)),
      paste0("KS=",fmt(lab$FDR_KS),"\nfgsea=",fmt(lab$FDR_fgsea),"\nNES=",sprintf("%+.2f",lab$NES)))
    lab$y_lbl <- max(d[[fc]]) + .06*span + gap
    g <- g + ggplot2::geom_label(data=lab,ggplot2::aes(x=Group,y=y_lbl,label=label),
        inherit.aes=FALSE,fill="white",colour="grey12",size=st$label_size,
        hjust=.5,vjust=0,linewidth=.15,lineheight=.98,label.padding=grid::unit(.15,"lines"))
    g <- g + ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=c(.05,
      max(.21,min(.68,st$label_size*st$width/st$height/19)))))
  }
  attr(g,"highlight_rule") <- rule_name
  g
}
