# Display only. All scores and adjusted p-values come from the completed run.
bubble_levels <- c("01_Class"="LipidClass", "02_LMAPS"="LipidCategory_LMAPS",
                   "03_Functional"="LipidCategory_functional")
bubble_engine <- c(ks="KS", fgsea="fgsea", camera="CAMERA")

# The package's generic "bubble" is its primary engine. Give each engine
# one entry and offer the two-test comparison only when both tests ran.
bubble_types <- function(d) {
  out <- c(ks="FDR_KS", fgsea="FDR_fgsea", camera="FDR_camera")
  available <- names(out)[out %in% names(d)]
  if (all(c("ks","fgsea") %in% available)) available <- c(available,"combined")
  if (!length(available)) return(character())
  paste0("bubble_", available)
}

bubble_chart <- function(d, type, threshold, case, ref, level, st, es=FALSE,
                         show_unknown=FALSE, significant=FALSE, rule="primary",
                         layout="pair", ks_metric="g", key_size=4.5,
                         labels=c("FDR","DS","NES","n"), gap=0.15, dark=FALSE) {
  txt <- function(en,sp) if (es) sp else en
  engine <- sub("^bubble_", "", type)
  combined <- engine=="combined"
  pair <- combined && layout=="pair"
  primary <- as.character(d$Primary_engine[[1]])
  primary_name <- unname(bubble_engine[primary])
  metric <- if (combined) primary else engine
  # In the one-axis comparison the x-axis is exactly the original primary score.
  use_d <- ks_metric=="D" && (pair || engine=="ks")
  passes <- function(x) is.finite(x) & x < threshold
  d <- d[is.finite(d$Size) & (show_unknown | !(d$Group %in% UNKNOWN_GROUPS)),,drop=FALSE]
  validate(need(nrow(d)>0,txt("No sets to show. Check the group filters.",
                            "No hay conjuntos visibles. Revisa los filtros.")))
  filter_name <- txt("All sets","Todos los conjuntos")
  if (significant) {
    criterion <- if (!combined) metric else rule
    ok <- switch(criterion, ks=passes(d$FDR_KS), fgsea=passes(d$FDR_fgsea),
      camera=passes(d$FDR_camera), primary=passes(d$FDR_primary),
      either=passes(d$FDR_KS) | passes(d$FDR_fgsea),
      both=passes(d$FDR_KS) & passes(d$FDR_fgsea))
    label <- switch(criterion, primary=primary_name,
                    either=txt("KS or fgsea","KS o fgsea"),
                    both=txt("KS and fgsea","KS y fgsea"), unname(bubble_engine[criterion]))
    filter_name <- paste0(label," FDR < ",threshold)
    d <- d[ok,,drop=FALSE]
    validate(need(nrow(d)>0,paste(txt("No visible sets pass","Ningún conjunto visible cumple"),
                                   filter_name)))
  }
  score <- function(m) switch(m,
    ks=if (use_d) d$KS_D else d$DirectionalScore, fgsea=d$NES,
    camera=ifelse(d$Direction_camera=="Up",1,-1)*(-log10(d$camera_pval)))
  d$effect <- score(metric)
  if (pair) {
    d$ks_axis <- score("ks")
    visible <- is.finite(d$NES) | is.finite(d$ks_axis)
  } else visible <- is.finite(d$effect)
  omitted <- sum(!visible)
  d <- d[visible,,drop=FALSE]
  validate(need(nrow(d)>0,txt("No finite scores for this view. Check the results table.",
                              "No hay valores finitos para esta vista. Revisa la tabla de resultados.")))
  d <- d[order(d$effect,d$Group,na.last=TRUE),,drop=FALSE]
  d$Group <- factor(d$Group,levels=as.character(d$Group))
  contrast <- paste(case,"vs",ref)
  role <- if (metric==primary) txt("primary","principal") else txt("sensitivity","sensibilidad")
  describe <- function(x) paste(strwrap(x, width=max(32,floor(st$width*1.1/st$subtitle))),collapse="\n")
  darktext <- if (dark) "#E5E7EB" else "#252B32"
  nlab <- txt("Lipids","Lípidos")
  ks_name <- if (use_d) txt("KS statistic D","Estadístico D de KS") else txt("Hedges' g of log2FC","g de Hedges del log2FC")
  xlab <- switch(metric,ks=ks_name, fgsea=txt("Normalized enrichment score (NES)","Puntuación de enriquecimiento normalizada (NES)"),
                 camera=txt("Signed -log10(p) for CAMERA","-log10(p) con signo de CAMERA"))
  note <- if (omitted) paste(omitted,txt("sets omitted (score unavailable).","conjuntos omitidos sin valor estimable.")) else NULL
  if (combined) {
    cats <- c("Both","fgsea only","KS only","Neither")
    names_show <- if(es) c("Ambas","Solo fgsea","Solo KS","Ninguna") else c("KS + fgsea","fgsea only","KS only","Neither")
    colors <- c("#D55E00","#CC79A7","#0072B2","#FFFFFF")
    shapes <- c(21,24,22,21)
    d$conc <- as.character(d$Concordance)
    missing <- !is.finite(d$FDR_KS) | !is.finite(d$FDR_fgsea)
    if (any(missing)) {
      d$conc[missing] <- "NA test"
      cats <- c(cats,"NA test")
      names_show <- c(names_show,txt("Missing FDR","FDR faltante"))
      colors <- c(colors,"#BBBBBB")
      shapes <- c(shapes,23)
    }
    # Count sets before making the two copies needed by the panels.
    d$conc <- factor(d$conc,levels=cats)
    legend <- sprintf("%s (%d)",names_show,as.integer(table(d$conc)))
    points <- d
    if (pair) {
      panels <- c("fgsea (NES)",if(use_d) "KS (D)" else txt("KS (Hedges' g)","KS (g de Hedges)"))
      points <- rbind(transform(d, effect=NES, panel=panels[1]),
                      transform(d, effect=ks_axis, panel=panels[2]))
      points$panel <- factor(points$panel,levels=panels)
      if (any(!is.finite(points$effect))) {
        points <- points[is.finite(points$effect),,drop=FALSE]
        note <- c(txt("Blank cells indicate unavailable scores.","Las celdas vacías indican valores no estimables."),note)
      }
      xlab <- NULL
    }
    title <- paste(txt("KS and fgsea","KS y fgsea"),level,sep=" · ")
    sub <- paste(contrast,paste(txt("Primary test","Prueba principal"),primary_name),filter_name,sep=" · ")
    guide_name <- paste0(txt("Tests with","Pruebas con")," FDR < ",threshold)
    g <- ggplot2::ggplot(d, ggplot2::aes(effect,Group)) +
      ggplot2::geom_vline(xintercept=0,linetype="dashed",colour="grey60") +
      ggplot2::geom_point(data=points,ggplot2::aes(size=Size,fill=conc,shape=conc),
                          colour="black",stroke=.6,show.legend=TRUE) +
      ggplot2::scale_shape_manual(values=setNames(shapes,cats),limits=cats,guide="none") +
      ggplot2::scale_fill_manual(values=setNames(colors,cats),limits=cats,breaks=cats,
                                 labels=legend,drop=FALSE,name=guide_name) +
      ggplot2::scale_size_continuous(range=c(2.5,9),name=nlab,
                        breaks=function(l) unique(round(pretty(l,n=3)))) +
      ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=.12),n.breaks=4) +
      ggplot2::guides(fill=ggplot2::guide_legend(order=1,override.aes=list(shape=shapes,
        size=key_size,colour="black",alpha=1)),
        size=ggplot2::guide_legend(order=2,override.aes=list(shape=21,fill="grey75",colour="grey25")))
    if (pair) g <- g + ggplot2::facet_grid(. ~ panel,scales="free_x",drop=FALSE)
    key <- if(pair)
      txt("Both panels repeat each set's KS and fgsea status. Each set counts once.",
          "Ambos paneles repiten el resultado de KS y fgsea. Cada conjunto se cuenta una vez.")
    else txt("Symbols summarize KS and fgsea. The axis shows the primary score.",
             "Los símbolos resumen KS y fgsea. El eje corresponde a la prueba principal.")
    note <- c(key,note)
  } else {
    d$fdr <- switch(metric,ks=d$FDR_KS,fgsea=d$FDR_fgsea,camera=d$FDR_camera)
    d$sig <- passes(d$fdr)
    d$status <- ifelse(!is.finite(d$fdr),"missing",ifelse(d$sig,"sig","ns"))
    d$fill_val <- ifelse(d$sig,d$effect,NA_real_)
    d$label <- vapply(seq_len(nrow(d)),function(i){
      parts <- c(if ("FDR" %in% labels) paste0("FDR=",formatC(d$fdr[i],format="e",digits=1)),
                 if ("DS" %in% labels && metric=="ks")
                   if(use_d) sprintf("D=%.2f",d$effect[i]) else sprintf("g=%+.2f",d$effect[i]),
                 if ("NES" %in% labels && metric=="fgsea") sprintf("NES=%+.2f",d$effect[i]),
                 if ("n" %in% labels) paste0("n=",d$Size[i]))
      paste(parts,collapse="  ")
    },character(1))
    title <- paste0(unname(bubble_engine[metric])," (",role,") · ",level)
    sub <- paste(contrast, filter_name,sep=" · ")
    if(metric!="camera") sub <- paste(sub,txt("Assumes independent lipids",
                                              "Supone independencia entre lípidos"),sep=" · ")
    limit <- max(abs(d$effect))
    if(limit==0) limit <- 1
    fill_scale <- if (use_d)
      ggplot2::scale_fill_gradient(low="#DCEBF7",high="#08519C",limits=c(0,1),na.value="white",name="KS D")
    else ggplot2::scale_fill_gradient2(low="#2166AC",mid="grey95",high="#B2182B",
      midpoint=0,limits=c(-limit,limit),na.value="white",
      name=switch(metric,ks="Hedges' g",fgsea="NES",camera=txt("Signed score","Con signo")))
    g <- ggplot2::ggplot(d,ggplot2::aes(effect,Group)) +
      ggplot2::geom_vline(xintercept=0,linetype="dashed",colour="grey60") +
      ggplot2::geom_point(ggplot2::aes(size=Size,fill=fill_val,colour=status),shape=21,stroke=.7) +
      fill_scale +
      ggplot2::scale_colour_manual(values=c(sig="black",ns="grey55",missing="#C58412"),
        labels=c(sig=paste0("FDR < ",threshold),ns=txt("Not significant","No significativo"),
                 missing=txt("Missing FDR","FDR faltante")),name=paste(bubble_engine[metric],"FDR")) +
      ggplot2::scale_size_continuous(range=c(2.5,10),name=nlab,
                                    breaks=function(l) unique(round(pretty(l,n=3)))) +
      ggplot2::guides(fill=ggplot2::guide_colourbar(order=1,
        theme=ggplot2::theme(legend.key.height=grid::unit(max(42,st$font*3.2),"mm"),
                             legend.key.width=grid::unit(5,"mm"))),
        colour=ggplot2::guide_legend(order=2,override.aes=list(size=3.3)),
        size=ggplot2::guide_legend(order=3,override.aes=list(shape=21,fill="grey75",colour="grey25")))
    display <- st$show_labels && any(nzchar(d$label))
    # Scale label spacing to the range of the plotted metric, so NES and
    # Hedges' g have the same visual gap even though their units differ.
    span <- diff(range(c(0,d$effect)))
    shift <- max(span,.001)*(.05*800/max(st$width,400)+gap*.24)
    if (display) g <- g + ggplot2::geom_text(ggplot2::aes(label=label),hjust=0,
        nudge_x=shift,colour=darktext,size=st$label_size)
    axis_breaks <- if(use_d) function(lim) {
      x <- pretty(c(0,min(lim[2],1)),n=4)
      x[x>=0 & x<=1]
    } else ggplot2::waiver()
    g <- g + ggplot2::scale_x_continuous(breaks=axis_breaks,
      expand=ggplot2::expansion(mult=c(.08,if(display) .92 else .09))) +
      ggplot2::coord_cartesian(clip="off")
  }
  g + ggplot2::labs(x=xlab,y=NULL,title=title,subtitle=describe(sub),
                    caption=if(length(note)) describe(paste(note,collapse=" ")) else NULL) +
    ggplot2::theme_bw(base_size=st$font) +
    ggplot2::theme(plot.title.position="plot",plot.caption.position="plot",
      plot.caption=ggplot2::element_text(size=10,colour=darktext,hjust=0),
      strip.background=ggplot2::element_rect(fill=if(dark) "#1B2D42" else "#EFF4F7",colour=NA),
      strip.text=ggplot2::element_text(face="bold",size=st$font,colour=darktext),
      panel.spacing.x=grid::unit(5,"mm"),legend.spacing.y=grid::unit(2,"mm"),
      legend.key.height=grid::unit(if(combined) max(7,key_size+2) else 5,"mm"),legend.margin=ggplot2::margin(1,1,1,1))
}
