# Input tables never enter the source text. All literal arguments are from
# the validated call, quoted by R, and checked before display or download.
replay_lines <- function(args, es=FALSE) {
  txt <- function(en,sp) if(es) sp else en
  stopifnot(all(names(args) %in% names(formals(easyLSEA::easyLSEA))))
  fields <- c(intersect(c("data","expr","samples"),names(args)),
              setdiff(names(args),c("data","expr","samples")))
  rows <- vapply(fields,function(k){
    x <- args[[k]]
    if(k %in% c("data","expr","samples")) {
      value <- paste0("inputs$",k)
    } else {
      stopifnot(is.null(x) || is.atomic(x))
      value <- paste(deparse(x,width.cutoff=90L,control=c("keepInteger","keepNA")),collapse="\n    ")
      if (is.double(x) && length(x)==1 && !identical(as.numeric(value),x))
        value <- sprintf("%.17g",x)
    }
    paste0("  ",k," = ",value)
  },"",USE.NAMES=FALSE)
  lines <- c(txt("# Run from the extracted folder. Only use trusted RDS files.",
                 "# Ejecuta desde la carpeta extraída. Usa solo archivos RDS de confianza."),
    'stopifnot(as.character(packageVersion("easyLSEA")) == "0.3.1")',
    'inputs <- readRDS("analysis_inputs.rds")',"",
    'result <- easyLSEA::easyLSEA(',paste0(rows,c(rep(",",length(rows)-1L),"")),')',"",
    'print(result)','result$lsea$combined',
    if(isTRUE(args$run_chains)) 'result$chains$trends')
  invisible(parse(text=lines))
  lines
}
write_replay <- function(folder,args,es=FALSE) {
  saveRDS(args,file.path(folder,"analysis_inputs.rds"))
  writeLines(enc2utf8(replay_lines(args,es)),file.path(folder,"reproduce.R"),useBytes=TRUE)
}
