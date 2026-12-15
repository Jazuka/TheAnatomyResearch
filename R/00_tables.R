outdir <- file.path(output_dir, 'tables')
dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
groups <- levels(A$employment)
short <- c('Full-time','Part-time','Seeking','Not seeking')
keys <- c(domains,'Expected breadth (domains, not pp)')
lab <- setNames(labels_domain,domains)
all_lab <- c(labels_domain,'Expected breadth (domains)')
readout <- function(n) read.csv(file.path(output_dir,n),check.names=FALSE,stringsAsFactors=FALSE)
num <- function(x,d=2) {
  stopifnot(all(is.finite(x)))
  formatC(x,format='f',digits=d)
}
one <- function(x) {stopifnot(nrow(x)==1); x}
lookup <- function(x,g,k) one(x[x$employment==g & x$domain==k,,drop=FALSE])
ci <- function(x,d=2) paste0('[',num(x$lower,d),', ',num(x$upper,d),']')
cell <- function(x,d=2) paste0(num(x$estimate,d),' ',ci(x,d))
wide <- function(labels,gs,fun,first='Domain',gn=short[match(gs,groups)]) {
  res <- data.frame(labels,check.names=FALSE,stringsAsFactors=FALSE); names(res)<-first
  for (i in seq_along(gs)) res[[gn[i]]] <- vapply(seq_along(labels),function(j)fun(gs[i],j),character(1))
  res
}
html_escape <- function(x) {x<-gsub('&','&amp;',x,fixed=TRUE);x<-gsub('<','&lt;',x,fixed=TRUE);gsub('>','&gt;',x,fixed=TRUE)}
parts <- character(); index <- list(); word_tables <- list()
emit <- function(id,title,x,note,merge_cols=integer()) {
  stopifnot(nrow(x)>0,ncol(x)>1)
  write.csv(x,file.path(outdir,paste0(id,'.csv')),row.names=FALSE,na='')
  if (show_tables) {
    cat('\n', title, '\n', sep='')
    print(x, row.names=FALSE, right=FALSE)
    cat('Source. Own calculations.\nNote. ', note, '\n', sep='')
  }
  x<-as.data.frame(lapply(x,as.character),check.names=FALSE)
  spans<-matrix(1L,nrow(x),ncol(x))
  for(k in merge_cols) {
    i<-1L
    while(i<=nrow(x)) {
      j<-i
      while(j<nrow(x) && identical(x[[k]][j+1L],x[[k]][i]) &&
            (k==1L || identical(as.character(unlist(x[j+1L,seq_len(k-1L),drop=FALSE])),as.character(unlist(x[i,seq_len(k-1L),drop=FALSE]))))) j<-j+1L
      if(j>i) {spans[i,k]<-j-i+1L;spans[(i+1L):j,k]<-0L}
      i<-j+1L
    }
  }
  if (use_packages) {
    ft <- flextable::flextable(x)
    for (k in merge_cols) for (i in which(spans[,k]>1L)) {
      ft <- flextable::merge_at(ft, i=seq.int(i, i+spans[i,k]-1L), j=k)
    }
    ft <- flextable::theme_booktabs(ft)
    ft <- flextable::font(ft, fontname='Times New Roman', part='all')
    ft <- flextable::fontsize(ft, size=9, part='all')
    ft <- flextable::align(ft, align='right', part='body')
    ft <- flextable::align(ft, j=unique(c(1L,merge_cols)), align='left', part='body')
    ft <- flextable::valign(ft, valign='top', part='body')
    ft <- flextable::add_footer_lines(ft, values=c('Source. Own calculations.', paste0('Note. ',note)))
    ft <- flextable::fontsize(ft, size=9, part='footer')
    ft <- flextable::autofit(ft)
    ft <- flextable::set_table_properties(ft, layout='autofit', width=1)
    word_tables[[title]] <<- ft
  }
  rows<-vapply(seq_len(nrow(x)),function(i){
    tds<-vapply(seq_len(ncol(x)),function(k){
      n<-spans[i,k];if(n==0L)return('')
      paste0('<td',if(n>1L)paste0(' rowspan="',n,'"') else '',if(k==1L || k %in% merge_cols)' class="label"' else '', '>',html_escape(x[[k]][i]),'</td>')
    },character(1));paste0('<tr>',paste(tds,collapse=''),'</tr>')
  },character(1))
  parts <<- c(parts,paste0('<section><h2>',html_escape(title),'</h2><table><thead><tr>',paste0('<th>',html_escape(names(x)),'</th>',collapse=''),'</tr></thead><tbody>',paste(rows,collapse=''),'</tbody></table><p class="note">Source. Own calculations. Note. ',html_escape(note),'</p></section>'))
  index[[length(index)+1L]] <<- data.frame(id=id,title=title,rows=nrow(x),columns=ncol(x))
}
