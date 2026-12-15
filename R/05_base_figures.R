draw_plot <- function(name, width, height, draw) {
  svg(file.path(output_dir, 'figures', name), width=width, height=height, pointsize=10)
  device <- dev.cur()
  tryCatch(draw(), finally=dev.off(device))
  if (show_plots && interactive()) draw()
}
cols <- c('#146C60','#3669A8','#A66B29','#7C5A8C')
lev <- levels(A$employment)
if (use_packages) {
  save_plot <- function(p, name, width, height) {
    ggplot2::ggsave(file.path(output_dir, 'figures', name), plot=p,
                    device=svglite::svglite, width=width, height=height, units='in', bg='white')
    if (show_plots && interactive()) print(p)
  }
  z <- preval
  z$domain <- factor(z$domain, levels=domains, labels=labels_domain)
  z$employment <- factor(z$employment, levels=lev)
  theme <- ggplot2::theme_classic(base_size=10) +
    ggplot2::theme(legend.position='bottom', legend.title=ggplot2::element_blank())
  p <- ggplot2::ggplot(z, ggplot2::aes(domain, pct, fill=employment)) +
    ggplot2::geom_col(position=ggplot2::position_dodge(.82), width=.75) +
    ggplot2::scale_fill_manual(values=cols) + ggplot2::labs(x=NULL,y='Frequent deprivation (%)') +
    ggplot2::guides(fill=ggplot2::guide_legend(nrow=2)) + theme
  save_plot(p, 'figure1_domain_prevalence.svg', 8.2, 4.8)
  co <- primary$contrasts[primary$contrasts$domain %in% domains,]
  co$domain <- factor(co$domain, levels=rev(domains), labels=rev(labels_domain))
  co$employment <- factor(co$employment, levels=lev[-1])
  p <- ggplot2::ggplot(co, ggplot2::aes(estimate, domain, colour=employment, shape=employment)) +
    ggplot2::geom_vline(xintercept=0, linetype=2, colour='grey60') +
    ggplot2::geom_errorbar(ggplot2::aes(xmin=lower,xmax=upper), orientation='y',
                          position=ggplot2::position_dodge(width=.5), width=.13) +
    ggplot2::geom_point(position=ggplot2::position_dodge(width=.5), size=2) +
    ggplot2::scale_colour_manual(values=cols[-1]) +
    ggplot2::scale_shape_manual(values=16:18) +
    ggplot2::labs(x='Adjusted difference (percentage points)', y=NULL) + theme
  save_plot(p, 'figure2_adjusted_domain_contrasts.svg', 8.2, 5)
} else {
draw_plot('figure1_domain_prevalence.svg', 8.2, 4.8, function() {
  layout(matrix(c(1,2),1),widths=c(3.3,1.6)); par(mar=c(4.2,4.5,1.2,0.4))
  mat<-sapply(lev,function(g)preval$pct[preval$employment==g])
  barplot(t(mat),beside=TRUE,col=cols,border=NA,names.arg=labels_domain,ylim=c(0,max(50,ceiling(max(mat)/10)*10)),ylab='Frequent deprivation (%)',cex.names=.86,las=1)
  par(mar=c(0,0,0,0));plot.new();legend('center',legend=c('Full-time paid','Part-time paid','No paid job, seeking','No paid job, not seeking'),fill=cols,bty='n',cex=.82)
})
co<-primary$contrasts[primary$contrasts$domain%in%domains,]
draw_plot('figure2_adjusted_domain_contrasts.svg', 8.2, 5, function() {
  layout(matrix(c(1,2),1),widths=c(3.3,1.6));par(mar=c(4.5,6.5,1.0,.4))
  rg<-range(c(0,co$estimate,co$lower,co$upper),na.rm=TRUE);pad<-max(2,diff(rg)*.08)
  plot(NA,xlim=rg+c(-pad,pad),ylim=c(.5,4.5),xlab='Adjusted difference (percentage points)',ylab='',yaxt='n',bty='l',las=1)
  axis(2,at=4:1,labels=labels_domain,las=1);abline(v=0,col='grey60',lty=2)
  for(i in 1:3) {g<-lev[i+1];v<-co[co$employment==g,];v<-v[match(domains,v$domain),]; yy<-4:1+(2-i)*.17
   if(all(is.finite(v$lower)&is.finite(v$upper)))segments(v$lower,yy,v$upper,yy,col=cols[i+1],lwd=1.3)
   points(v$estimate,yy,pch=15+i,col=cols[i+1],cex=1.1)}
  par(mar=c(0,0,0,0));plot.new();legend('center',legend=c('Part-time paid','No paid job, seeking','No paid job, not seeking'),pch=16:18,col=cols[2:4],bty='n',cex=.82)
})

}

lev <- levels(A$employment)
lab_emp <- c('Full-time paid','Part-time paid','No paid job, seeking','No paid job, not seeking')
mat_b <- sapply(lev,function(g){
  z<-breadth[breadth$employment==g,]
  z$cumulative_pct[match(1:4,z$domains)]
})
stopifnot(all(is.finite(mat_b)))
draw_plot('manuscript_figure1_cumulative_breadth.svg', 7.5, 4.8, function() {
  layout(matrix(c(1,2),2,1),heights=c(4,1));par(mar=c(4.3,4.5,.4,.6),las=1,bty='l')
  matplot(1:4,mat_b,type='n',xaxt='n',ylim=c(0,70),xlab='Number of frequently deprived domains (at least)',ylab='Respondents (%)')
  abline(h=seq(0,70,10),col='#dddddd',lwd=.7);axis(1,at=1:4,labels=c('1+','2+','3+','4'))
  matlines(1:4,mat_b,type='o',col=cols,pch=c(16,15,17,18),lty=1,lwd=1.7,cex=.9)
  par(mar=c(0,0,0,0));plot.new();legend('center',legend=lab_emp,col=cols,pch=c(16,15,17,18),lty=1,lwd=1.7,bty='n',ncol=2,cex=.85)
})
dec_m <- read.csv(file.path(output_dir, 'primary_adjusted_decomposition.csv'),check.names=FALSE)
mat_gap <- sapply(lev[-1],function(g){z<-dec_m[dec_m$employment==g,];z$contribution_domains[match(domains,z$domain)]})
stopifnot(all(is.finite(mat_gap)))
draw_plot('manuscript_figure2_adjusted_composition.svg', 7.5, 4.3, function() {
  layout(matrix(c(1,2),2,1),heights=c(3.6,1));par(mar=c(4.1,10.2,.5,.6),las=1,bty='l')
  mg<-mat_gap[,3:1,drop=FALSE]
  lo<-min(0,colSums(pmin(mg,0))); hi<-max(0,colSums(pmax(mg,0)))
  barplot(mg,horiz=TRUE,beside=FALSE,col=cols,border=NA,names.arg=c('Not seeking paid work','Seeking paid work','Part-time paid'),xlim=c(min(0,lo*1.08),max(.5,hi*1.08)),xlab='Additional frequently deprived domains',cex.names=.88)
  abline(v=0,col='grey50',lwd=.7)
  par(mar=c(0,0,0,0));plot.new();legend('center',legend=labels_domain,fill=cols,bty='n',ncol=4,cex=.84)
})
