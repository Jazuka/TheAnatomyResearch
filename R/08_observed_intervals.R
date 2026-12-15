# Ratio-score intervals for observed frequent shortage rates, retaining district dependence.
G <- length(unique(A$district_id)); q <- qt(.975,G-1); qsim <- qt(1-.05/(2*3984),G-1)
Y <- as.data.frame(A[,domains]>=3); Y[['All four']] <- rowSums(Y)==4
scores <- list(); rates <- list(); rows <- list()
for (k in names(Y)) for (typ in c('weighted','unweighted')) for (g in groups) {
  idx <- A$employment==g; w <- if(typ=='weighted') A$weight else rep(1,nrow(A)); w[!idx] <- 0
  y <- as.numeric(Y[[k]]); p <- sum(w*y)/sum(w); sc <- rowsum(matrix(w*(y-p)/sum(w),ncol=1),A$district_id,reorder=TRUE)
  se <- sqrt(G/(G-1)*sum(sc^2)); id <- paste(k,typ,g,sep='|'); scores[[id]] <- sc; rates[[id]] <- p
  rows[[length(rows)+1L]] <- data.frame(measure=k,type=typ,group=g,events=sum(y[idx]),n=sum(idx),pct=100*p,lower=100*max(0,p-q*se),upper=100*min(1,p+q*se))
}
obs_ci <- do.call(rbind,rows); write_out(obs_ci,'observed_intervals.csv')
getrate <- function(k,g,typ) one(obs_ci[obs_ci$measure==k & obs_ci$group==g & obs_ci$type==typ,])
ratecell <- function(z) paste0(num(z$pct),' ',ci(z))
s12a <- wide(c(labels_domain,'All four'),groups,function(g,j)ratecell(getrate(c(domains,'All four')[j],g,'weighted')),first='Measure')
emit('Table_S12a','Supplementary Table S12a. Observed frequent shortage rates and pointwise intervals',s12a,'Weighted proportions with district ratio-score 95% intervals, bounded at 0 and 100; not design-based.')
s12b <- do.call(rbind,lapply(seq_along(groups),function(j) {g <- groups[j]; w <- getrate('All four',g,'weighted'); u <- getrate('All four',g,'unweighted'); data.frame(Group=short[j],`Events / n`=paste(w$events,w$n,sep='/'),`Weighted % [95% CI]`=ratecell(w),`Unweighted % [95% CI]`=ratecell(u),check.names=FALSE)}))
contrasts <- do.call(rbind,lapply(c('weighted','unweighted'),function(typ) {
  a <- paste('All four',typ,groups[4],sep='|'); b <- paste('All four',typ,groups[2],sep='|')
  e <- rates[[a]]-rates[[b]]; se <- sqrt(G/(G-1)*sum((scores[[a]]-scores[[b]])^2))
  data.frame(type=typ,estimate=100*e,lower=100*(e-q*se),upper=100*(e+q*se),sim_lower=100*(e-qsim*se),sim_upper=100*(e+qsim*se))
}))
write_out(contrasts,'observed_all_four_contrasts.csv')
w <- contrasts[1,]; u <- contrasts[2,]
emit('Table_S12b','Supplementary Table S12b. Overlapping frequent shortages: all four necessities',s12b,paste0('Pointwise district-cluster intervals. Weighted not-seeking minus part-time contrast ',cell(w),' pp; simultaneous (3,984 weighted joint contrasts) [',num(w$sim_lower),', ',num(w$sim_upper),']. Unweighted contrast ',cell(u),' pp.'))
