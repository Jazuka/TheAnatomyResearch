profile <- function(d,sample) {
 out <- list()
 for(g in levels(d$employment)) {
  b <- d[d$employment==g,,drop=FALSE]; if(!nrow(b)) next
  for(k in c(domains,'cash')) for(v in 0:4) {
   ok <- !is.na(b[[k]]); if(!any(ok)) next
   out[[length(out)+1L]] <- data.frame(sample=sample,employment=g,domain=k,frequency=v,n=sum(ok),count=sum(b[[k]][ok]==v),pct=100*wm(b[[k]][ok]==v,b$weight[ok]))
  }
 }
 do.call(rbind,out)
}
profiles <- profile(A,'matched')
write_out(profiles,'table2_frequency_profiles.csv')
breadth <- do.call(rbind,lapply(levels(A$employment),function(g){b<-A[A$employment==g,,drop=FALSE]; y<-rowSums(b[,domains]>=3);data.frame(employment=g,domains=0:4,n=vapply(0:4,function(k)sum(y==k),integer(1)),pct=vapply(0:4,function(k)100*wm(y==k,b$weight),numeric(1)),cumulative_pct=vapply(0:4,function(k)100*wm(y>=k,b$weight),numeric(1)))}))
write_out(breadth,'table2_breadth_distribution.csv')
preval <- do.call(rbind,lapply(levels(A$employment),function(g){b<-A[A$employment==g,,drop=FALSE];data.frame(employment=g,domain=domains,pct=vapply(domains,function(k)100*wm(b[[k]]>=3,b$weight),numeric(1)))}))
write_out(preval,'table2_frequent_prevalence.csv')
if (use_packages) {
  long <- tidyr::pivot_longer(A[,c('employment','weight',domains)],
                              cols=tidyr::all_of(domains), names_to='domain', values_to='frequency')
  check <- dplyr::summarise(dplyr::group_by(long, employment, domain),
                            pct=100*weighted.mean(frequency>=3, weight), .groups='drop')
  check <- merge(preval, as.data.frame(check), by=c('employment','domain'), suffixes=c('_base','_package'))
  stopifnot(nrow(check)==nrow(preval), max(abs(check$pct_base-check$pct_package))<1e-9)
  write_out(check,'audit_package_descriptives.csv')
}
ref <- preval$pct[preval$employment=='Full-time paid']
dec <- do.call(rbind,lapply(levels(A$employment)[-1],function(g){v<-preval$pct[preval$employment==g]-ref; total<-sum(v);data.frame(employment=g,domain=domains,gap_pp=v,contribution_domains=v/100,total_gap_domains=total/100,share_of_gap_pct=if(abs(total)>1e-8) 100*v/total else NA_real_)}))
write_out(dec,'table2_observed_decomposition.csv')
