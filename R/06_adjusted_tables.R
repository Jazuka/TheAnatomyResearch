ad3 <- readout('primary_adjusted_decomposition.csv')
t3 <- wide(c(labels_domain,'Total difference in number of necessities'),groups[-1],function(g,j) {
  o <- dec[dec$employment==g,]; a <- ad3[ad3$employment==g,]
  if (j==5) return(paste0('O: ',num(o$total_gap_domains[1],3),'\nA: ',num(a$total_gap_domains[1],3)))
  o <- one(o[o$domain==domains[j],]); a <- one(a[a$domain==domains[j],])
  paste0('O: ',num(o$gap_pp),' (',num(o$share_of_gap_pct,1),'%)\nA: ',num(100*a$contribution_domains),' (',num(a$share_of_gap_pct,1),'%)')
})
emit('Table_3','Table 3. Observed and adjusted components of deprivation breadth differences',t3,'Reference: full-time. O = observed; A = adjusted. Domain differences are percentage points; shares in parentheses. Final row is count difference. Shares are arithmetic contributions to the corresponding unrounded total.')
absout<-readout('primary_standardised_probabilities_and_breadth.csv')
abskey<-unique(absout$domain[!absout$domain %in% domains]);stopifnot(length(abskey)==1)
t4<-wide(c(labels_domain,'Expected number of frequently lacking necessities'),groups,function(g,j)num(lookup(absout,g,c(domains,abskey)[j])$estimate,if(j==5)3 else 2))
emit('Table_4','Table 4. Standardised probabilities of frequent deprivation by employment status',t4,'Percentages except expected breadth. Standardised to the weighted distribution of all 1,079 respondents.')
ct<-primary$contrasts
t5<-wide(c(labels_domain,"Expected difference in number of necessities"),groups[-1],function(g,j)cell(lookup(ct,g,keys[j]),if(j==5)3 else 2))
wd5 <- readout('primary_weight_domain_contrasts.csv')
for (i in 2:4) {
 g <- groups[i]; j <- i-1L; z <- one(wd5[wd5$group==g & wd5$reference==groups[1] & wd5$domain=='water',])
 t5[2,i] <- paste0(t5[2,i],'\nS: ',ci(z))
 q <- qt(1-.05/6,length(unique(A$district_id))-1); z <- lookup(ct,g,keys[5]); z$lower <- z$estimate-q*z$se; z$upper <- z$estimate+q*z$se
 t5[5,i] <- paste0(t5[5,i],'\nS: ',ci(z,3))
}
intervalnote<-'Reference: full-time paid workers. Percentage points except expected breadth (domains). First intervals: pointwise conditional district-cluster 95%. S: Bonferroni simultaneous intervals for water (24 domain contrasts) and expected breadth (three contrasts). Not survey-design-based.'
emit('Table_5','Table 5. Adjusted employment-related differences and conditional 95% intervals',t5,intervalnote)
wb<-readout('primary_weight_robustness.csv')
wl<-function(g) short[match(g,groups)]
range2<-function(l,u) paste0('[',num(l),', ',num(u),']')
t6<-data.frame(Comparison=paste(wl(wb$group),'minus',wl(wb$reference)), 'Observed weight range'=range2(wb$observed_min,wb$observed_max), 'Adjusted, equal weights'=num(wb$equal_weight), 'Adjusted weight range'=range2(wb$adjusted_min,wb$adjusted_max), 'Simultaneous 95% confidence envelope'=range2(wb$simultaneous_lower,wb$simultaneous_upper),check.names=FALSE)
wd6 <- readout('primary_weight_domain_contrasts.csv')
class6 <- vapply(seq_len(nrow(wb)),function(i){
 z<-wd6[wd6$group==wb$group[i] & wd6$reference==wb$reference[i],]; stopifnot(nrow(z)==4)
 if(min(z$estimate)>0 || max(z$estimate)<0) 'Weight-independent' else if(min(z$estimate)<0 && max(z$estimate)>0) 'Weight-dependent' else 'Weak or tied'
},character(1))
t6[['Point-estimate ranking']] <- class6
emit('Table_6','Table 6. Robustness of employment-group deprivation comparisons to domain weights',t6,'Percentage points on the 0-100 weighted deprivation scale. Positive values indicate greater deprivation in the first group. Ranges are exact extrema over all common nonnegative weights summing to one. The envelope uses simultaneous Bonferroni district-cluster intervals for 24 adjusted contrasts at the primary threshold. Weight-independent denotes common strict sign; weight-dependent denotes opposite signs (crossing). Simultaneous inference is assessed from the domain intervals in Table S8; population ranking is not established for any pair.')
