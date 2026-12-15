for(i in seq_along(groups)) {
  g<-groups[i]; z<-profiles[profiles$sample=='matched' & profiles$employment==g,]
  tab<-data.frame(Domain=c(labels_domain,'Cash income'),check.names=FALSE)
  for(v in 0:4)tab[[c('Never','Once/twice','Several','Many','Always')[v+1]]]<-vapply(c(domains,'cash'),function(k)num(one(z[z$domain==k & z$frequency==v,])$pct),character(1))
  emit(paste0('Table_S1',letters[i]),paste0('Supplementary Table S1',letters[i],'. Response frequency profile: ',g),tab,paste0('Within-group weighted percentages; n = ',sum(A$employment==g),'. Percentages use nonmissing responses for each item. Rounding may affect totals.'))
}
rst<-readout('audit_employment_supported_target.csv'); del<-readout('audit_largest_district_deletion.csv')
s2<-do.call(rbind,lapply(groups[-1],function(g)do.call(rbind,lapply(domains,function(k)data.frame('Employment comparison'=g,Domain=unname(lab[k]),Primary=num(lookup(ct,g,k)$estimate),'Broader threshold'=num(lookup(sensitivity$contrasts,g,k)$estimate),'Restricted target'=num(lookup(rst,g,k)$estimate_pp),'Largest district omitted'=num(lookup(del,g,k)$estimate_pp),check.names=FALSE)))))
emit('Table_S2','Supplementary Table S2. Sensitivity of adjusted employment-related probability differences',s2,'Percentage points relative to full-time. Broader threshold = several times or more; restricted target uses province-residence cells with at least five respondents per employment group. District deletion retains full standardisation target.',1)
s2b<-wide(all_lab,groups,function(g,j)cell(lookup(absout,g,c(domains,abskey)[j]),if(j==5)3 else 2))
emit('Table_S2b','Supplementary Table S2b. Standardised probabilities and expected deprivation breadth with conditional 95% intervals',s2b,'Weighted common standardisation target (N = 1,079). These differ from observed group means. Expected breadth sums marginal probabilities; intervals use their joint covariance.')
dis<-readout('district_audit.csv'); infl<-readout('audit_district_score_concentration.csv'); srv<-readout('audit_service_supported_target.csv'); omni<-readout('primary_omnibus_heterogeneity.csv'); od<-readout('audit_largest_district_omnibus.csv')
water<-one(srv[srv$service=='piped',]); clinic<-one(srv[srv$service=='clinic',]);
ratio<-function(a,b)paste0(num(a,0),' / ',num(b,0)); share<-function(a,b)paste0(num(a,0),' / ',num(100*b))
sizes<-tapply(A$weight,A$district_id,sum);max_id<-names(sizes)[which.max(sizes)];stopifnot(length(max_id)==1)
labels<-c('Districts','Largest district respondent count','Largest district weight share (%)','Largest single district variance contribution, not-seeking water contrast (%)','Employment support, n / weighted share (%)','Rural with piped water (n/N)','Urban with piped water (n/N)','Piped-water restricted standardisation target, n / weighted share (%)','Clinic restricted standardisation target, n / weighted share (%)','Exploratory joint F(9, 73) / nominal p, full sample','Exploratory joint F(9, 72) / nominal p, largest district omitted')
s3a<-data.frame(Diagnostic=labels,Result=c(num(dis$districts,0),num(sum(as.character(A$district_id)==max_id),0),num(100*dis$max_weight_share),num(100*lookup(infl,groups[4],'water')$largest_variance_share),share(rst$target_n[1],rst$target_weight_share[1]),ratio(sum(A$piped==1 & A$residence=='2'),sum(A$residence=='2')),ratio(sum(A$piped==1 & A$residence=='1'),sum(A$residence=='1')),share(water$target_n,water$target_weight_share),share(clinic$target_n,clinic$target_weight_share),paste(num(omni$F,3),'/',num(omni$p_value,5)),paste(num(od$F,3),'/',num(od$p_value,4))),check.names=FALSE)
s3a <- rbind(s3a,data.frame(Diagnostic=c('District size: minimum / median / maximum','Districts containing full-time / part-time respondents','Districts containing seeking / not-seeking respondents','Largest-weight and largest not-seeking water-score district'),Result=c(paste(min(table(A$district_id)),median(table(A$district_id)),max(table(A$district_id)),sep=' / '),paste(sapply(groups[1:2],function(g)length(unique(A$district_id[A$employment==g]))),collapse=' / '),paste(sapply(groups[3:4],function(g)length(unique(A$district_id[A$employment==g]))),collapse=' / '),paste(max_id,lookup(infl,groups[4],'water')$largest_score_district,sep=' / '))))
if (file.exists(file.path(output_dir,'district_id_mapping.csv'))) {
  dm <- readout('district_id_mapping.csv')
  score_id <- as.character(lookup(infl,groups[4],'water')$largest_score_district)
  ids <- c(as.character(max_id),score_id)
  district_names <- dm$source_district[match(ids,as.character(dm$district_id))]
  if (!anyNA(district_names)) s3a$Result[nrow(s3a)] <- paste(unique(paste0(tools::toTitleCase(tolower(district_names)), ' (district ',ids,')')),collapse=' / ')
}
emit('Table_S3a','Supplementary Table S3a. Geographical support and influence diagnostics',s3a,'Districts are administrative identifiers, not verified sampling units. Joint tests compare three contrasts across four domains (nine restrictions). Variance contribution measures the squared-score concentration.')
s3b<-data.frame('Service / outcome'=c('Piped-water presence / water','Clinic presence / healthcare'),'Target n (present / absent)'=paste0(srv$target_n,' (',srv$target_present_n,' / ',srv$target_absent_n,')'),'Difference (pp)'=num(srv$estimate),'Conditional 95% interval'=ci(srv),check.names=FALSE)
emit('Table_S3b','Supplementary Table S3b. Contextual service comparisons in restricted geographical cells',s3b,'Positive differences indicate greater deprivation under service presence. These are adjusted associations, not service effects.')
direct<-readout('primary_direct_employment_comparisons.csv')
s4<-data.frame(Domain=all_lab,check.names=FALSE)
for(i in 3:4){s4[[c('Part-time minus seeking','Part-time minus not seeking')[i-2]]]<-vapply(seq_along(keys),function(j)cell(one(direct[direct$reference==groups[i] & direct$domain==keys[j],]),if(j==5)3 else 2),character(1))}
emit('Table_S4','Supplementary Table S4. Direct comparisons of part-time workers with respondents without paid work',s4,'Negative values indicate lower deprivation among part-time workers. Percentage points except breadth. Pointwise conditional intervals; exploratory; no multiplicity adjustment.')
ad<-readout('primary_adjusted_decomposition.csv')
s5<-wide(c(labels_domain,'Total'),groups[-1],function(g,j){z<-ad[ad$employment==g,];num(if(j==5)sum(z$share_of_gap_pct) else lookup(ad,g,domains[j])$share_of_gap_pct,1)})
emit('Table_S5','Supplementary Table S5. Composition of adjusted differences in deprivation breadth (%)',s5,'Each share equals its adjusted probability difference divided by the total breadth difference, multiplied by 100. Components may not sum exactly to 100.0% because of rounding. Accounting contributions, not intervention effects.')
s6<-wide(paste('At least',1:4,c('necessity','necessities','necessities','necessities')),groups,
  function(g,j)num(one(breadth[breadth$employment==g & breadth$domains==j,])$cumulative_pct),first='Measure')
emit('Table_S6','Supplementary Table S6. Percentage reporting frequent shortages in at least one, two, three or four necessities',s6,'Weighted percentages. Frequent = many times or always. Four necessities: food, clean water, medicines or treatment, cooking fuel.')
pair<-readout('primary_domain_contrast_differences.csv')
s7<-data.frame('Employment comparison'=short[match(pair$employment,groups)],'First domain'=unname(lab[pair$domain1]),'Second domain'=unname(lab[pair$domain2]),'Difference (pp)'=num(pair$estimate),'Conditional 95% interval'=ci(pair),check.names=FALSE)
emit('Table_S7','Supplementary Table S7. Pairwise differences between adjusted domain contrasts',s7,'First domain contrast minus second, each relative to full-time. The 18 pointwise comparisons are exploratory and not adjusted for multiplicity.',c(1,2))
wd<-rbind(readout('primary_weight_domain_contrasts.csv'),readout('sensitivity_weight_domain_contrasts.csv'))
s8<-do.call(rbind,lapply(c(3,2),function(th)do.call(rbind,lapply(seq_len(nrow(wb)),function(i){
 z<-wd[wd$threshold==th & wd$group==wb$group[i] & wd$reference==wb$reference[i],]; z<-z[match(domains,z$domain),];stopifnot(nrow(z)==4,all(is.finite(z$estimate)))
 a<-data.frame(Threshold=if(th==3)'Frequent' else 'Broader',Comparison=paste(wl(wb$group[i]),'minus',wl(wb$reference[i])),check.names=FALSE)
 for(k in seq_along(domains)) a[[labels_domain[k]]]<-cell(z[k,])
 a
}))))
emit('Table_S8','Supplementary Table S8. Domain contrasts and simultaneous intervals for all employment-group pairs',s8,'Percentage points. Positive values indicate greater deprivation in the first group. Bonferroni simultaneous conditional 95% intervals across 24 contrasts separately at each threshold; broader threshold = several times or more.',1)
s9 <- data.frame(`Minimum frequency`=c('Once/twice or more','Several times or more','Many times or always','Always')[joint$threshold],Comparison=joint$comparison, `By individual necessity`=order_label(joint$marginal,joint$comparison), `By joint profile`=order_label(joint$joint,joint$comparison), `Event range (pp)`=paste0('[',num(joint$min_pp),', ',num(joint$max_pp),']'), `Simultaneous envelope`=paste0('[',num(joint$min_lower),', ',num(joint$max_upper),']'),check.names=FALSE)
emit('Table_S9','Supplementary Table S9. Observed marginal and joint orderings with simultaneous uncertainty',s9,paste0('Second minus first; 166 upward-closed events per pair and cutoff. Bonferroni family across all 3,984 contrasts; 74 district identifiers, ratio-score covariance, t(73). Named groups have lower estimated deprivation; Mixed profiles means different domains or combinations favour different groups. Zero-score contrasts: ',sum(readout('joint_event_contrasts.csv')$se_pp<1e-12),'.'),1)
agec <- age_gender_sensitivity$contrasts
s10 <- wide(all_lab,groups[-1],function(g,j)cell(lookup(agec,g,keys[j]),if(j==5)3 else 2))
emit('Table_S10','Supplementary Table S10. Sensitivity to domain-specific age and gender terms',s10,'Reference: full-time paid workers. Percentage points except expected breadth (domains). Pointwise conditional district-cluster 95% intervals. The 78-parameter model allows age, squared age and gender to vary across domains; all other terms and the standardisation target are unchanged. Primary estimates appear in Table 5.')
# Additional review checks: reduced model and observed prevalence with district-score intervals.
s11 <- wide(all_lab,groups[-1],function(g,j)cell(lookup(reduced$contrasts,g,keys[j]),if(j==5)3 else 2))
rd <- readout('reduced_direct_employment_comparisons.csv')
r1 <- one(rd[rd$reference==groups[3] & rd$domain==keys[5],]); r2 <- one(rd[rd$reference==groups[4] & rd$domain==keys[5],])
emit('Table_S11','Supplementary Table S11. Reduced-model sensitivity of adjusted deprivation differences',s11,paste0('33 parameters; common education, residence and province associations. Pointwise conditional 95% intervals. Direct count contrasts: part-time minus seeking ',cell(r1,3),'; part-time minus not seeking ',cell(r2,3),'.'))
source('R/08_observed_intervals.R',local=TRUE)
if (exists('cc_table',inherits=FALSE)) {
  emit('Table_S13','Supplementary Table S13. Sensitivity of observed mean deprivation to missing service information',
       cc_table,'Counts (0-4). Conservative deterministic bounds based on excluded group weights and the known total weighted count, not confidence intervals or adjusted estimates.')
}
expected_tables <- if (exists('cc_table',inherits=FALSE)) 26L else 25L
stopifnot(length(index)==expected_tables)
if (use_packages) {
  stopifnot(length(word_tables)==expected_tables)
  section <- officer::prop_section(page_size=officer::page_size(orient='landscape'),
                                   page_margins=officer::page_mar(top=.65,bottom=.65,left=.65,right=.65))
  flextable::save_as_docx(values=word_tables, path=file.path(outdir,'All_tables.docx'), pr_section=section)
}

write.csv(do.call(rbind,index),file.path(outdir,'table_index.csv'),row.names=FALSE)
writeLines(c('<!doctype html><html lang="en"><head><meta charset="utf-8"><title>Material deprivation: reproducible tables</title><style>body{font:11pt Arial,sans-serif;max-width:1050px;margin:2rem auto;padding:0 1rem;color:#222}h1{font-size:18pt}h2{font-size:12pt;margin:1.4rem 0 .4rem}table{border-collapse:collapse;width:100%;font-size:9pt;border-top:1.4px solid #333;border-bottom:1.4px solid #333}th{border-bottom:1px solid #333;text-align:left;padding:6px}td{padding:4px 6px;text-align:right;vertical-align:top}td.label{text-align:left}p.note{font-size:9pt;margin-top:.4rem}section{break-inside:avoid;margin-bottom:1.2rem}@media print{body{margin:0;padding:0}}</style></head><body><h1>Statistical tables</h1>',parts,'</body></html>'),file.path(outdir,'All_tables.html'),useBytes=TRUE)
stopifnot(all(abs(tapply(ad$share_of_gap_pct,ad$employment,sum)-100)<1e-8),
          all(abs(tapply(dec$share_of_gap_pct,dec$employment,sum)-100)<1e-8),
          all(is.finite(ct$lower)),all(is.finite(ct$upper)))
writeLines(paste(expected_tables,'tables'),file.path(output_dir, 'table_export_status.txt'))
