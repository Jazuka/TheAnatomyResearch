stopifnot(age_gender_sensitivity$diagnostics$parameters==78L,
          age_gender_sensitivity$diagnostics$rank==78L,
          age_gender_sensitivity$diagnostics$converged)
cc <- merge(primary$contrasts[,c('employment','domain','estimate')],age_gender_sensitivity$contrasts[,c('employment','domain','estimate')],by=c('employment','domain'),suffixes=c('_primary','_age_gender'))
cc$change <- cc$estimate_age_gender-cc$estimate_primary
write_out(cc,'age_gender_contrast_changes.csv')
ord <- function(lo,hi) ifelse(lo>0 | hi<0,'Uniform',ifelse(lo<0 & hi>0,'Crossing','Weak or tied'))
wb0 <- read.csv(file.path(output_dir, 'primary_weight_robustness.csv')); wb1 <- read.csv(file.path(output_dir, 'age_gender_weight_robustness.csv'))
stopifnot(identical(wb0[,c('group','reference')],wb1[,c('group','reference')]))
wc <- data.frame(group=wb0$group,reference=wb0$reference,primary=ord(wb0$adjusted_min,wb0$adjusted_max),expanded=ord(wb1$adjusted_min,wb1$adjusted_max),expanded_min=wb1$adjusted_min,expanded_max=wb1$adjusted_max)
write_out(wc,'age_gender_weight_classification.csv')
