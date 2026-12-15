stopifnot(nrow(A)==1079L, !anyDuplicated(A$id), all(A$age>=18 & A$age<=64),
          all(is.finite(A$weight)&A$weight>0),all(A$piped%in%0:1),all(A$clinic%in%0:1))
domains <- c('food','water','medical','fuel')
stopifnot(all(as.matrix(A[,domains])%in%0:4))
labels_domain <- c('Food','Water','Healthcare','Cooking fuel')
A$employment <- factor(A$employment,levels=c('Full-time paid','Part-time paid','No paid job, seeking','No paid job, not seeking'))
A$education_group <- factor(A$education_group,levels=c('None or informal','Primary','Secondary','Post-secondary'))
A$region <- factor(A$region); A$sex <- factor(A$sex); A$residence <- factor(A$residence)
A$age_c <- (A$age-40)/10
stopifnot(!anyNA(A[,c('employment','education_group','region','sex','residence','district_id')]))
write_out <- function(d,f) write.csv(d,file.path(output_dir,f),row.names=FALSE,na='')
wm <- function(x,w) weighted.mean(x,w,na.rm=TRUE)
write_out(data.frame(stage='Analytical sample',n=nrow(A)), 'sample_flow.csv')
writeLines('Afrobarometer Zimbabwe Round 10: analytical sample.', file.path(output_dir, 'source_route.txt'))
dsize <- table(A$district_id); dprov <- tapply(as.character(A$region),A$district_id,function(x)length(unique(x)))
write_out(data.frame(n=nrow(A),missing=sum(is.na(A$district_id)),districts=length(dsize),min_size=min(dsize),max_size=max(dsize),max_weight_share=max(tapply(A$weight,A$district_id,sum))/sum(A$weight),within_province=all(dprov==1),note='Administrative district; not a verified survey PSU.'),'district_audit.csv')
support <- list()
for(k in c('piped','clinic')) for(g in levels(A$employment)) for(r in levels(A$residence)) for(v in 0:1) {
 d <- A[A$employment==g & A$residence==r & A[[k]]==v,,drop=FALSE]
 y <- d[[if(k=='piped') 'water' else 'medical']]>=3
 support[[length(support)+1L]] <- data.frame(service=k,employment=g,residence=r,available=v,n=nrow(d),events=sum(y),nonevents=sum(!y),weighted_n=sum(d$weight),sparse=nrow(d)<10 || sum(y)<3 || sum(!y)<3)
}
write_out(do.call(rbind,support),'service_support.csv')
emp_support <- as.data.frame(with(A,table(employment,region,residence))); names(emp_support)[4]<-'n'
write_out(emp_support,'employment_geographic_support.csv')
if(any(vapply(c('piped','clinic'),function(k) length(unique(A[[k]]))<2,logical(1)))) stop('A service indicator has no variation.')

# Geographical coverage: analytical counts and, when raw data are available, selection stages.
province_names <- c("Harare","Bulawayo","Midlands","Masvingo","Mashonaland East","Mashonaland West","Mashonaland Central","Matabeleland South","Matabeleland North","Manicaland")
province_codes <- as.character(860:869)
geo <- table(factor(A$region, levels=province_codes), factor(A$residence, levels=c("1","2")))
geo_out <- data.frame(Province=province_names, Urban=as.integer(geo[,1]), Rural=as.integer(geo[,2]), Total=as.integer(rowSums(geo)), District_identifiers=vapply(province_codes,function(p) length(unique(A$district_id[as.character(A$region)==p])),integer(1)))
geo_out$Sample_pct <- 100*geo_out$Total/nrow(A)
stopifnot(sum(geo_out$Total)==1079L, all(geo_out$Total>0), sum(geo_out$District_identifiers)==74L)
write_out(geo_out,"geography_analytical.csv")
