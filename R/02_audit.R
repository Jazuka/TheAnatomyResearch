map <- read.csv('config/variable_map.csv',stringsAsFactors=FALSE,na.strings='')
read_raw <- function(p) {
  if(grepl('\\.sav$',p,ignore.case=TRUE)) {
    if(!requireNamespace('haven',quietly=TRUE)) stop('Install haven with install.packages("haven") to read SAV files.')
    d <- as.data.frame(haven::read_sav(p,user_na=FALSE))
  } else d <- read.csv(p,check.names=FALSE,stringsAsFactors=FALSE)
  names(d) <- toupper(trimws(names(d)))
  if(anyDuplicated(names(d))) stop('Duplicate variable names')
  d
}
labels_of <- function(d) vapply(d,function(x) {z<-attr(x,'label'); if(is.null(z)) '' else as.character(z)[1]},character(1))
resolve <- function(d,field,pattern=NULL) {
  if(!is.na(field) && nzchar(field) && toupper(field)%in%names(d)) return(toupper(field))
  if(!is.null(pattern)) {v <- names(d)[grepl(pattern,labels_of(d),ignore.case=TRUE)]; if(length(v)==1L) return(v)}
  NA_character_
}
num <- function(x) if(is.numeric(x)) as.numeric(x) else suppressWarnings(as.numeric(as.character(x)))
recode <- function(x,valid) {z<-num(x); z[!z%in%valid]<-NA_real_; z}
patterns <- c(employment='employment status',sex="gender of respondent|respondent.s gender|sex of respondent|respondent.s sex",education='education of respondent|respondent.s education|highest level of education')
harmonised <- list(); audit <- list(); resolved_all <- list()
for(i in seq_len(nrow(acquisition))) {
  a <- acquisition[i,]; r<-a$round
  result <- tryCatch({
    if(is.na(a$file)) stop('Data not acquired')
    d <- read_raw(a$file); m <- map[map$round==r,]; labs<-labels_of(d)
    vlabels <- vapply(d,function(x) {z<-attr(x,'labels'); if(is.null(z)) '' else paste(paste(names(z),z,sep='='),collapse=' | ')},character(1))
    write.csv(data.frame(variable=names(d),label=labs,value_labels=vlabels,nonmissing=vapply(d,function(x) sum(!is.na(x)),integer(1))),sprintf(file.path(output_dir, 'R%d_inventory.csv'),r),row.names=FALSE)
    fields <- setdiff(names(m),'round')
    resolved <- setNames(vapply(fields,function(f) resolve(d,m[[f]],if(f%in%names(patterns)) patterns[[f]] else NULL),character(1)),fields)
    resolved_all[[as.character(r)]] <- data.frame(round=r,concept=fields,variable=unname(resolved),label=unname(labs[resolved]))
    core <- c('food','water','medical','fuel','cash','employment','age','sex','education','residence','region','weight')
    if(anyNA(resolved[core])) stop(paste('Unresolved core fields:',paste(core[is.na(resolved[core])],collapse=', ')))
    get <- function(k) d[[resolved[[k]]]]
    z <- data.frame(round=r,year=a$year,age=recode(get('age'),18:110),sex=recode(get('sex'),1:2),education=recode(get('education'),0:9),residence=recode(get('residence'),1:2),region=as.character(get('region')),employment=recode(get('employment'),0:3),weight=num(get('weight')))
    for(k in c('food','water','medical','fuel','cash')) z[[k]]<-recode(get(k),0:4)
    z$weight[!is.finite(z$weight)|z$weight<=0]<-NA_real_
    if(r==10) {
      expected<-list(employment=c(382,445,222,151),food=c(435,191,283,218,73),water=c(473,136,260,233,98),medical=c(340,130,274,326,125),fuel=c(568,192,260,154,26),cash=c(96,85,306,428,285))
      checks<-do.call(rbind,lapply(names(expected),function(k) {e<-expected[[k]]; got<-vapply(seq_along(e)-1L,function(v) nrow(z)*sum(z$weight[!is.na(z[[k]]) & z[[k]]==v],na.rm=TRUE)/sum(z$weight,na.rm=TRUE),numeric(1)); data.frame(variable=k,code=seq_along(e)-1L,expected=e,weighted_count=got,match=round(got)==e)}))
      write.csv(checks,file.path(output_dir, 'R10_codebook_checks.csv'),row.names=FALSE)
      if(nrow(z)!=1200 || !all(checks$match)) stop('Round 10 household-weighted counts do not reconcile; review before analysis')
    }
    if(r==10) {
      required <- c('EA_SVC_B','EA_FAC_D')
      if(!all(required %in% names(d))) stop('Required service fields unavailable')
      z$piped <- recode(d[['EA_SVC_B']],0:1)
      z$clinic <- recode(d[['EA_FAC_D']],0:1)
      z$district <- if('LOCATION.LEVEL.1'%in%names(d)) trimws(as.character(d[['LOCATION.LEVEL.1']])) else NA_character_
      z$district[z$district %in% c('', '-1','98','99','9998','9999')] <- NA_character_
      for(k in required) {
        write.csv(as.data.frame(table(code=num(d[[k]]),useNA='always')),sprintf(file.path(output_dir, 'R10_%s_codes.csv'),k),row.names=FALSE)
      }
    }
    z$weight_ea <- if('WITHINWT_EA'%in%names(d)) num(d[['WITHINWT_EA']]) else NA_real_
    z$psu <- if(!is.na(resolved['psu'])) as.character(get('psu')) else NA_character_
    z$stratum <- if(!is.na(resolved['stratum'])) as.character(get('stratum')) else NA_character_
    z$region[is.na(z$region)|z$region%in%c('','-1','98','99','9998','9999')]<-NA_character_
    z$eligible <- z$age>=18 & z$age<=64
    z$eligible[is.na(z$eligible)]<-FALSE
    z$count_many <- rowSums(z[,c('food','water','medical','fuel')]>=3)
    z$count_several <- rowSums(z[,c('food','water','medical','fuel')]>=2)
    z$count_many_5 <- rowSums(z[,c('food','water','medical','fuel','cash')]>=3)
    z$complete <- complete.cases(z[,setdiff(core,'cash')])
    harmonised[[as.character(r)]] <- z
    data.frame(round=r,raw_n=nrow(z),eligible_n=sum(z$eligible),complete_n=sum(z$eligible & z$complete),weight_missing=sum(is.na(z$weight)),psu_available=any(!is.na(z$psu)),stratum_available=any(!is.na(z$stratum)),status='Core codes resolved; household-adjusted weights; inference requires design verification')
  },error=function(e) data.frame(round=r,raw_n=NA_integer_,eligible_n=NA_integer_,complete_n=NA_integer_,weight_missing=NA_integer_,psu_available=FALSE,stratum_available=FALSE,status=conditionMessage(e)))
  audit[[as.character(r)]]<-result
}
round_audit<-do.call(rbind,audit); write.csv(round_audit,file.path(output_dir, 'round_audit.csv'),row.names=FALSE)
if(length(resolved_all)) write.csv(do.call(rbind,resolved_all),file.path(output_dir, 'resolved_fields.csv'),row.names=FALSE)
writeLines(c('Primary: 2024, household-adjusted weights, four binary outcomes.', 'Province/residence stratification documented; original PSU identifiers not established in the public release. District covariance is not original design-based inference.', 'Historical rounds are descriptive context only.'),file.path(output_dir, 'model_readiness.txt'))
