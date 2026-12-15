# OPTIONAL: run only with a provider-confirmed respondent-to-PSU crosswalk.
# With-replacement first-stage Taylor approximation; fixed standardisation target.
# Not a reconstruction of any finite-population correction or lower-stage design.
verified_design_check <- function(A,b,X,beta,w,pr,tag) {
  path <- 'data/raw/verified_design_crosswalk.csv'
  if (!file.exists(path)) {
    writeLines("Not run: provider-confirmed original PSU/stratum crosswalk unavailable.", file.path(output_dir,"verified_design_status.txt"))
    return(invisible(NULL))
  }
  stopifnot(file.exists('data/raw/verified_design_provenance.txt'))
  raw <- c('data/raw/R10.sav','data/raw/R10.csv')
  raw <- raw[file.exists(raw)]
  stopifnot(length(raw)>0)
  src <- read.csv('config/sources.csv',stringsAsFactors=FALSE)
  orig <- reconstruct_sample(raw[1],src$landing[src$round==10],return_core=TRUE)$original_design
  map <- read.csv(path,colClasses='character',check.names=FALSE)
  stopifnot(all(c('respondent','psu','stratum') %in% names(map)),nrow(map)==nrow(orig),
            !anyNA(map[,c('respondent','psu','stratum')]),!anyDuplicated(map$respondent),
            !anyDuplicated(orig$respondent),all(nzchar(map$psu)),all(nzchar(map$stratum)))
  ix <- match(orig$respondent,map$respondent); stopifnot(!anyNA(ix))
  orig$psu <- map$psu[ix]; orig$stratum <- map$stratum[ix]
  geo <- interaction(orig$region,orig$residence,drop=TRUE)
  stopifnot(!anyNA(geo),all(tapply(as.character(geo),orig$stratum,function(x) length(unique(x)))==1),
            all(tapply(orig$stratum,geo,function(x) length(unique(x)))==1))
  key <- interaction(orig$stratum,orig$psu,drop=TRUE)
  strata <- unique(data.frame(key=as.character(key),stratum=orig$stratum))
  stopifnot(!anyDuplicated(strata$key),sum(orig$retained)==nrow(A),all(table(strata$stratum)>=2))
  # The reconstructed analytical order has already passed the archived sample hash.
  p <- plogis(drop(X%*%beta)); score <- X*as.numeric(w*(b$y-p))
  S <- rowsum(score,rep(as.character(key[orig$retained]),each=4),reorder=FALSE)
  full <- matrix(0,nrow(strata),ncol(X)); full[match(rownames(S),strata$key),] <- S
  meat <- matrix(0,ncol(X),ncol(X))
  for(h in unique(strata$stratum)) {
    Sh <- full[strata$stratum==h,,drop=FALSE]; nh <- nrow(Sh)
    centered <- sweep(Sh,2,colMeans(Sh)); meat <- meat+nh/(nh-1)*crossprod(centered)
  }
  H <- crossprod(X,X*as.numeric(w*p*(1-p))); inv <- solve(H)
  V <- inv%*%meat%*%inv; df <- nrow(strata)-length(unique(strata$stratum))
  rows <- list()
  for(g in levels(A$employment)[-1]) {
    ds <- lapply(domains,function(k) {a<-pr[[paste(g,k,sep=':')]]; r<-pr[[paste(levels(A$employment)[1],k,sep=':')]]; list(p=a$p-r$p,g=a$g-r$g)})
    ds[[length(ds)+1]] <- list(p=sum(vapply(ds,function(x)x$p,numeric(1))),g=Reduce('+',lapply(ds,function(x)x$g)))
    for(j in seq_along(ds)) {a<-ds[[j]]; sc<-if(j<=length(domains))100 else 1; se<-sqrt(max(0,drop(crossprod(a$g,V%*%a$g)))); rows[[length(rows)+1]]<-data.frame(employment=g,domain=c(domains,'Expected breadth')[j],estimate=sc*a$p,se=sc*se,lower=sc*(a$p-qt(.975,df)*se),upper=sc*(a$p+qt(.975,df)*se),df=df,psus=nrow(strata),strata=length(unique(strata$stratum)))}
  }
  write_out(do.call(rbind,rows),paste0(tag,'_verified_psu_taylor_sensitivity.csv'))
  writeLines("Completed: first-stage with-replacement Taylor approximation, fixed standardisation target.", file.path(output_dir,"verified_design_status.txt"))
  invisible(NULL)
}
