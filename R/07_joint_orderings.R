local({
 D <- read.csv('data/analysis_data_2024.csv',stringsAsFactors=FALSE)
 dom <- c('food','water','medical','fuel'); g <- c('Full-time paid','Part-time paid','No paid job, seeking','No paid job, not seeking'); short <- c('Full-time','Part-time','Seeking','Not seeking')
 stopifnot(nrow(D)==1079,all(as.matrix(D[dom]) %in% 0:4),all(D$weight>0))
 P <- as.matrix(expand.grid(fuel=0:1,medical=0:1,water=0:1,food=0:1)[dom]); stopifnot(all(drop(P %*% c(8,4,2,1))==0:15))
 U <- sapply(0:15,function(j) bitwAnd(1:65534,bitwShiftL(1L,j))!=0)
 edges <- which(outer(0:15,0:15,Vectorize(function(a,b) a!=b && bitwAnd(a,b)==a)),arr.ind=TRUE)
 keep <- rep(TRUE,nrow(U)); for(i in seq_len(nrow(edges))) keep <- keep & (!U[,edges[i,1]] | U[,edges[i,2]])
 U <- U[keep,,drop=FALSE]; stopifnot(nrow(U)==166)
 K <- length(unique(D$district_id)); stopifnot(K==74)
 M <- 4*choose(4,2)*nrow(U); crit <- qt(1-.05/(2*M),K-1); pc <- qt(.975,K-1)
 pair <- combn(1:4,2); summary <- list(); detail <- list(); profiles <- list(); all4 <- list()
 ord <- function(v,tol=1e-12) if(max(abs(v))<=tol) 'Equal' else if(min(v)>=-tol) 'First' else if(max(v)<=tol) 'Second' else 'Incomparable'
 for(th in 1:4){
  B <- 1L*(as.matrix(D[dom])>=th); state <- drop(B %*% c(8,4,2,1))
  if (use_duckdb) {
    q <- joint_rows[joint_rows$threshold == th, ]
    stopifnot(identical(as.character(q$id), as.character(D$id)),
              identical(as.integer(q$state), as.integer(state)))
    state <- as.integer(q$state)
  }
  Y <- t(U[,state+1,drop=FALSE])*1
  mu <- matrix(NA_real_,4,nrow(U)); margin <- matrix(NA_real_,4,4); scores <- vector('list',4)
  for(i in 1:4){
   w <- D$weight*(D$employment==g[i]); w <- w/sum(w)
   mu[i,] <- drop(crossprod(w,Y)); margin[i,] <- drop(crossprod(w,B))
   scores[[i]] <- rowsum(sweep(sweep(Y,2,mu[i,],'-'),1,w,'*'),D$district_id,reorder=TRUE)
   pr <- sapply(0:15,function(s)sum(w[state==s])); stopifnot(abs(sum(pr)-1)<1e-12)
   profiles[[length(profiles)+1L]] <- data.frame(threshold=th,group=short[i],profile=apply(P,1,paste0,collapse=''),probability=pr)
  }
  for(i in seq_len(ncol(pair))){
   a <- pair[1,i]; b <- pair[2,i]; cmp <- paste(short[a],short[b],sep=' / '); v <- 100*(mu[b,]-mu[a,]); m <- 100*(margin[b,]-margin[a,]); se <- 100*sqrt(K/(K-1)*colSums((scores[[b]]-scores[[a]])^2))
   lo <- pmax(-100,v-crit*se); hi <- pmin(100,v+crit*se); lo[se<1e-12] <- -100; hi[se<1e-12] <- 100
   inf <- if(min(lo)>0)'First' else if(max(hi)<0)'Second' else if(max(lo)>0 && min(hi)<0)'Crossing' else 'Unresolved'
   summary[[length(summary)+1L]] <- data.frame(threshold=th,comparison=cmp,marginal=ord(m),joint=ord(v),min_pp=min(v),max_pp=max(v),min_lower=min(lo),max_upper=max(hi),inference=inf)
   detail[[length(detail)+1L]] <- data.frame(threshold=th,comparison=cmp,event_id=seq_len(nrow(U)),gap_pp=v,se_pp=se,lower=lo,upper=hi)
   j <- which(rowSums(U)==1); stopifnot(length(j)==1)
   all4[[length(all4)+1L]] <- data.frame(threshold=th,comparison=cmp,gap=v[j],lower=if(se[j]<1e-12)-100 else max(-100,v[j]-pc*se[j]),upper=if(se[j]<1e-12)100 else min(100,v[j]+pc*se[j]))
  }
 }
 s <- do.call(rbind,summary); stopifnot(nrow(s)==24,nrow(do.call(rbind,detail))==3984)
 write.csv(s,file.path(output_dir, 'joint_ordering_summary.csv'),row.names=FALSE); write.csv(do.call(rbind,detail),file.path(output_dir, 'joint_event_contrasts.csv'),row.names=FALSE)
 write.csv(do.call(rbind,profiles),file.path(output_dir, 'joint_profile_probabilities.csv'),row.names=FALSE); write.csv(do.call(rbind,all4),file.path(output_dir, 'joint_all_four_contrasts.csv'),row.names=FALSE)
 event_def <- as.data.frame(U*1); names(event_def) <- paste0('profile_',apply(P,1,paste0,collapse='')); write.csv(data.frame(event_id=seq_len(nrow(U)),event_def,check.names=FALSE),file.path(output_dir, 'joint_event_definitions.csv'),row.names=FALSE)
 writeLines(sprintf('74 districts; %d contrasts; simultaneous t critical %.12f; %d zero-score contrasts receive uninformative bounds.',M,crit,sum(do.call(rbind,detail)$se_pp<1e-12)),file.path(output_dir, 'joint_inference.txt'))
})
