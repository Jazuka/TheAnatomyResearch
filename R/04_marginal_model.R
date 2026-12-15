make_long <- function(d,threshold=3L) {
 b <- d[rep(seq_len(nrow(d)),each=4),,drop=FALSE]
 b$domain <- factor(rep(domains,nrow(d)),levels=domains)
 b$y <- as.integer(c(t(as.matrix(d[,domains])>=threshold)))
 if (use_duckdb) {
   stopifnot(identical(as.character(b$id), as.character(model_rows$id)),
             identical(as.character(b$domain), as.character(model_rows$domain)),
             identical(b$y, as.integer(model_rows$frequency >= threshold)))
   b$y <- as.integer(model_rows$frequency >= threshold)
 } else if (use_packages) {
   long <- tidyr::pivot_longer(d[,domains,drop=FALSE], cols=tidyr::all_of(domains),
                               names_to='domain', values_to='frequency')
   stopifnot(identical(as.character(b$domain), long$domain),
             identical(b$y, as.integer(long$frequency>=threshold)))
   b$y <- as.integer(long$frequency>=threshold)
 }
 b$water_service <- as.integer(b$domain=='water')*b$piped
 b$health_service <- as.integer(b$domain=='medical')*b$clinic
 b
}
A$edu3 <- factor(ifelse(as.character(A$education_group)%in%c('None or informal','Primary'),'Primary or less',as.character(A$education_group)),levels=c('Primary or less','Secondary','Post-secondary'))
summarise_model <- function(threshold, tag, model_form, b, X, fit) {
 form <- model_form
 w <- b$weight / mean(b$weight)
 stopifnot(nrow(X)==4*nrow(A),all(rowSums(is.na(X))==0))
 if(qr(X)$rank<ncol(X)) stop(paste(tag,'design matrix is rank deficient.'))
 beta <- fit$coefficients; p <- plogis(drop(X%*%beta))
 if(!fit$converged || any(!is.finite(beta)) || any(!is.finite(p))) stop(paste(tag,'model did not converge.'))
 if(any(abs(beta)>20) || any(p<1e-8 | p>1-1e-8)) stop(paste(tag,'possible separation or numerical instability.'))
 grad <- drop(crossprod(X,w*(b$y-p)))
 V <- NULL; df <- NA_real_; inference <- 'Point estimates only'
 if(DISTRICT_MODEL_INFERENCE) {
   cc <- b$district_id; G <- length(unique(cc[!is.na(cc)]))
   share <- if(anyNA(cc)) 1 else max(tapply(A$weight,A$district_id,sum))/sum(A$weight)
   if(anyNA(cc) || G<30 || share>0.15 || nrow(A)<=ncol(X)) {
      inference <- 'District covariance unavailable: cluster support or sample size'
   } else {
     score <- X*as.numeric(w*(b$y-p))
     S <- rowsum(score,cc,reorder=FALSE)
     H <- crossprod(X,X*as.numeric(w*p*(1-p)))
     inv <- tryCatch(solve(H),error=function(e)NULL)
     if(!is.null(inv) && rcond(H)>1e-10) {
       V <- (G/(G-1))*((nrow(A)-1)/(nrow(A)-ncol(X)))*inv%*%crossprod(S)%*%inv
       df <- G-1
       inference <- 'District-cluster CR1; fixed standardisation population'
     } else inference <- 'District covariance unavailable: ill-conditioned information matrix'
   }
 }
 calc <- function(est,g,scale=100) {
   se <- if(is.null(V)) NA_real_ else sqrt(max(0,drop(t(g)%*%V%*%g)))
   q <- if(is.na(df)) NA_real_ else qt(.975,df)
   c(estimate=scale*est,se=scale*se,lower=scale*(est-q*se),upper=scale*(est+q*se))
 }
 pred <- function(d,domain,coef=beta) {
   d$domain <- factor(domain,levels=domains)
   d$water_service <- as.integer(domain=='water')*d$piped
   d$health_service <- as.integer(domain=='medical')*d$clinic
   M <- model.matrix(form,d)
   if(!identical(colnames(M),colnames(X))) stop('Prediction model matrix mismatch')
   v <- plogis(drop(M%*%coef)); ww<-d$weight/sum(d$weight)
   list(p=sum(ww*v),g=colSums(M*as.numeric(ww*v*(1-v))))
 }
 pr <- list(); pt <- list(); ct <- list(); dd <- list(); sd <- list(); pair <- list()
 for(g in levels(A$employment)) for(k in domains) {
   d<-A; d$employment<-factor(g,levels=levels(A$employment)); a<-pred(d,k)
   pr[[paste(g,k,sep=':')]]<-a
   z<-calc(a$p,a$g); pt[[length(pt)+1L]]<-data.frame(employment=g,domain=k,t(z),check.names=FALSE)
 }
 absout <- list()
 for(g in levels(A$employment)) {
   ds <- lapply(domains,function(k) pr[[paste(g,k,sep=':')]])
   for(i in seq_along(domains)) {
     z <- calc(ds[[i]]$p,ds[[i]]$g)
     absout[[length(absout)+1L]] <- data.frame(employment=g,domain=domains[i],t(z),check.names=FALSE)
   }
   z <- calc(sum(vapply(ds,function(a)a$p,numeric(1))),Reduce('+',lapply(ds,function(a)a$g)),scale=1)
   absout[[length(absout)+1L]] <- data.frame(employment=g,domain='Expected breadth',t(z),check.names=FALSE)
 }
 write_out(do.call(rbind,absout),paste0(tag,'_standardised_probabilities_and_breadth.csv'))
 for(g in levels(A$employment)[-1]) {
   dif<-lapply(domains,function(k){a<-pr[[paste(g,k,sep=':')]]; r<-pr[[paste('Full-time paid',k,sep=':')]];list(p=a$p-r$p,g=a$g-r$g)})
   names(dif)<-domains; tot<-sum(vapply(dif,function(z)z$p,numeric(1))); tg<-Reduce('+',lapply(dif,function(z)z$g))
   for(k in domains) {
     a<-dif[[k]]; z<-calc(a$p,a$g)
     ct[[length(ct)+1L]]<-data.frame(employment=g,reference='Full-time paid',domain=k,t(z),check.names=FALSE)
     dd[[length(dd)+1L]]<-data.frame(employment=g,domain=k,contribution_domains=a$p,total_gap_domains=tot,share_of_gap_pct=if(abs(tot)>1e-8)100*a$p/tot else NA_real_)
   }
   z<-calc(tot,tg,scale=1)
   ct[[length(ct)+1L]]<-data.frame(employment=g,reference='Full-time paid',domain='Expected breadth (domains, not pp)',t(z),check.names=FALSE)
   for(k in combn(domains,2,simplify=FALSE)) {
     a<-dif[[k[1]]]; r<-dif[[k[2]]]; z<-calc(a$p-r$p,a$g-r$g)
     pair[[length(pair)+1L]]<-data.frame(employment=g,domain1=k[1],domain2=k[2],t(z),check.names=FALSE)
   }
 }
 direct <- list()
 for(ref in levels(A$employment)[3:4]) {
   ds <- lapply(domains,function(k) {
     a<-pr[[paste('Part-time paid',k,sep=':')]]; r<-pr[[paste(ref,k,sep=':')]]
     list(p=a$p-r$p,g=a$g-r$g)
   })
   for(i in seq_along(domains)) {
     z<-calc(ds[[i]]$p,ds[[i]]$g)
     direct[[length(direct)+1L]]<-data.frame(employment='Part-time paid',reference=ref,domain=domains[i],t(z),check.names=FALSE)
   }
   z<-calc(sum(vapply(ds,function(a)a$p,numeric(1))),Reduce('+',lapply(ds,function(a)a$g)),scale=1)
   direct[[length(direct)+1L]]<-data.frame(employment='Part-time paid',reference=ref,domain='Expected breadth (domains, not pp)',t(z),check.names=FALSE)
 }
 write_out(do.call(rbind,direct),paste0(tag,'_direct_employment_comparisons.csv'))
 qq <- numeric(); JJ <- matrix(numeric(),nrow=0,ncol=length(beta))
 for(g in levels(A$employment)[-1]) {
   ds <- lapply(domains,function(k) {u<-pr[[paste(g,k,sep=':')]];v<-pr[[paste('Full-time paid',k,sep=':')]];list(p=u$p-v$p,g=u$g-v$g)})
   for(k in 1:3) {qq<-c(qq,ds[[k]]$p-ds[[4]]$p); JJ<-rbind(JJ,ds[[k]]$g-ds[[4]]$g)}
 }
 ff <- pv <- NA_real_; qrank <- NA_integer_
 if(!is.null(V)) {
   C <- JJ%*%V%*%t(JJ); qrank<-qr(C)$rank
   if(qrank==length(qq) && rcond(C)>1e-10) {ff<-drop(crossprod(qq,solve(C,qq)))/length(qq); pv<-pf(ff,length(qq),df,lower.tail=FALSE)}
 }
 write_out(data.frame(test='Equal domain-specific employment probability differences',restrictions=length(qq),covariance_rank=qrank,F=ff,df1=length(qq),df2=df,p_value=pv,inference=inference),paste0(tag,'_omnibus_heterogeneity.csv'))
 for(k in c('piped','clinic')) {
   domain<-if(k=='piped') 'water' else 'medical'; a<-A; a[[k]]<-1L; r<-A; r[[k]]<-0L
   u<-pred(a,domain); v<-pred(r,domain); z<-calc(u$p-v$p,u$g-v$g)
   sd[[length(sd)+1L]]<-data.frame(service=k,domain=domain,pct_present=100*u$p,pct_absent=100*v$p,t(z),check.names=FALSE)
 }
 if(tag=='primary') {
   geo <- interaction(A$region,A$residence,drop=TRUE)
   support_target <- function(v) {
     z <- table(geo,factor(v)); good <- rownames(z)[apply(z,1,min)>=5]
     A[as.character(geo)%in%good,,drop=FALSE]
   }
   contrast_target <- function(d,coef=beta) {
     if(!nrow(d)) return(NULL)
     do.call(rbind,lapply(levels(A$employment)[-1],function(g) {
       u<-d;v<-d;u$employment<-factor(g,levels=levels(A$employment));v$employment<-factor('Full-time paid',levels=levels(A$employment))
       pp<-vapply(domains,function(k) pred(u,k,coef)$p-pred(v,k,coef)$p,numeric(1))
       data.frame(employment=g,domain=domains,estimate_pp=100*pp)
     }))
   }
   target<-support_target(A$employment)
   if(nrow(target)) {
     a<-contrast_target(target); a$target_n<-nrow(target);a$target_weight_share<-sum(target$weight)/sum(A$weight)
     full<-contrast_target(A);a$full_target_pp<-full$estimate_pp
     write_out(a,'audit_employment_supported_target.csv')
   }
   srv<-list()
   for(k in c('piped','clinic')) {
     target<-support_target(factor(A[[k]],levels=0:1)); if(!nrow(target)) next
     domain<-if(k=='piped') 'water' else 'medical';a<-target;r<-target;a[[k]]<-1L;r[[k]]<-0L
     u<-pred(a,domain);v<-pred(r,domain);zz<-calc(u$p-v$p,u$g-v$g)
     srv[[k]]<-data.frame(service=k,domain=domain,target_n=nrow(target),target_present_n=sum(target[[k]]==1L),target_absent_n=sum(target[[k]]==0L),target_weight_share=sum(target$weight)/sum(A$weight),t(zz),check.names=FALSE)
   }
   if(length(srv)) write_out(do.call(rbind,srv),'audit_service_supported_target.csv')
   if(!is.null(V)) {
     infl<-list(); for(g in levels(A$employment)[-1]) for(k in domains) {
       u<-pr[[paste(g,k,sep=':')]];v<-pr[[paste('Full-time paid',k,sep=':')]]
       z<-drop(S%*%inv%*%(u$g-v$g)); z2<-z^2; total<-sum(z2)
       infl[[length(infl)+1L]]<-data.frame(employment=g,domain=k,largest_variance_share=if(total>0)max(z2)/total else NA_real_,score_concentration_count=if(total>0)total^2/sum(z2^2) else NA_real_,largest_score_district=if(total>0)rownames(S)[which.max(z2)] else NA_character_)
     }
     write_out(do.call(rbind,infl),'audit_district_score_concentration.csv')
     lev<-vapply(unique(cc),function(k){ii<-cc==k; hg<-crossprod(X[ii,,drop=FALSE],X[ii,,drop=FALSE]*as.numeric(w[ii]*p[ii]*(1-p[ii])));sum(diag(inv%*%hg))},numeric(1))
     write_out(data.frame(district=unique(cc),information_trace_leverage=lev),'audit_district_information_leverage.csv')
   }
   if(!anyNA(A$district_id)) {
     sizes<-tapply(A$weight,A$district_id,sum); largest<-names(sizes)[which.max(sizes)]
     keep<-as.character(b$district_id)!=largest; nn<-sum(as.character(A$district_id)!=largest)
     xx<-X[keep,,drop=FALSE]; ww<-w[keep]; yy<-b$y[keep]
     rank_delete<-qr(xx)$rank
     if(rank_delete==ncol(X)) {
       fd<-glm.fit(xx,yy,weights=ww,family=quasibinomial(),control=glm.control(epsilon=1e-10,maxit=150))
       if(fd$converged && all(is.finite(fd$coefficients)) && all(abs(fd$coefficients)<20)) {
         dz<-contrast_target(A,fd$coefficients);dz$full_sample_pp<-contrast_target(A)$estimate_pp
         dz$deleted_district<-largest;dz$deleted_weight_share<-max(sizes)/sum(sizes);dz$estimation_n<-nn
         write_out(dz,'audit_largest_district_deletion.csv')
         if(!is.null(V)) {
           pd<-plogis(drop(xx%*%fd$coefficients)); cd<-b$district_id[keep]; Gd<-length(unique(cd))
           Hd<-crossprod(xx,xx*as.numeric(ww*pd*(1-pd)))
           Hdi<-tryCatch(solve(Hd),error=function(e)NULL)
           Fd<-pvd<-NA_real_; rd<-NA_integer_
           if(!is.null(Hdi) && rcond(Hd)>1e-10 && Gd>=30 && nn>ncol(xx)) {
             Sd<-rowsum(xx*as.numeric(ww*(yy-pd)),cd,reorder=FALSE)
             Vd<-(Gd/(Gd-1))*((nn-1)/(nn-ncol(xx)))*Hdi%*%crossprod(Sd)%*%Hdi
             qd<-numeric(); Jd<-matrix(numeric(),nrow=0,ncol=ncol(xx))
             for(g in levels(A$employment)[-1]) {
               u<-A;r<-A;u$employment<-factor(g,levels=levels(A$employment));r$employment<-factor('Full-time paid',levels=levels(A$employment))
               ds<-lapply(domains,function(k){a<-pred(u,k,fd$coefficients);z<-pred(r,k,fd$coefficients);list(p=a$p-z$p,g=a$g-z$g)})
               for(i in 1:3) {qd<-c(qd,ds[[i]]$p-ds[[4]]$p);Jd<-rbind(Jd,ds[[i]]$g-ds[[4]]$g)}
             }
             Cd<-Jd%*%Vd%*%t(Jd); rd<-qr(Cd)$rank
             if(rd==length(qd) && rcond(Cd)>1e-10) {Fd<-drop(crossprod(qd,solve(Cd,qd)))/length(qd);pvd<-pf(Fd,length(qd),Gd-1,lower.tail=FALSE)}
           }
           write_out(data.frame(test='Equal domain-specific employment probability differences after largest district deletion',F=Fd,df1=9,df2=Gd-1,p_value=pvd,covariance_rank=rd,estimation_n=nn,deleted_district=largest,inference=inference),'audit_largest_district_omnibus.csv')
         }

       } else writeLines('Deletion diagnostic failed to converge or unstable.',file.path(output_dir, 'audit_largest_district_status.txt'))
     } else writeLines('Deletion diagnostic rank deficient; no result substituted.',file.path(output_dir, 'audit_largest_district_status.txt'))
   }
 }
 cal <- do.call(rbind,lapply(domains,function(k)do.call(rbind,lapply(levels(A$employment),function(g){ix<-b$domain==k & b$employment==g; data.frame(domain=k,employment=g,n=sum(ix),events=sum(b$y[ix]),observed_pct=100*wm(b$y[ix],w[ix]),fitted_pct=100*wm(p[ix],w[ix]))}))))
 cv <- list(); for(k in domains) for(v in c('sex','edu3','residence','region')) for(g in levels(b[[v]])) {
   ix<-b$domain==k & b[[v]]==g; if(!any(ix)) next
   cv[[length(cv)+1L]]<-data.frame(domain=k,covariate=v,level=g,n=sum(ix),observed_pct=100*wm(b$y[ix],w[ix]),fitted_pct=100*wm(p[ix],w[ix]))
 }
 cal2<-do.call(rbind,cv)
 diag <- data.frame(model=tag,threshold=threshold,respondents=nrow(A),stacked_rows=nrow(b),parameters=length(beta),rank=qr(X)$rank,converged=fit$converged,max_abs_score=max(abs(grad)),min_probability=min(p),max_probability=max(p),weighted_log_loss=-wm(b$y*log(p)+(1-b$y)*log1p(-p),w),max_covariate_calibration_gap_pp=max(abs(cal2$observed_pct-cal2$fitted_pct)),inference=inference)
 coef<-data.frame(term=names(beta),estimate=unname(beta)); if(!is.null(V)) coef$model_based_se<-sqrt(base::diag(V))
 for(n in c('predictions','contrasts','adjusted_decomposition','domain_contrast_differences','service_contrasts','calibration','covariate_calibration','diagnostics','coefficients')) {
   obj<-switch(n,predictions=do.call(rbind,pt),contrasts=do.call(rbind,ct),adjusted_decomposition=do.call(rbind,dd),domain_contrast_differences=do.call(rbind,pair),service_contrasts=do.call(rbind,sd),calibration=cal,covariate_calibration=cal2,diagnostics=diag,coefficients=coef)
   write_out(obj,paste0(tag,'_',n,'.csv'))
 }
 if(is.null(V) || !is.finite(df)) stop('Weight robustness requires the original district covariance.')
 gs <- levels(A$employment)
 pp <- combn(gs,2,simplify=FALSE)
 qsim <- qt(1-.05/(2*length(pp)*length(domains)),df)
 dr <- list(); br <- list()
 for(z in pp) {
   ref <- z[1]; g <- z[2]
   ds <- lapply(domains,function(k){a<-pr[[paste(g,k,sep=':')]];r<-pr[[paste(ref,k,sep=':')]];list(p=a$p-r$p,g=a$g-r$g)})
   est <- 100*vapply(ds,function(a)a$p,numeric(1))
   se <- 100*vapply(ds,function(a)sqrt(max(0,drop(t(a$g)%*%V%*%a$g))),numeric(1))
   lo<-est-qsim*se; hi<-est+qsim*se
   obs <- 100*vapply(domains,function(k){a<-A$employment==g;r<-A$employment==ref;wm(A[[k]][a]>=threshold,A$weight[a])-wm(A[[k]][r]>=threshold,A$weight[r])},numeric(1))
   dr[[length(dr)+1L]]<-data.frame(threshold=threshold,group=g,reference=ref,domain=domains,estimate=est,se=se,lower=lo,upper=hi)
   br[[length(br)+1L]]<-data.frame(threshold=threshold,group=g,reference=ref,observed_min=min(obs),observed_max=max(obs),equal_weight=mean(est),adjusted_min=min(est),adjusted_max=max(est),simultaneous_lower=min(lo),simultaneous_upper=max(hi),min_domain=domains[which.min(est)],max_domain=domains[which.max(est)],food40=sum(est*c(.4,.2,.2,.2)),critical=qsim)
 }
 stopifnot(length(dr)==6L,length(br)==6L,all(vapply(br,function(z) z$adjusted_min<=z$equal_weight && z$equal_weight<=z$adjusted_max,logical(1))))
 write_out(do.call(rbind,dr),paste0(tag,'_weight_domain_contrasts.csv'))
 write_out(do.call(rbind,br),paste0(tag,'_weight_robustness.csv'))
 if (use_packages) verify_model(form, b, w, beta, V, A, domains, pr, tag)
 if(tag=="primary") verified_design_check(A,b,X,beta,w,pr,tag)
 list(predictions=do.call(rbind,pt),contrasts=do.call(rbind,ct),service=do.call(rbind,sd),diagnostics=diag)
}
