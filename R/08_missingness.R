# Check sensitivity to the 13 excluded respondents using the official release.
# No respondent-level records are exported.
raw_candidates <- c('data/raw/R10.sav', 'data/raw/R10.csv')
raw_candidates <- raw_candidates[file.exists(raw_candidates)]
if (!length(raw_candidates) && download_missing_data) {
  restore_data(data_file, download = TRUE)
  raw_candidates <- c('data/raw/R10.sav', 'data/raw/R10.csv')
  raw_candidates <- raw_candidates[file.exists(raw_candidates)]
}
if (length(raw_candidates)) {
  raw_source <- read.csv('config/sources.csv', stringsAsFactors = FALSE)
  raw_core <- NULL
  for (raw_file in raw_candidates) {
    raw_core <- tryCatch(reconstruct_sample(raw_file, raw_source$landing[raw_source$round == 10],
                                           return_core = TRUE), error = function(e) NULL)
    if (!is.null(raw_core)) break
  }
  if (is.null(raw_core)) stop('The official release could not be verified for the missingness check.')
  core <- raw_core$core
  stopifnot(nrow(core)==1092L, sum(core$retained)==1079L, all(!is.na(core$clinic)))
  excluded <- core[!core$retained, , drop=FALSE]
  total_excluded <- sum(excluded$weight * excluded$count_many)
  excluded_weight <- sum(excluded$weight)
  cc_bounds <- do.call(rbind, lapply(c(3,2,1,0), function(g) {
    kept <- core[core$retained & core$employment==g, , drop=FALSE]
    removed <- excluded[excluded$employment==g, , drop=FALSE]
    W <- sum(kept$weight); M <- sum(removed$weight)
    S <- sum(kept$weight * kept$count_many)
    lo <- max(0, total_excluded - 4*(excluded_weight-M))
    hi <- min(4*M, total_excluded)
    data.frame(employment=groups[match(g,c(3,2,1,0))], retained_weight=W, excluded_weight=M,
      retained_mean=S/W, core_mean_lower=(S+lo)/(W+M), core_mean_upper=(S+hi)/(W+M),
      exact_core_mean=(S+sum(removed$weight*removed$count_many))/(W+M))
  }))
  stopifnot(all(cc_bounds$exact_core_mean >= cc_bounds$core_mean_lower-1e-10),
            all(cc_bounds$exact_core_mean <= cc_bounds$core_mean_upper+1e-10),
            cc_bounds$excluded_weight[1]==0)
  for (v in c('retained_mean','core_mean_lower','core_mean_upper','exact_core_mean')) {
    cc_bounds[[sub('mean','gap',v)]] <- cc_bounds[[v]] - cc_bounds$retained_mean[1]
  }
  write_out(cc_bounds, 'missingness_bounds_and_exact_means.csv')
  mean_overall <- data.frame(sample=c('Retained','Core-complete'), n=c(sum(core$retained),nrow(core)),
    mean_count=c(weighted.mean(core$count_many[core$retained], core$weight[core$retained]),
                 weighted.mean(core$count_many, core$weight)))
  write_out(mean_overall, 'missingness_overall_mean.csv')
  range3 <- function(x,y) paste0(num(x,3),' to ',num(y,3))
  cc_table <- data.frame('Paid-work category'=short,
    'Retained mean'=num(cc_bounds$retained_mean,3),
    'Core-complete mean range'=range3(cc_bounds$core_mean_lower,cc_bounds$core_mean_upper),
    'Core-complete gap vs full-time'=range3(cc_bounds$core_gap_lower,cc_bounds$core_gap_upper),
    check.names=FALSE)

  # Same model without piped-water presence, fitted to both samples.
  # Use a single standardisation target (the core-complete sample) to isolate the sample change.
  core$employment <- factor(core$employment, levels=c(3,2,1,0), labels=groups)
  core$education_group <- cut(core$education, breaks=c(-1,1,3,5,9),
                              labels=c('None or informal','Primary','Secondary','Post-secondary'))
  core$edu3 <- factor(ifelse(as.character(core$education_group) %in% c('None or informal','Primary'),
                         'Primary or less',as.character(core$education_group)), levels=levels(A$edu3))
  for (v in c('region','residence','sex')) core[[v]] <- factor(core[[v]], levels=levels(A[[v]]))
  core$age_c <- (core$age-40)/10
  stopifnot(!anyNA(core[,c('employment','edu3','region','residence','sex','age_c','clinic','weight')]))
  long_core <- core[rep(seq_len(nrow(core)),each=4), , drop=FALSE]
  long_core$domain <- factor(rep(domains,nrow(core)),levels=domains)
  long_core$y <- as.integer(c(t(as.matrix(core[,domains])>=3L)))
  long_core$health_service <- as.integer(long_core$domain=='medical')*long_core$clinic
  no_piped <- ~ domain*(employment+edu3+residence+region) + age_c + I(age_c^2) + sex + health_service
  Xcore <- model.matrix(no_piped,long_core)
  stopifnot(ncol(Xcore)==68L)
  compare_samples <- function(keep,label) {
    Xs <- Xcore[keep,,drop=FALSE]; ws <- long_core$weight[keep]
    stopifnot(qr(Xs)$rank==ncol(Xs))
    f <- glm.fit(Xs, long_core$y[keep], weights=ws/mean(ws),family=quasibinomial(),
                 control=glm.control(epsilon=1e-10,maxit=150))
    stopifnot(f$converged,all(is.finite(f$coefficients)),all(abs(f$coefficients)<20))
    preds <- sapply(groups,function(g) {
      v <- long_core; v$employment <- factor(g,levels=groups)
      p <- plogis(drop(model.matrix(no_piped,v)%*%f$coefficients))
      vapply(domains,function(k) weighted.mean(p[v$domain==k],v$weight[v$domain==k]),numeric(1))
    })
    do.call(rbind,lapply(seq_along(groups)[-1],function(j) {
      delta <- preds[,j]-preds[,1]
      data.frame(sample=label,n=sum(keep)/4,employment=groups[j],domain=c(domains,'Expected count'),
                 estimate=c(100*delta,sum(delta)))
    }))
  }
  cc_model <- rbind(compare_samples(long_core$retained,'Retained 1079, no piped-water term'),
                    compare_samples(rep(TRUE,nrow(long_core)),'Core complete 1092, no piped-water term'))
  write_out(cc_model,'missingness_adjusted_sample_sensitivity.csv')
  writeLines('Completed. Both 68-parameter models standardised to all 1092 core-complete respondents; point estimates only.',
             file.path(output_dir,'missingness_status.txt'))
} else {
  writeLines('Not run: original release unavailable. Cached analytical sample is insufficient.',file.path(output_dir,'missingness_status.txt'))
  message('Missingness check requires the original survey release.')
}
