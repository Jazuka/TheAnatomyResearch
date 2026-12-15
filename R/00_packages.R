required_packages <- character()
if (use_duckdb) required_packages <- c('DBI', 'duckdb')
if (use_packages) required_packages <- c(required_packages, 'dplyr', 'tidyr', 'sandwich', 'marginaleffects',
                                        'ggplot2', 'ggpubr', 'svglite', 'flextable', 'officer')
if (save_lockfile) required_packages <- c(required_packages, 'renv')
missing <- required_packages[!vapply(required_packages, requireNamespace,
                                    logical(1), quietly=TRUE)]
if (length(missing) && install_missing) {
  install.packages(missing, repos='https://cloud.r-project.org')
  missing <- required_packages[!vapply(required_packages, requireNamespace,
                                      logical(1), quietly=TRUE)]
}
if (length(missing)) stop('Install missing packages: ', paste(missing, collapse=', '),
                          '. Check use_duckdb and use_packages in main.R.')
versions <- data.frame(package=required_packages,
                       version=vapply(required_packages, function(p) as.character(packageVersion(p)), character(1)))
write.csv(versions, file.path(output_dir, 'package_versions.csv'), row.names=FALSE)
writeLines(capture.output(for (p in required_packages) print(citation(p))),
           file.path(output_dir, 'package_citations.txt'))

check_model <- function(model_form, b, w, beta, V, A, domains, pr, tag) {
  b$analysis_weight <- w
  model <- stats::glm(stats::update(model_form, y ~ .), data=b,
                      weights=analysis_weight, family=stats::quasibinomial(),
                      control=stats::glm.control(epsilon=1e-10, maxit=150),
                      x=TRUE, y=TRUE, model=TRUE)
  stopifnot(model$converged, identical(names(coef(model)), names(beta)))
  # HC0 with the cluster adjustment, followed by the respondent correction.
  V_package <- sandwich::vcovCL(model, cluster=b$district_id, type='HC0', cadjust=TRUE)
  V_package <- V_package * (nrow(A)-1)/(nrow(A)-length(beta))
  grid <- do.call(rbind, lapply(levels(A$employment), function(g) {
    d <- b
    d$employment <- factor(g, levels=levels(A$employment))
    d
  }))
  pred <- as.data.frame(marginaleffects::avg_predictions(model, newdata=grid,
                         by=c('employment','domain'), type='response',
                         wts='weight', vcov=FALSE))
  stopifnot(nrow(pred)==length(pr))
  pred$reference_estimate <- vapply(paste(pred$employment, pred$domain, sep=':'),
                                    function(k) pr[[k]]$p, numeric(1))
  pred$difference <- pred$estimate-pred$reference_estimate
  coef_diff <- max(abs(coef(model)-beta))
  vcov_diff <- max(abs(V_package-V))
  prob_diff <- max(abs(pred$difference))
  # Independently reconstruct the final-iterate information using QR, not the
  # GLM's stored IRLS QR (which can reflect the preceding iteration).
  X_final <- stats::model.matrix(model)
  stopifnot(identical(colnames(X_final), names(beta)), all(is.finite(V)))
  p_final <- stats::plogis(drop(X_final %*% coef(model)))
  q <- qr(X_final * sqrt(w * p_final * (1-p_final)))
  stopifnot(q$rank == ncol(X_final))
  inv_qr <- matrix(0, ncol(X_final), ncol(X_final))
  inv_qr[q$pivot,q$pivot] <- chol2inv(qr.R(q))
  # estfun for quasibinomial may contain a common dispersion factor;
  # verify its proportionality to the canonical Bernoulli score first.
  score <- X_final * as.numeric(w * (b$y-p_final))
  score_pkg <- sandwich::estfun(model)
  ratio <- sum(score_pkg * score)/sum(score^2)
  stopifnot(is.finite(ratio), ratio > 0)
  score_diff <- max(abs(score_pkg/ratio-score))
  # The package uses stored working weights and working residuals. Compare
  # that convention separately; do not feed its stale IRLS weights into
  # the independent final-iterate reconstruction.
  stored_score <- X_final * as.numeric(model$weights * model$residuals)
  stored_ratio <- sum(score_pkg * stored_score)/sum(stored_score^2)
  stopifnot(is.finite(stored_ratio), stored_ratio > 0)
  stored_score_diff <- max(abs(score_pkg/stored_ratio-stored_score))
  S <- rowsum(score, b$district_id, reorder=FALSE)
  G <- nrow(S)
  U <- S %*% inv_qr
  V_final <- (G/(G-1))*((nrow(A)-1)/(nrow(A)-length(beta)))*crossprod(U)
  final_diff <- max(abs(V_final-V))
  # Separate the historical strict entrywise check from a mixed-scale
  # agreement test and differences in reported marginal standard errors.
  cov_atol <- 1e-7; cov_rtol <- 1e-6
  mixed_ratio <- max(abs(V_package-V)/(cov_atol+cov_rtol*pmax(abs(V_package),abs(V))))
  final_ratio <- max(abs(V_final-V)/(cov_atol+cov_rtol*pmax(abs(V_final),abs(V))))
  gradients <- lapply(pr, function(z) z$g)
  for (g in levels(A$employment)[-1]) {
    ds <- lapply(domains,function(k) pr[[paste(g,k,sep=':')]]$g-pr[[paste(levels(A$employment)[1],k,sep=':')]]$g)
    gradients <- c(gradients, ds, list(Reduce('+',ds)))
    for (ij in combn(seq_along(ds),2,simplify=FALSE)) gradients <- c(gradients,list(ds[[ij[1]]]-ds[[ij[2]]]))
  }
  for (g in levels(A$employment)) gradients <- c(gradients,list(Reduce('+',lapply(domains,function(k) pr[[paste(g,k,sep=':')]]$g))))
  for (g in levels(A$employment)[3:4]) {
    ds <- lapply(domains,function(k) pr[[paste(levels(A$employment)[2],k,sep=':')]]$g-pr[[paste(g,k,sep=':')]]$g)
    gradients <- c(gradients,ds,list(Reduce('+',ds)))
  }
  se <- function(C) vapply(gradients,function(g) sqrt(max(0,drop(crossprod(g,C%*%g)))),numeric(1))
  se_diff <- max(abs(se(V_package)-se(V)))
  se_final_diff <- max(abs(se(V_final)-se(V)))
  strict <- coef_diff<1e-7 && vcov_diff<1e-7 && prob_diff<1e-7
  passed <- coef_diff<1e-7 && prob_diff<1e-7 && stored_score_diff<1e-7 &&
    mixed_ratio<=1 && final_ratio<=1 && se_diff<1e-6 && se_final_diff<1e-6
  results <- data.frame(model=tag, coefficient_difference=coef_diff,
                        covariance_difference=vcov_diff,
                        probability_difference=prob_diff,
                        strict_absolute_pass=isTRUE(strict), final_iterate_covariance_difference=final_diff,
                        package_mixed_ratio=mixed_ratio, final_mixed_ratio=final_ratio,
                        score_difference=score_diff, stored_score_difference=stored_score_diff, marginal_se_difference=se_diff,
                        final_marginal_se_difference=se_final_diff, passed=isTRUE(passed),
                        error='')
  write_out(pred, paste0(tag, '_package_predictions.csv'))
  write_out(results, paste0(tag, '_package_check.csv'))
  results
}

verify_model <- function(model_form, b, w, beta, V, A, domains, pr, tag) {
  result <- tryCatch(
    check_model(model_form, b, w, beta, V, A, domains, pr, tag),
    error=function(e) data.frame(model=tag, coefficient_difference=NA_real_,
      covariance_difference=NA_real_, probability_difference=NA_real_,
      strict_absolute_pass=FALSE, final_iterate_covariance_difference=NA_real_,
      package_mixed_ratio=NA_real_, final_mixed_ratio=NA_real_, score_difference=NA_real_, stored_score_difference=NA_real_,
      marginal_se_difference=NA_real_, final_marginal_se_difference=NA_real_,
      passed=FALSE, error=conditionMessage(e))
  )
  write_out(result, paste0(tag, '_package_check.csv'))
  if (!isTRUE(result$passed)) {
    message('Package verification unresolved for ', tag, '. See ', tag, '_package_check.csv.')
  }
  invisible(result)
}
