# Material deprivation and employment in Zimbabwe
seed <- 20261214L

show_tables <- TRUE
show_details <- FALSE
show_plots <- interactive()

use_duckdb <- TRUE
use_packages <- TRUE
install_missing <- TRUE
save_lockfile <- FALSE

download_missing_data <- TRUE

source("R/00_setup.R", local = TRUE)
status <- "Completed"
tryCatch({
  if (use_duckdb || use_packages || save_lockfile) source("R/00_packages.R", local = TRUE)


  # 1. Data and sample characteristics (Table 1)

  source("R/01_data.R", local = TRUE)
  data_file <- "data/analysis_data_2024.csv"
  if (!file.exists(data_file))
    restore_data(data_file, download = download_missing_data)
  A <- read.csv(data_file, stringsAsFactors = FALSE, check.names = FALSE)
  check_sample(A)

  # Variable descriptions and missing values
  variable_descriptions <- read.csv("data/variable_descriptions.csv", stringsAsFactors = FALSE)
  variable_descriptions$nonmissing <- colSums(!is.na(A))[variable_descriptions$variable]
  variable_descriptions$missing <- colSums(is.na(A))[variable_descriptions$variable]

  data_overview <- data.frame(respondents = nrow(A), variables = ncol(A),
    districts = length(unique(A$district_id)), min_age = min(A$age), max_age = max(A$age),
    mean_age = weighted.mean(A$age, A$weight), women_pct = 100*weighted.mean(A$sex == 2, A$weight),
    urban_pct = 100*weighted.mean(A$residence == 1, A$weight))
  if (show_tables) {
    print(data_overview, row.names = FALSE)
    print(variable_descriptions, row.names = FALSE)
    print(summary(A$age))
    print(table(A$employment))
  }
  source("R/02_sample.R", local = TRUE)
  write_out(data_overview, "data_overview.csv")
  write_out(variable_descriptions, "variable_descriptions.csv")
  source("R/00_tables.R", local = TRUE)
  if (use_packages) source("R/05_figures.R", local = TRUE)

  # Weighted sample characteristics
  sample_summary <- do.call(rbind, lapply(levels(A$employment), function(g) {
    d <- A[A$employment == g, ]; w <- d$weight
    data.frame(employment = g, n = nrow(d), mean_age = wm(d$age,w),
      women = 100*wm(d$sex == "2",w), urban = 100*wm(d$residence == "1",w),
      primary_or_less = 100*wm(d$education_group %in% c("None or informal","Primary"),w),
      secondary = 100*wm(d$education_group == "Secondary",w),
      post_secondary = 100*wm(d$education_group == "Post-secondary",w),
      piped = 100*wm(d$piped,w), clinic = 100*wm(d$clinic,w),
      kish_ess = sum(w)^2/sum(w^2), weighted_share = 100*sum(w)/sum(A$weight))
  }))
  if (use_duckdb) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
    DBI::dbWriteTable(con, "respondents", read.csv(data_file))
    sample_sql <- DBI::dbGetQuery(con, "SELECT employment, COUNT(*) AS n,
      SUM(age*weight)/SUM(weight) AS mean_age,
      100.0*SUM(CASE WHEN sex=2 THEN weight ELSE 0 END)/SUM(weight) AS women,
      100.0*SUM(CASE WHEN residence=1 THEN weight ELSE 0 END)/SUM(weight) AS urban,
      100.0*SUM(CASE WHEN education_group IN ('None or informal','Primary') THEN weight ELSE 0 END)/SUM(weight) AS primary_or_less,
      100.0*SUM(CASE WHEN education_group='Secondary' THEN weight ELSE 0 END)/SUM(weight) AS secondary,
      100.0*SUM(CASE WHEN education_group='Post-secondary' THEN weight ELSE 0 END)/SUM(weight) AS post_secondary,
      100.0*SUM(piped*weight)/SUM(weight) AS piped,
      100.0*SUM(clinic*weight)/SUM(weight) AS clinic,
      SUM(weight)*SUM(weight)/SUM(weight*weight) AS kish_ess,
      100.0*SUM(weight)/(SELECT SUM(weight) FROM respondents) AS weighted_share
      FROM respondents GROUP BY employment")
    sample_summary <- check_query(sample_sql, sample_summary, "employment", "sample")
  }

  write_out(sample_summary, "table1_sample_characteristics.csv")
  chars <- c("Respondents (n)", "Mean age (years)", "Women (%)", "Urban residence (%)",
    "Primary education or less (%)", "Secondary education (%)", "Post-secondary education (%)", "Local piped water present (%)",
    "Local clinic present (%)", "Kish effective sample size", "Weighted sample share (%)")
  t1 <- wide(chars, groups, function(g,j) num(sample_summary[sample_summary$employment==g,j+1], if(j==1) 0 else 2), first="Characteristic")
  deff <- data.frame(Characteristic="Unequal-weight design effect",check.names=FALSE)
  for (g in groups) { z <- sample_summary[sample_summary$employment==g,]; deff[[short[match(g,groups)]]] <- num(z$n/z$kish_ess) }
  t1 <- rbind(t1[1:10,],deff,t1[11,])
  emit("Table_1", "Table 1. Characteristics of respondents by paid employment status", t1,
    "N = 1,079. Weighted means and proportions; counts are unweighted. Kish effective size accounts only for unequal weighting; n divided by this size is the unequal-weighting design effect, not the full survey design effect.")

  if (use_packages) {
    sample_summary$group <- emp_short(sample_summary$employment)
    plot_result(
      ggpubr::ggbarplot(sample_summary, x = "group", y = "weighted_share",
        fill = "#146C60", color = "#146C60", width = .65,
        position = position_stack(), ggtheme = paper_theme) +
        geom_text(aes(label=sprintf("%.1f%%", weighted_share)), vjust=-.5, size=3) +
        scale_y_continuous(expand=expansion(mult=c(0,.15))) + labs(x=NULL, y="Weighted sample share (%)"),
      "sample_employment", height=3.8)
  }


  # 2. Objective 1: extent and composition of material deprivation (Tables 2–3)

  source("R/03_offline_profiles.R", local = TRUE)
  if (use_duckdb) {
    DBI::dbExecute(con, "CREATE VIEW shortages AS
      SELECT id, employment, weight, 'food' AS domain, food AS frequency FROM respondents
      UNION ALL SELECT id, employment, weight, 'water', water FROM respondents
      UNION ALL SELECT id, employment, weight, 'medical', medical FROM respondents
      UNION ALL SELECT id, employment, weight, 'fuel', fuel FROM respondents
      UNION ALL SELECT id, employment, weight, 'cash', cash FROM respondents")

    # Response frequencies
    frequency_sql <- DBI::dbGetQuery(con, "WITH levels AS
      (SELECT 0 AS frequency UNION ALL SELECT 1 UNION ALL SELECT 2 UNION ALL SELECT 3 UNION ALL SELECT 4)
      SELECT 'matched' AS sample, s.employment, s.domain, l.frequency,
        COUNT(s.frequency) AS n,
        SUM(CASE WHEN s.frequency = l.frequency THEN 1 ELSE 0 END) AS count,
        100.0 * SUM(CASE WHEN s.frequency = l.frequency THEN s.weight ELSE 0 END)
          / SUM(s.weight) AS pct
      FROM shortages s CROSS JOIN levels l WHERE s.frequency IS NOT NULL
      GROUP BY s.employment, s.domain, l.frequency")
    profiles <- check_query(frequency_sql, profiles, c("employment", "domain", "frequency"), "frequency")
    write_out(profiles, "table2_frequency_profiles.csv")

    # Frequent shortages by necessity
    DBI::dbExecute(con, "CREATE VIEW frequent AS
      SELECT employment, domain,
        100.0 * SUM(CASE WHEN frequency >= 3 THEN weight ELSE 0 END)/SUM(weight) AS pct
      FROM shortages WHERE domain <> 'cash' GROUP BY employment, domain")
    prevalence_sql <- DBI::dbGetQuery(con, "SELECT * FROM frequent")
    preval <- check_query(prevalence_sql, preval, c("employment", "domain"), "prevalence")
    write_out(preval, "table2_frequent_prevalence.csv")

    # Number of necessities frequently lacking
    breadth_sql <- DBI::dbGetQuery(con, "WITH counts AS (
      SELECT employment, weight, CAST(food >= 3 AS INTEGER) + CAST(water >= 3 AS INTEGER)
        + CAST(medical >= 3 AS INTEGER) + CAST(fuel >= 3 AS INTEGER) AS breadth FROM respondents),
      levels AS (SELECT 0 AS domains UNION ALL SELECT 1 UNION ALL SELECT 2 UNION ALL SELECT 3 UNION ALL SELECT 4)
      SELECT employment, domains, SUM(CASE WHEN breadth = domains THEN 1 ELSE 0 END) AS n,
        100.0 * SUM(CASE WHEN breadth = domains THEN weight ELSE 0 END)/SUM(weight) AS pct,
        100.0 * SUM(CASE WHEN breadth >= domains THEN weight ELSE 0 END)/SUM(weight) AS cumulative_pct
      FROM counts CROSS JOIN levels GROUP BY employment, domains")
    breadth <- check_query(breadth_sql, breadth, c("employment", "domains"), "breadth")
    write_out(breadth, "table2_breadth_distribution.csv")

    # Observed differences relative to full-time workers
    decomposition_sql <- DBI::dbGetQuery(con, "WITH differences AS (
      SELECT a.employment, a.domain, a.pct - b.pct AS gap_pp
      FROM frequent a JOIN frequent b ON a.domain = b.domain
      WHERE b.employment = 'Full-time paid' AND a.employment <> b.employment),
      totals AS (SELECT *, SUM(gap_pp) OVER (PARTITION BY employment) AS total FROM differences)
      SELECT employment, domain, gap_pp, gap_pp/100.0 AS contribution_domains,
        total/100.0 AS total_gap_domains, 100.0*gap_pp/NULLIF(total,0) AS share_of_gap_pct FROM totals")
    dec <- check_query(decomposition_sql, dec, c("employment", "domain"), "decomposition")
    write_out(dec, "table2_observed_decomposition.csv")

    # Long-format regression data
    model_rows <- DBI::dbGetQuery(con, "SELECT id, domain, frequency FROM shortages
      WHERE domain <> 'cash' ORDER BY id, CASE domain WHEN 'food' THEN 1
        WHEN 'water' THEN 2 WHEN 'medical' THEN 3 ELSE 4 END")
  }

  source("R/06_observed_tables.R", local = TRUE)

  if (use_packages) {
    prev_plot <- transform(preval, necessity=need(domain), group=emp_short(employment))
    plot_result(
      ggpubr::ggbarplot(prev_plot, x="necessity", y="pct", fill="group",
        position=position_dodge(.82), palette=unname(colours), ggtheme=paper_theme,
        xlab=FALSE, ylab="Frequent deprivation (%)"),
      "figure1_domain_prevalence")

    breadth_plot <- transform(subset(breadth, domains>0), group=emp_short(employment))
    plot_result(
      ggpubr::ggline(breadth_plot, x="domains", y="cumulative_pct", group="group",
        color="group", shape="group", palette=unname(colours), ggtheme=paper_theme,
        numeric.x.axis=TRUE, xlab="Number of frequently deprived domains (at least)", ylab="Respondents (%)") +
        scale_x_continuous(breaks=1:4, labels=c("1+","2+","3+","4")),
      "manuscript_figure1_cumulative_breadth")

    dec_plot <- transform(dec, group=emp_short(employment), necessity=need(domain))
    plot_result(
      ggpubr::ggbarplot(dec_plot, x="group", y="contribution_domains", fill="necessity",
        position=position_stack(), width=.72, palette=unname(domain_colours), ggtheme=paper_theme,
        xlab=FALSE, ylab="Additional frequently deprived domains") + coord_flip(),
      "observed_decomposition", height=4.3)
  }


  # 3. Objective 2: adjusted employment comparisons (Tables 4–6)

  source("R/08_verified_design.R", local = TRUE)
  source("R/04_marginal_model.R", local = TRUE)

  form <- ~ domain*(employment + edu3 + residence + region) + age_c + I(age_c^2) + sex + water_service + health_service
  b <- make_long(A, 3L)
  X <- model.matrix(form, b)
  fit <- glm.fit(X, b$y, weights = b$weight/mean(b$weight), family = quasibinomial(),
                 control = glm.control(epsilon = 1e-10, maxit = 150))

  primary <- summarise_model(3L, "primary", form, b, X, fit)
  if (show_details) print(primary$contrasts)

  # Specification sensitivity: share education, residence and province terms across necessities.
  form_reduced <- ~ domain*employment + edu3 + residence + region + age_c + I(age_c^2) + sex + water_service + health_service
  X_reduced <- model.matrix(form_reduced, b)
  stopifnot(ncol(X_reduced)==33L)
  fit_reduced <- glm.fit(X_reduced, b$y, weights=b$weight/mean(b$weight), family=quasibinomial(),
                         control=glm.control(epsilon=1e-10, maxit=150))
  reduced <- summarise_model(3L, "reduced", form_reduced, b, X_reduced, fit_reduced)
  source("R/06_adjusted_tables.R", local = TRUE)

  if (use_packages) {
    co <- subset(primary$contrasts, domain %in% domains)
    plot_result(
      ggplot(co, aes(estimate, need(domain), colour=emp(employment), shape=emp(employment))) +
        geom_vline(xintercept=0, linetype=2, colour="grey55") +
        geom_pointrange(aes(xmin=lower, xmax=upper), orientation="y", position=position_dodge(.55)) +
        scale_colour_manual(values = colours, breaks = groups[-1], labels = unname(short_groups[-1])) +
        scale_shape_manual(values = setNames(c(16, 15, 17), groups[-1]),
                           breaks = groups[-1], labels = unname(short_groups[-1])) +
        labs(x="Adjusted difference (percentage points)", y=NULL),
      "figure2_adjusted_domain_contrasts")

    ad <- readout("primary_adjusted_decomposition.csv")
    ad_plot <- transform(ad, group=emp_short(employment), necessity=need(domain))
    plot_result(
      ggpubr::ggbarplot(ad_plot, x="group", y="contribution_domains", fill="necessity",
        position=position_stack(), width=.72, palette=unname(domain_colours), ggtheme=paper_theme,
        xlab=FALSE, ylab="Additional frequently deprived domains") + coord_flip(),
      "manuscript_figure2_adjusted_composition", height=4.3)

    wb$comparison <- factor(paste(wl(wb$group), "minus", wl(wb$reference)), levels=rev(paste(wl(wb$group), "minus", wl(wb$reference))))
    plot_result(
      ggplot(wb, aes(equal_weight, comparison)) +
        geom_vline(xintercept=0, linetype=2, colour="grey55") +
        geom_linerange(aes(xmin=simultaneous_lower, xmax=simultaneous_upper, colour="95% simultaneous envelope"), linewidth=.8) +
        geom_linerange(aes(xmin=adjusted_min, xmax=adjusted_max, colour="Range across weights"), linewidth=2) +
        geom_point(size=2) + scale_colour_manual(values=c("95% simultaneous envelope"="grey60", "Range across weights"="#146C60")) +
        labs(x="Adjusted difference (percentage points)", y=NULL),
      "weighting_bounds", height=4.5)
  }


  # Sensitivity: several times or more

  b2 <- make_long(A, 2L)
  X2 <- model.matrix(form, b2)
  fit2 <- glm.fit(X2, b2$y, weights = b2$weight/mean(b2$weight), family = quasibinomial(),
                  control = glm.control(epsilon = 1e-10, maxit = 150))

  sensitivity <- summarise_model(2L, "sensitivity", form, b2, X2, fit2)
  comp <- merge(primary$contrasts[,c("employment","domain","estimate")],
                sensitivity$contrasts[,c("employment","domain","estimate")],
                by = c("employment","domain"), suffixes = c("_frequent","_several"))
  comp$difference <- comp$estimate_several - comp$estimate_frequent
  write_out(comp, "supp_threshold_comparison.csv")


  # Sensitivity: domain-specific age and gender

  form_age_gender <- ~ domain*(employment + edu3 + residence + region + age_c + I(age_c^2) + sex) + water_service + health_service
  X3 <- model.matrix(form_age_gender, b)
  fit3 <- glm.fit(X3, b$y, weights = b$weight/mean(b$weight), family = quasibinomial(),
                  control = glm.control(epsilon = 1e-10, maxit = 150))

  age_gender_sensitivity <- summarise_model(3L, "age_gender", form_age_gender, b, X3, fit3)
  source("R/08_age_gender_sensitivity.R", local = TRUE)

  if (use_packages) {
    s <- merge(subset(primary$contrasts, domain %in% domains), subset(sensitivity$contrasts, domain %in% domains),
               by=c("employment","domain"), suffixes=c("_primary","_broader"))
    s <- transform(s, group=emp_short(employment), necessity=need(domain))
    plot_result(
      ggpubr::ggscatter(s, x="estimate_primary", y="estimate_broader", color="group", shape="necessity",
        palette=unname(colours[-1]), ggtheme=paper_theme, size=2.8,
        xlab="Frequent threshold (pp)", ylab="Broader threshold (pp)") +
        geom_abline(slope=1, intercept=0, linetype=2, colour="grey55"),
      "threshold_sensitivity")

    ag <- merge(subset(primary$contrasts, domain %in% domains), subset(age_gender_sensitivity$contrasts, domain %in% domains),
                by=c("employment","domain"), suffixes=c("_primary","_expanded"))
    ag <- transform(ag, group=emp_short(employment), necessity=need(domain))
    plot_result(
      ggpubr::ggscatter(ag, x="estimate_primary", y="estimate_expanded", color="group", shape="necessity",
        palette=unname(colours[-1]), ggtheme=paper_theme, size=2.8,
        xlab="Primary model (pp)", ylab="Domain-specific age and gender (pp)") +
        geom_abline(slope=1, intercept=0, linetype=2, colour="grey55"),
      "age_gender_sensitivity")
  }


  # 4. Joint deprivation and frequency thresholds (Table 7)

  if (use_duckdb) {
    joint_rows <- DBI::dbGetQuery(con, "WITH thresholds AS
      (SELECT 1 AS threshold UNION ALL SELECT 2 UNION ALL SELECT 3 UNION ALL SELECT 4)
      SELECT id, threshold, 8*CAST(food >= threshold AS INTEGER)
        + 4*CAST(water >= threshold AS INTEGER) + 2*CAST(medical >= threshold AS INTEGER)
        + CAST(fuel >= threshold AS INTEGER) AS state
      FROM respondents CROSS JOIN thresholds ORDER BY threshold, id")
  }

  source("R/07_joint_orderings.R", local = TRUE)

  source("R/06_joint_table.R", local = TRUE)

  if (use_packages) {
    joint$cutoff <- factor(joint$threshold, levels=1:4, labels=c("Once/twice", "Several", "Many", "Always"))
    joint$lower_group <- ifelse(joint$joint=="First", sub(" / .*", "", joint$comparison),
      ifelse(joint$joint=="Second", sub(".* / ", "", joint$comparison), joint$joint))
    joint$comparison <- factor(joint$comparison, levels=rev(unique(joint$comparison)))
    plot_result(
      ggplot(joint, aes(cutoff, comparison, fill=.data$joint)) +
        geom_tile(colour="white", linewidth=.5) + geom_text(aes(label=lower_group), size=3) +
        scale_fill_manual(values=c(First="#C2DDD4", Second="#F4D4AB", Incomparable="#E5E5E5", Equal="#F5F5F5")) +
        labs(x="Minimum shortage frequency", y=NULL) + theme(legend.position="none", axis.ticks=element_blank()),
      "joint_orderings", width=8.2, height=4.8)
  }


  # 5. Supplementary results

  source("R/08_missingness.R", local = TRUE)
  source("R/06_manuscript_tables.R", local = TRUE)
  if (!use_packages) source("R/05_base_figures.R", local = TRUE)
  source("R/09_results.R", local = TRUE)
}, error = function(e) {
  status <<- conditionMessage(e)
  stop(e)
}, finally = finish_run(status))
