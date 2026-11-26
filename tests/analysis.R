# Check the actual Shiny server calculations against base R on known data.
source(system.file('simple-stats/app.R', package='simplestats'), local=FALSE)
shiny::testServer(server, {
  session$setInputs(source='sample')
  session$flushReact()
  session$setInputs(analysis_kind='descriptive', test='describe_selected',
                    describe_vars=c('before','after'), run=1)
  session$flushReact()
  result <- all_descriptive()
  # The table code reproduces the displayed table without writing to the workspace.
  before_names <- ls(envir=.GlobalEnv, all.names=TRUE)
  table_code <- table_script_code(last_descriptive())
  table_code <- sub('utils::View(simple_stats_table)', '', table_code, fixed=TRUE)
  test_env <- new.env(parent=globalenv())
  invisible(capture.output(eval(parse(text=table_code),envir=test_env)))
  stopifnot(identical(before_names,ls(envir=.GlobalEnv,all.names=TRUE)),
            isTRUE(all.equal(test_env$simple_stats_table,all_descriptive())))
  session$setInputs(send_table_to_r=1,send_to_r=1);session$flushReact()
  stopifnot(identical(before_names,ls(envir=.GlobalEnv,all.names=TRUE)))
  stopifnot(nrow(result)==2L,
            isTRUE(all.equal(result$Mean[1], mean(sample_data$before))),
            isTRUE(all.equal(result$IQR[2], IQR(sample_data$after))))
  session$setInputs(analysis_kind='inferential', test='correlation',
                    x='before', y='after', method='spearman',
                    cor_chart='points', run_inferential=1)
  session$flushReact()
  actual <- analysis()
  expected <- suppressWarnings(stats::cor.test(sample_data$before,
                   sample_data$after, method='spearman', exact=FALSE))
  stopifnot(isTRUE(all.equal(actual$estimate, unname(expected$estimate))),
            isTRUE(all.equal(actual$pvalue, expected$p.value)),
            grepl('p < .001', actual$text, fixed=TRUE))
  # The generated script must reproduce the test and its reporting format.
  code <- analysis_code(actual)
  plot_file <- tempfile(fileext='.pdf')
  grDevices::pdf(plot_file)
  output <- capture.output(eval(parse(text=code), envir=new.env(parent=globalenv())))
  grDevices::dev.off()
  stopifnot(file.exists(plot_file), file.info(plot_file)$size > 0)
  unlink(plot_file)
  stopifnot(any(grepl('p < .001', output, fixed=TRUE)))
  # Check the remaining supported inferential tests against R's own tests.
  checks <- list(
    list(type='paired', expected=stats::t.test(sample_data$before,sample_data$after,paired=TRUE)),
    list(type='wilcoxon', expected=suppressWarnings(stats::wilcox.test(sample_data$before,sample_data$after,paired=TRUE,exact=FALSE))),
    list(type='ttest', expected=stats::t.test(before~group,data=sample_data)),
    list(type='mann', expected=suppressWarnings(stats::wilcox.test(before~group,data=sample_data,exact=FALSE)))
  )
  for(i in seq_along(checks)) {
    session$setInputs(test=checks[[i]]$type, x='before', y='after', group='group', run_inferential=i+1)
    session$flushReact()
    stopifnot(isTRUE(all.equal(unname(analysis()$test_result$statistic),
                              unname(checks[[i]]$expected$statistic))),
              isTRUE(all.equal(analysis()$test_result$p.value,
                               checks[[i]]$expected$p.value)))
  }
  d <- sample_data
  d$group3 <- factor(rep(c('A','B','C','D'),each=4))
  working(d); data_revision(data_revision()+1L); session$flushReact()
  session$setInputs(test='anova',x='before',group='group3',run_inferential=6)
  session$flushReact()
  expected_anova <- stats::aov(before~group3,data=d)
  stopifnot(isTRUE(all.equal(unname(summary(analysis()$test_result)[[1]][['F value']]),
                            unname(summary(expected_anova)[[1]][['F value']]))))
})
