# The generated script contains the actual data used, so it is self-contained.
code_literal <- function(x) paste(capture.output(dput(x, control=c('keepNA','keepInteger','showAttributes'))), collapse='\n')
code_snapshot <- function(x) paste0('# Data snapshot used for this analysis (may contain private data).\nsimple_stats_data <- ',code_literal(x),'\n')
analysis_code <- function(a) {
  intro <- paste0('\n# ---- Simple Stats: ',a$type,' ----\n# Analysis code (run the entire section, including the data below).\nsimple_stats_run_analysis <- function(simple_stats_data) {\n')
  data_code <- if(!is.null(a$source_reference)) a$source_reference else code_snapshot(a$data)
  finish <- paste0('}\n\n',data_code,'simple_stats_run_analysis(simple_stats_data)\n')
  if(a$type %in% c('describe_selected','describe_all')) return(paste0(intro,
    'simple_stats_descriptives <- do.call(rbind, lapply(names(simple_stats_data), function(nm) {\n',
    '  v <- simple_stats_data[[nm]]; x <- v[is.finite(v)]; n <- length(x)\n',
    '  skew <- if (n >= 3 && sd(x) > 0) mean((x-mean(x))^3) / mean((x-mean(x))^2)^(3/2) * ((n-1)/n)^(3/2) else NA_real_\n',
    '  data.frame(Variable=nm, N=n, Excluded=length(v)-n, Mean=if(n) mean(x) else NA_real_, SD=if(n>1) sd(x) else NA_real_, Median=if(n) median(x) else NA_real_, Minimum=if(n) min(x) else NA_real_, Maximum=if(n) max(x) else NA_real_, IQR=if(n) IQR(x) else NA_real_, Skewness=skew)\n',
    '}))\nfor (i in seq_len(nrow(simple_stats_descriptives))) {\n  row <- simple_stats_descriptives[i,,drop=FALSE]; v <- unlist(row[1,-1], use.names=TRUE)\n  cat(\"Variable: \", row$Variable, \"\\n\", sep=\"\"); print(v, digits=3); cat(\"\\n\")\n}\nreturn(invisible(simple_stats_descriptives))\n',finish))
  x<-paste0('simple_stats_data[[',code_literal(a$xname),']]')
  y<-if(!is.null(a$yname)) paste0('simple_stats_data[[',code_literal(a$yname),']]') else 'NULL'
  group<-if(!is.null(a$groupname)) paste0('simple_stats_data[[',code_literal(a$groupname),']]') else 'NULL'
  prep<-paste0('x <- ',x,'\ny <- ',y,'\ng <- ',group,'\n')
  format_code <- 'print_test <- function(z) {\n  p <- z$p.value\n  p_text <- if (p < .001) "p < .001" else { digits <- if (p < .01 || (p >= .045 && p < .055)) 3 else 2; paste0("p = ", sub("^0","",sprintf(paste0("%.",digits,"f"),p))) }\n  output <- paste(capture.output(print(z)),collapse="\\n")\n  cat(sub("p-value[[:space:]]*[=<][[:space:]]*[^,[:space:]]+",p_text,output,perl=TRUE),"\\n")\n}\n'
  test<-switch(a$type,correlation=paste0('result <- cor.test(x, y, method=',code_literal(a$method),', exact=FALSE)\nprint_test(result)\n'),paired='result <- t.test(x, y, paired=TRUE)\nprint_test(result)\n',wilcoxon='result <- wilcox.test(x, y, paired=TRUE, exact=FALSE)\nprint_test(result)\n',ttest='g <- droplevels(factor(g))\nresult <- t.test(x ~ g)\nprint_test(result)\n',mann='g <- droplevels(factor(g))\nresult <- wilcox.test(x ~ g, exact=FALSE)\nprint_test(result)\n',anova='g <- droplevels(factor(g))\nresult <- aov(x ~ g)\nprint(summary(result))\n',describe='print(summary(x))\n')
  effect<-switch(a$type,correlation='effect_size <- unname(result$estimate)\n',paired='delta <- x-y; effect_size <- mean(delta)/sd(delta)\n',ttest='lev <- levels(g); a <- x[g==lev[1]]; b <- x[g==lev[2]]\npooled <- sqrt(((length(a)-1)*var(a)+(length(b)-1)*var(b))/(length(a)+length(b)-2))\neffect_size <- (mean(a)-mean(b))/pooled\n',anova='ss <- summary(result)[[1]][["Sum Sq"]]; effect_size <- ss[1]/sum(ss)\n',mann='lev <- levels(g); a <- x[g==lev[1]]; b <- x[g==lev[2]]\nu <- sum(rank(c(a,b),ties.method="average")[seq_along(a)])-length(a)*(length(a)+1)/2\neffect_size <- 2*u/(length(a)*length(b))-1\n',wilcoxon='delta <- x-y; delta <- delta[delta != 0]; ranks <- rank(abs(delta),ties.method="average")\neffect_size <- if(length(delta)) (sum(ranks[delta>0])-sum(ranks[delta<0]))/sum(ranks) else NA_real_\n',describe='')
  graph <- if(a$type=='correlation' && !is.null(a$plotdata)) paste0('\n# Correlation graph\nsimple_stats_plot_data <- ','data.frame(x=x,y=y)','\nsimple_stats_plot <- ggplot2::ggplot(simple_stats_plot_data,ggplot2::aes(x=x,y=y)) + ggplot2::geom_point(color="#5266cc",size=3,alpha=.8)',if(identical(a$chart,'line')) ' + ggplot2::geom_smooth(method="lm",se=FALSE,color="#ce3939")' else '', ' + ggplot2::labs(x=',code_literal(gsub('_',' ',a$xname)),',y=',code_literal(gsub('_',' ',a$yname)),') + ggplot2::theme_minimal(base_size=14)\nprint(simple_stats_plot)\n') else ''
  if(a$type %in% c('paired','wilcoxon','ttest','mann','anova') && !is.null(a$plotdata)) {
    axis <- if(a$type %in% c('paired','wilcoxon')) 'measurement' else 'group'
    xlab <- if(axis=='measurement') 'NULL' else '"Group"'
    ylab <- if(axis=='measurement') '"Value"' else code_literal(a$xname)
    graph<-paste0('\n# Test graph (jitter positions vary on each run)\nsimple_stats_plot_data <- ',if(axis=='measurement') paste0('data.frame(value=c(x,y),measurement=factor(rep(c(',code_literal(a$xname),',',code_literal(a$yname),'),each=length(x)),levels=c(',code_literal(a$xname),',',code_literal(a$yname),')))') else 'data.frame(value=x,group=g)','\nsimple_stats_plot <- ggplot2::ggplot(simple_stats_plot_data,ggplot2::aes(x=',axis,',y=value)) + ggplot2::geom_boxplot(fill="#dce2ff",outlier.shape=NA) + ggplot2::geom_jitter(width=.08,color="#5266cc",alpha=.7) + ggplot2::labs(x=',xlab,',y=',ylab,') + ggplot2::theme_minimal(base_size=14)\nprint(simple_stats_plot)\n')
  }
  paste0(intro,prep,if(a$type %in% c('correlation','paired','wilcoxon','ttest','mann')) format_code else '',test,if(nzchar(effect)) paste0('# Effect size\n',effect,'print(effect_size)\n') else '',graph,finish)
}
# Separate generated script: never insert into an existing user script.
code_document_id <- reactiveVal(NULL)
latest_analysis_code <- reactiveVal(NULL)
latest_graph_code <- reactiveVal(NULL)
update_r_message <- reactiveVal('')
code_status <- reactiveVal('R code will be added to a new RStudio script when you run an analysis.')
append_generated_code <- function(code) {
  if(!requireNamespace('rstudioapi',quietly=TRUE) || !rstudioapi::isAvailable()) {code_status('RStudio is unavailable; code could not be added to a script.');return(invisible(FALSE))}
  tryCatch({
    id<-code_document_id()
    if(is.null(id)) {
      rstudioapi::documentNew(paste0('# Simple Stats generated code\n# Review and save this script. It may contain your analysis data.\n',code),type='r')
      code_document_id(rstudioapi::getSourceEditorContext()$id)
    } else {
      ctx<-rstudioapi::getSourceEditorContext(id=id); lines<-ctx$contents
      rstudioapi::insertText(location=rstudioapi::document_position(length(lines),nchar(tail(lines,1))+1L),text=paste0('\n',code),id=id)
    }
    code_status('R code added to the Simple Stats script. Save it if you want to keep it; it may contain the data used.')
    TRUE
  },error=function(e){code_status(paste('Could not add R code to the script:',conditionMessage(e)));FALSE})
}
output$code_status <- renderText(code_status())
reference_analysis_data <- function(a) {
  if(identical(isolate(input$source),'environment')) {
    nm<-isolate(input$environment_dataset);current<-data()
    original<-if(isTruthy(nm) && exists(nm,envir=.GlobalEnv,inherits=FALSE) && !bindingIsActive(nm,.GlobalEnv)) get(nm,envir=.GlobalEnv,inherits=FALSE) else NULL
    if(is.data.frame(original) && identical(current,as.data.frame(original,optional=TRUE)) && identical(a$data,current[,names(a$data),drop=FALSE])) {
      a$source_reference<-paste0('# Uses the dataset currently in your RStudio Environment.\nsimple_stats_data <- get(',code_literal(nm),', envir=.GlobalEnv)[, ',code_literal(names(a$data)),', drop=FALSE]\n')
    }
  }
  a
}
table_script_code <- function(a) {
  a<-reference_analysis_data(a)
  paste0('\n# ---- Create and view the descriptive table ----\n',analysis_code(a),
         'simple_stats_table <- simple_stats_run_analysis(simple_stats_data)\nutils::View(simple_stats_table)\n')
}
workspace_script_code <- function(a,output_text) {
  a<-reference_analysis_data(a)
  paste0('\n# ---- Prepare data and results for RStudio ----\n',
         if(!is.null(a$source_reference)) a$source_reference else code_snapshot(a$data),
         'simple_stats_results <- ',code_literal(output_text),'\n')
}
observeEvent(analysis_calculated(), {
  a<-analysis_calculated()
  if(!is.null(a$test_result) && a$type %in% c('ttest','mann','anova')) a$groupname<-isolate(input$group)
  a<-reference_analysis_data(a)
  output_text <- if(a$type %in% c('describe_selected','describe_all')) descriptive_r_text() else a$text
  cat('\n--- Simple Stats results ---\n',output_text,'\n',sep='')
  code <- analysis_code(a)
  latest_analysis_code(code)
  latest_graph_code(NULL)
  append_generated_code(code)
},ignoreInit=FALSE)
graph_code <- function(a, xname, type, yname=NULL) {
  req(a,xname,type); d<-a$data; req(xname %in% names(d)); x<-d[[xname]]
  if(type=='scatter') {
    req(yname, yname %in% names(d)); y<-d[[yname]];keep<-is.finite(x)&is.finite(y);req(sum(keep)>=2)
    pd<-data.frame(x=x[keep],y=y[keep])
    body<-paste0('ggplot2::ggplot(simple_stats_plot_data, ggplot2::aes(x=x,y=y)) +\n  ggplot2::geom_point(color="#5266cc",size=3,alpha=.8)',if(length(unique(x[keep]))>1) ' +\n  ggplot2::geom_smooth(method="lm",formula=y~x,se=FALSE,color="#ce3939")' else '', ' +\n  ggplot2::labs(x=',code_literal(xname),',y=',code_literal(yname),') + ggplot2::theme_minimal(base_size=14)')
  } else {
    x<-x[is.finite(x)];req(length(x)>=2);pd<-data.frame(value=x)
    body<-switch(type,histogram=paste0('ggplot2::ggplot(simple_stats_plot_data,ggplot2::aes(x=value)) + ggplot2::geom_histogram(bins=10,fill="#6275d9",color="white") + ggplot2::labs(x=',code_literal(xname),',y="Frequency (number of observations)")'),boxplot=paste0('ggplot2::ggplot(simple_stats_plot_data,ggplot2::aes(y=value)) + ggplot2::geom_boxplot(fill="#dce2ff") + ggplot2::labs(x=NULL,y=',code_literal(xname),')'),density=paste0('ggplot2::ggplot(simple_stats_plot_data,ggplot2::aes(x=value)) + ggplot2::geom_density(fill="#dce2ff",color="#5266cc") + ggplot2::labs(x=',code_literal(xname),',y="Density")'))
    req(body);body<-paste0(body,' + ggplot2::theme_minimal(base_size=14)')
  }
  data_expr <- code_literal(pd)
  if(identical(isolate(input$source),'environment')) {
    nm<-isolate(input$environment_dataset);current<-data()
    original<-if(isTruthy(nm) && exists(nm,envir=.GlobalEnv,inherits=FALSE) && !bindingIsActive(nm,.GlobalEnv)) get(nm,envir=.GlobalEnv,inherits=FALSE) else NULL
    if(is.data.frame(original) && identical(current,as.data.frame(original,optional=TRUE)) && identical(a$data,current[,names(a$data),drop=FALSE])) {
      getcol<-function(n) paste0('get(',code_literal(nm),',envir=.GlobalEnv)[[',code_literal(n),']]')
      if(type=='scatter') data_expr<-paste0('local({x <- ',getcol(xname),'; y <- ',getcol(yname),'; keep <- is.finite(x) & is.finite(y); data.frame(x=x[keep],y=y[keep])})')
      else data_expr<-paste0('local({x <- ',getcol(xname),'; data.frame(value=x[is.finite(x)])})')
    }
  }
  paste0('\n# ---- Simple Stats graph ----\n# Uses the selected data; a snapshot is included if needed.\nsimple_stats_plot_data <- ',data_expr,'\nsimple_stats_plot <- ',body,'\nprint(simple_stats_plot)\n')
}
last_graph_code <- reactiveVal('')
record_graph <- function(a,x,type,y=NULL) {
  code<-tryCatch(graph_code(a,x,type,y),error=function(e) NULL)
  if(!is.null(code)) {latest_graph_code(code); if(!identical(code,last_graph_code())) {if(isTRUE(append_generated_code(code))) last_graph_code(code)}}
}
observeEvent(list(input$graph_variable,input$graph_type,input$graph_y),{
  req(identical(input$analysis_kind,'descriptive'),last_descriptive()); record_graph(last_descriptive(),input$graph_variable,input$graph_type,input$graph_y)
},ignoreInit=TRUE)
observeEvent(list(input$measure_variable,input$review_graph,input$review_y),{
  req(identical(input$analysis_kind,'descriptive'),last_descriptive()); record_graph(last_descriptive(),input$measure_variable,input$review_graph,input$review_y)
},ignoreInit=TRUE)

observeEvent(input$run_pairs, {
  result<-pair_calculated();d<-data()
  cat('\n--- Simple Stats pair results ---\n',pair_text(),'\n',sep='')
  for(i in seq_along(result$items)) {
    if(!is.null(result$items[[i]]$error)) next
    xname<-input[[paste0('pair_x_',i)]];yname<-input[[paste0('pair_y_',i)]];method<-input[[paste0('pair_test_',i)]]
    keep<-is.finite(d[[xname]]) & is.finite(d[[yname]])
    a<-list(type=if(method %in% c('pearson','spearman')) 'correlation' else method,data=d[keep,c(xname,yname),drop=FALSE],xname=xname,yname=yname,method=method)
    append_generated_code(paste0('\n# Pair ',i,'\n',analysis_code(a)))
  }
},ignoreInit=TRUE)

output$update_r_status <- renderText(update_r_message())
output$update_r_review_status <- renderText(update_r_message())
output$update_r_graph_status <- renderText(update_r_message())
observeEvent(list(input$update_r_results,input$update_r_review,input$update_r_graph), {
  code<-latest_analysis_code()
  if(is.null(code)) {update_r_message('Run an analysis before updating RStudio.');return()}
  a<-analysis()
  if(a$type %in% c('describe_selected','describe_all','describe')) {
    plot_code<-if(identical(input$main_tabs,'Graph')) tryCatch(graph_code(last_descriptive(),input$graph_variable,input$graph_type,input$graph_y),error=function(e) NULL) else if(identical(input$main_tabs,'Descriptive report')) tryCatch(graph_code(last_descriptive(),input$measure_variable,input$review_graph,input$review_y),error=function(e) NULL) else latest_graph_code()
    if(!is.null(plot_code)) code<-paste0(code,'\n',plot_code)
  }
  tryCatch({
    has_plot <- grepl('simple_stats_plot <-',code,fixed=TRUE)
    old_device <- grDevices::dev.cur()
    if(has_plot) {
      devices <- grDevices::dev.list()
      rstudio_devices <- if(is.null(devices)) integer() else devices[grepl('RStudio',names(devices),ignore.case=TRUE)]
      if(length(rstudio_devices)) grDevices::dev.set(rstudio_devices[1]) else grDevices::dev.new()
      on.exit(if(old_device > 1L && old_device %in% grDevices::dev.list()) grDevices::dev.set(old_device), add=TRUE)
    }
    cat('\n--- Updated Simple Stats results ---\n')
    eval(parse(text=code),envir=new.env(parent=.GlobalEnv))
    update_r_message(if(has_plot) 'Updated RStudio. Open Plots for the graph and Viewer to return to Simple Stats.' else 'Updated the RStudio Console. Choose a graph to send it to Plots.')
  },error=function(e) update_r_message(paste('Could not update RStudio:',conditionMessage(e))))
},ignoreInit=TRUE)
