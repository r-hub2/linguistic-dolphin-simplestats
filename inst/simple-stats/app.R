library(shiny)
library(ggplot2)

ui <- fluidPage(
  title = 'Simple Stats',
  tags$head(tags$style(HTML('body{background:#f4f6fb;color:#24304b;font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",sans-serif;font-size:15px}.container-fluid{max-width:1250px;padding:0 26px}.well{background:white;border:1px solid #e2e8f3;border-radius:18px;box-shadow:0 8px 28px rgba(34,51,94,.05);padding:24px}.btn-primary{background:#5264d7;border:0;border-radius:10px;padding:12px 22px;font-weight:600}.btn-primary:hover{background:#4052be}.title{padding:32px 0 20px}.title h1{font-size:36px;font-weight:750;letter-spacing:-1px}.hint{color:#67758f;line-height:1.5}.form-control{border-radius:9px;border-color:#d8e0ed;box-shadow:none;min-height:40px}.nav-tabs>li>a{border-radius:10px 10px 0 0;font-weight:600;color:#63718b}.nav-tabs>li.active>a{color:#485bcf}.tab-content{background:white;border:1px solid #e2e8f3;border-top:0;border-radius:0 0 16px 16px;padding:4px 22px 24px;min-height:430px}h3{font-size:19px;font-weight:700}pre{background:#f7f9fd;border:1px solid #e5eaf3;border-radius:12px;padding:18px;white-space:pre-wrap;line-height:1.6}textarea.form-control{font-family:monospace;min-height:150px}label{font-weight:600} .radio label{font-weight:400}.steps{display:flex;flex-wrap:wrap;gap:8px}.steps .btn{border-radius:9px;background:#f0f3ff;border:1px solid #dce3fa;color:#3346a3;font-weight:600;padding:10px 12px}summary{cursor:pointer;color:#5264d7;font-weight:600}.analysis-layout{position:relative}.analysis-layout>.row{padding-top:65px}.analysis-layout>.row>.col-sm-8{position:static}.analysis-layout #main_tabs{position:absolute;top:0;left:0;right:0;z-index:2;display:flex;flex-wrap:wrap}.analysis-layout #main_tabs>li{float:none}@media(max-width:767px){.analysis-layout>.row{padding-top:115px}}@media(max-width:420px){.analysis-layout>.row{padding-top:165px}}'))),
  div(class='title',h1('Simple Stats'),p(class='hint','A calmer way to explore your data and understand your results.')),
  div(class='analysis-layout',sidebarLayout(sidebarPanel(width=4,
    h3('1. Choose your data'), radioButtons('source','Data source',c('Try it with sample data'='sample','Type or paste my data'='paste','Upload a CSV or Excel file'='upload','Use a dataset from RStudio'='environment'), selected='sample'),
    conditionalPanel("input.source == 'paste'",p(class='hint','Paste from Excel or type values below. Put names in the first row, with one person per row. Use tabs or commas between columns.'),textAreaInput('pasted','Your data',value='name,group,before,after\nAlex,A,42,45\nSam,A,38,41\nJo,B,40,46\nPat,B,36,41',width='100%',rows=7)),
    conditionalPanel("input.source == 'environment'",p(class='hint','Choose a dataset already in the RStudio Environment. Simple Stats uses a copy; changes in either place do not automatically update the other.'),actionButton('refresh_environment','Refresh dataset list'),uiOutput('environment_data_ui')),
    conditionalPanel("input.source == 'upload'",fileInput('file','Choose CSV or Excel files',multiple=TRUE,accept=c('.csv','.xlsx','.xls')),p(class='hint','Select one or more files together. Choose a dataset below to work with it; choosing new files replaces this list. Switching datasets reloads the original data, so download any prepared data first.'),uiOutput('dataset_ui'),checkboxInput('header','First row contains column names',TRUE),uiOutput('sheet_ui')),
    hr(),h3('Your analysis'),div(class='steps',actionButton('step_descriptive','2. Describe data'),actionButton('step_measures','3. Choose measures'),actionButton('step_inferential','4. Run a test')),p(class='hint','First describe your data, then choose what to report and decide whether to run a test.'),div(style='display:none',radioButtons('analysis_kind','Current analysis',choices=c('Descriptive statistics'='descriptive','Inferential statistics'='inferential'),selected='descriptive')),uiOutput('test_picker'),
    uiOutput('variables'), conditionalPanel("input.analysis_kind == 'inferential' && input.test == 'correlation'",selectInput('cor_chart','Graph type',c('Scatterplot with line of best fit'='line','Scatterplot only'='points'))),
    actionButton('run','Describe',class='btn-primary',width='100%'),p(class='hint',style='margin-top:12px','Your data stays on your computer.')),
    mainPanel(width=8,tabsetPanel(id='main_tabs',
      tabPanel('Results',br(),uiOutput('guidance'),conditionalPanel("(input.test == 'describe_all' || input.test == 'describe_selected')",verbatimTextOutput('descriptive_r_output',placeholder=TRUE),downloadButton('download_descriptive_output','Download results'),br(),br(),actionButton('open_measures_graph','Continue to measures and graph',class='btn-primary')),conditionalPanel("(input.test != 'describe_all' && input.test != 'describe_selected')",verbatimTextOutput('result',placeholder=TRUE),downloadButton('download','Download results')),conditionalPanel("input.analysis_kind == 'inferential' && input.test != ''",br(),br(),actionButton('open_apa','Continue to reporting results',class='btn-primary')), br(), br(), h3('Generated R code'), textOutput('code_status'), br(), actionButton('update_r_results','Update RStudio results and plot',class='btn-primary'), p(class='hint','Runs the latest results and graph in RStudio. Choose Plots to see the graph and Viewer to return here.'), textOutput('update_r_status'), p(class='hint','The generated script includes a snapshot of the data used. Save and share it only when appropriate.'), h3('Use this in RStudio'), p(class='hint','Add code for the data and results to the RStudio script. Run it yourself after stopping Simple Stats; it creates objects named simple_stats_data and simple_stats_results.'), actionButton('send_to_r','Add data and results code'), textOutput('sync_status')),
      tabPanel('Tables',br(),h3('Descriptive statistics table'),p(class='hint','Run Describe to create a table for your selected variables.'),tableOutput('all_descriptive_table'),actionButton('send_table_to_r','Add table code to R script',class='btn-primary'),p(class='hint','Adds code to create and view the table. Stop Simple Stats, then run the code in RStudio.'),textOutput('table_to_r_status'),br(),downloadButton('download_all_descriptive','Download table (CSV)'),downloadButton('download_descriptive_table_html','Download stamped table (HTML)')),
      tabPanel('Descriptive report',br(),h3('Your descriptive report'),p(class='hint','First choose Descriptive statistics, select a variable and show your results. Read the report and inspect the graph before deciding whether to run an inferential test.'),verbatimTextOutput('saved_descriptive_text',placeholder=TRUE),h3('3. Choose measures to report'),uiOutput('measure_variable_picker'),p(class='hint','After reviewing the distribution and graph, choose the measures you consider appropriate. You can select more than one.'),checkboxGroupInput('chosen_centre','Measures of central tendency',choices=c('Mean'='mean','Median'='median','Mode'='mode'),selected=c('mean','median','mode')),checkboxGroupInput('chosen_spread','Measures of spread',choices=c('Standard deviation'='sd','Range (minimum to maximum)'='range','Interquartile range'='iqr'),selected=c('sd','range','iqr')),checkboxGroupInput('chosen_shape','Distribution',choices=c('Skewness'='skew'),selected='skew'),verbatimTextOutput('selected_measures',placeholder=TRUE),downloadButton('download_descriptive','Download selected measures'),hr(),h3('Choose a graph'),p(class='hint','Choose a variable to inspect before choosing an inferential test.'),uiOutput('review_variable_picker'),selectInput('review_graph','Graph type',choices=c('Histogram'='histogram','Boxplot'='boxplot','Density curve'='density','Scatterplot (choose X and Y)'='scatter')),conditionalPanel("input.review_graph == 'scatter'",uiOutput('review_y_picker')),p(class='hint','For a histogram, the vertical axis shows how many observations fall in each range. To plot one variable against another, choose Scatterplot.'),plotOutput('review_plot',height='320px'),br(),downloadButton('download_review_graph','Download graph (PNG)'),br(),br(),actionButton('update_r_review','Update RStudio results and plot'),p(class='hint','Updates the Console and Plots. Select Viewer to return to Simple Stats.'),textOutput('update_r_review_status'),br(),actionButton('continue_inference','Continue to inferential statistics',class='btn-primary'),uiOutput('inferential_options')), 
      tabPanel('Reporting results',br(),h3('Reporting results'),p(class='hint','Run an analysis to create a draft. Check the assumptions, variable names and interpretation against your handbook.'),verbatimTextOutput('apa_report',placeholder=TRUE),downloadButton('download_apa','Download write-up'),hr(),h3('Your statistics report'),checkboxGroupInput('report_sections','Choose what to include',choices=c('Measures of central tendency'='central','Measures of spread'='spread','Analysis results'='analysis'),selected=c('central','spread','analysis')),p(class='hint','Run an analysis first. This report uses the observations included in that analysis. Review the test assumptions and your handbook before submitting.'),verbatimTextOutput('report',placeholder=TRUE),downloadButton('download_report','Download report')),
      tabPanel('Graph',br(),h3('Choose a graph'),p(class='hint','Choose a variable and graph to explore your descriptive results. You can also find this graph after your measures in the Descriptive report.'),conditionalPanel("input.analysis_kind == 'descriptive'",uiOutput('graph_variable_picker'),selectInput('graph_type','Graph type',choices=c('Histogram'='histogram','Boxplot'='boxplot','Density curve'='density','Scatterplot (choose X and Y)'='scatter')),conditionalPanel("input.graph_type == 'scatter'",uiOutput('graph_y_picker')),p(class='hint','For a histogram, the vertical axis shows how many observations fall in each range. To plot one variable against another, choose Scatterplot.'),plotOutput('descriptive_graph',height='420px'),br(),downloadButton('download_descriptive_graph','Download graph (PNG)')),conditionalPanel("input.analysis_kind == 'inferential'",plotOutput('plot',height='420px'),br(),downloadButton('download_inference_graph','Download graph (PNG)')),p(class='hint','Graphs show the observations included in the analysis.'),actionButton('update_r_graph','Update RStudio results and plot'),p(class='hint','Updates the Console and Plots. Select Viewer to return to Simple Stats.'),textOutput('update_r_graph_status')),
      tabPanel('Data tools',br(),tabsetPanel(tabPanel('Your data',br(),textOutput('data_info'),tableOutput('preview'),downloadButton('download_preview_html','Download preview table (HTML)')),tabPanel('Prepare data',br(),h3('Sort rows'),p(class='hint','Sort the working data to find the highest or lowest values. Missing values appear last.'),uiOutput('sort_fields'),actionButton('apply_sort','Sort data'),hr(),h3('Filter rows'),p(class='hint','Filters apply to the current working data. Missing values are excluded from a filter. Reset restores the file as originally loaded.'),uiOutput('filter_fields'),actionButton('apply_filter','Apply filter'),actionButton('reset_data','Reset to original data'),textOutput('prepare_status'),hr(),h3('Create a score'),p(class='hint','Choose numeric columns and a calculation. Existing columns cannot be overwritten; missing values produce a missing score.'),uiOutput('score_fields'),actionButton('make_score','Create new column'),br(),br(),downloadButton('download_data','Download working data (CSV)')),tabPanel('Grouped summaries',br(),h3('Summarise by group'),p(class='hint','Shows summaries for the current working data; missing group labels are excluded. Choose your own measures to report.'),uiOutput('group_summary_fields'),tableOutput('group_summary_table'),downloadButton('download_groups','Download group summaries (CSV)'),downloadButton('download_group_table_html','Download stamped table (HTML)')),tabPanel('Correlation matrix',br(),h3('Correlation matrix'),p(class='hint','Each pair uses observations complete for that pair. Select Pearson or Spearman yourself. P-values are approximate for Spearman.'),uiOutput('matrix_fields'),actionButton('run_matrix','Calculate matrix'),verbatimTextOutput('matrix_text'),downloadButton('download_matrix','Download matrix (CSV)'),downloadButton('download_matrix_html','Download stamped tables (HTML)')))),
      tabPanel('Help',br(),tabsetPanel(tabPanel('Practical guide',br(),h3('Using Simple Stats for your practicals'),p('Start by uploading your practical’s CSV or Excel dataset, or paste data from a spreadsheet. Each row should represent one observation.'),p('Descriptive statistics and distributions: select the variables you want to describe to see the mean, median, standard deviation, range and skewness. Choose a histogram, boxplot or density curve.'),p('Correlations: select two numeric variables and choose Pearson or Spearman as directed by your handbook. Use the scatterplot to explore the relationship.'),p('Group comparisons: choose a t-test for two independent groups, a paired test for two measurements from the same people, or ANOVA for three or more independent groups.'),p('The Your data tab helps you check your columns. You can upload an R script under R code to read it, and send analysis data and results to RStudio from the Results tab.'),p(class='hint','Use Prepare data to filter and create scores, Grouped summaries to compare descriptive statistics, and Correlation matrix for several variables. Check your handbook for the appropriate choices.')) ,tabPanel('Help choosing',br(),h3('Which analysis?'),p('Describe: summarise your chosen numeric variables.'),p('Correlation: explore whether two numeric measurements move together.'),p('Two separate groups: compare a numeric outcome across two independent groups, such as two different classes.'),p('Same people: compare two measurements from the same people, with one person per row.'),p('ANOVA: compare a numeric outcome across three or more independent groups.'),p('A small p-value is evidence against the test’s null hypothesis; it does not measure the size or importance of an effect. Check your course guidance and the assumptions for your chosen test.'))))
    ))))
)

server <- function(input,output,session){
  format_reporting_p <- function(p) {
    if(is.null(p) || length(p)!=1 || !is.finite(p)) return('p-value unavailable')
    if(p < .001) return('p < .001')
    digits<-if(p < .01 || (p >= .045 && p < .055)) 3 else 2
    paste0('p = ',sub('^0','',sprintf(paste0('%.',digits,'f'),p)))
  }
  format_test_output <- function(text, p) {
    # Keep the R statistic and replace only the printed p-value with reporting format.
    sub('p-value[[:space:]]*[=<][[:space:]]*[^,[:space:]]+',format_reporting_p(p),text,perl=TRUE)
  }
  format_p_matrix <- function(x) { y <- vapply(as.vector(x), function(p) if(is.na(p)) '—' else format_reporting_p(p), character(1)); matrix(y,nrow=nrow(x),dimnames=dimnames(x)) }
  effect_size <- function(type, x, y=NULL, group=NULL, test=NULL, method=NULL) {
    val<-NA_real_;label<-'';detail<-''
    if(type=='correlation') {val<-unname(test$estimate);label<-if(method=='pearson') 'Pearson r' else 'Spearman rho';detail<-'Correlation coefficient (effect size).'}
    if(type=='paired') {delta<-x-y;denom<-sd(delta);if(is.finite(denom)&&denom>0)val<-mean(delta)/denom;label<-"Cohen's d_z";detail<-'Mean paired difference divided by SD of paired differences (first variable minus second).'}
    if(type=='ttest') {lev<-levels(group);a<-x[group==lev[1]];b<-x[group==lev[2]];pooled<-sqrt(((length(a)-1)*var(a)+(length(b)-1)*var(b))/(length(a)+length(b)-2));if(is.finite(pooled)&&pooled>0)val<-(mean(a)-mean(b))/pooled;label<-"Cohen's d (pooled SD)";detail<-paste0('First group (',lev[1],') minus second (',lev[2],'); pooled SD. The test itself is Welch’s t-test.')}
    if(type=='anova') {tab<-summary(test)[[1]];ss<-tab[['Sum Sq']];if(length(ss)>=2&&is.finite(sum(ss))&&sum(ss)>0)val<-ss[1]/sum(ss);label<-'Eta squared';detail<-'Between-group sum of squares divided by total sum of squares.'}
    if(type=='mann') {lev<-levels(group);a<-x[group==lev[1]];b<-x[group==lev[2]];u<-sum(rank(c(a,b),ties.method='average')[seq_along(a)])-length(a)*(length(a)+1)/2;val<-2*u/(length(a)*length(b))-1;label<-'Rank-biserial correlation (rᵣᵦ)';detail<-paste0('Positive means ',lev[1],' tends to have higher values than ',lev[2],'; ties count equally.')}
    if(type=='wilcoxon') {delta<-x-y;delta<-delta[delta!=0];if(length(delta)){ranks<-rank(abs(delta),ties.method='average');val<-(sum(ranks[delta>0])-sum(ranks[delta<0]))/sum(ranks)};label<-'Matched-pairs rank-biserial correlation (rᵣᵦ)';detail<-'Based on signed ranks of first minus second; zero differences are excluded.'}
    if(!nzchar(label))return(NULL)
    list(label=label,value=val,detail=detail)
  }
  effect_size_text <- function(e) {if(is.null(e))return('');paste0('Effect size: ',e$label,' = ',if(is.finite(e$value)) sprintf('%.2f',e$value) else 'not defined','\n',e$detail)}
  sample_data <- data.frame(participant=1:16, group=rep(c('Group A','Group B'),each=8), before=c(42,38,45,39,44,41,37,43,40,36,42,38,41,39,35,40), after=c(45,41,48,42,47,44,39,46,46,41,47,43,46,44,40,45))
  environment_datasets <- reactive({
    input$refresh_environment; req(identical(input$source,'environment'))
    nms<-ls(envir=.GlobalEnv,all.names=FALSE)
    nms[vapply(nms,function(nm) {
      if(bindingIsActive(nm,.GlobalEnv)) return(FALSE)
      value<-tryCatch(get(nm,envir=.GlobalEnv,inherits=FALSE),error=function(e) NULL)
      is.data.frame(value)
    },logical(1))]
  })
  output$environment_data_ui <- renderUI({
    nms<-environment_datasets()
    if(!length(nms)) return(p('No datasets found in the RStudio Environment. Import a dataset in RStudio before opening Simple Stats.'))
    current<-isolate(input$environment_dataset)
    selectInput('environment_dataset','Choose an RStudio dataset',choices=c('Select a dataset'='',stats::setNames(nms,nms)),selected=if(!is.null(current) && current %in% nms) current else '',selectize=FALSE)
  })
  output$dataset_ui <- renderUI({
    files <- input$file; req(files, nrow(files)>0)
    if(nrow(files)>1) selectInput('selected_file','Choose the dataset to analyse',choices=stats::setNames(as.character(seq_len(nrow(files))),make.unique(files$name)),selected='1',selectize=FALSE)
    else p(paste('Selected dataset:',files$name[1]))
  })
  selected_upload <- reactive({
    files<-input$file;req(files,nrow(files)>0)
    idx<-if(nrow(files)==1) 1L else suppressWarnings(as.integer(input$selected_file))
    if(length(idx)!=1 || is.na(idx) || idx<1 || idx>nrow(files)) idx<-1L
    files[idx,,drop=FALSE]
  })
  output$sheet_ui <- renderUI({f<-selected_upload();if(grepl('\\.xlsx?$',f$name,ignore.case=TRUE)){validate(need(requireNamespace('readxl',quietly=TRUE),'Excel support requires the readxl package.'));selectInput('sheet','Excel sheet',readxl::excel_sheets(f$datapath))}})
  raw_data <- reactive({
    if(input$source=='sample') return(sample_data)
    if(input$source=='environment') {
      nms<-environment_datasets();nm<-input$environment_dataset
      validate(need(isTruthy(nm) && nm %in% nms,'Choose a dataset from the RStudio Environment.'))
      obj<-get(nm,envir=.GlobalEnv,inherits=FALSE)
      validate(need(is.data.frame(obj),'The selected object is no longer a dataset. Refresh the list.'))
      return(as.data.frame(obj,optional=TRUE))
    }
    if(input$source=='paste') {
      req(input$pasted)
      return(tryCatch({
        lines <- strsplit(trimws(input$pasted), '\n', fixed=TRUE)[[1]]
        validate(need(length(lines)>=2,'Add column names and at least one row of data.'))
        sep <- if(grepl('\t', lines[1], fixed=TRUE)) '\t' else ','
        read.table(text=input$pasted,header=TRUE,sep=sep,check.names=FALSE,stringsAsFactors=FALSE,quote='\"',fill=FALSE)
      },error=function(e) {if(inherits(e,'shiny.silent.error')) stop(e); validate(need(FALSE,paste('Check that every row has the same number of values:',conditionMessage(e))))}))
    }
    f<-selected_upload()
    tryCatch({if(grepl('\\.csv$',f$name,ignore.case=TRUE)) read.csv(f$datapath,header=input$header,check.names=FALSE,stringsAsFactors=FALSE) else {sheets<-readxl::excel_sheets(f$datapath);sheet<-input$sheet;if(is.null(sheet)||!sheet %in% sheets) sheet<-sheets[1];as.data.frame(readxl::read_excel(f$datapath,sheet=sheet,col_names=input$header,.name_repair='unique'))}}, error=function(e) validate(need(FALSE,paste('Could not open this file:',e$message))))
  })
  working <- reactiveVal(NULL)
  data_revision <- reactiveVal(0L)
  observeEvent(raw_data(), {working(raw_data()); data_revision(isolate(data_revision())+1L); prepare_status('New data loaded. Any previous filters or scores were cleared.')}, ignoreNULL=FALSE, priority=100)
  data <- reactive({req(working()); working()})
  prepare_status <- reactiveVal('')
  output$prepare_status <- renderText(prepare_status())
  output$sort_fields <- renderUI({d<-data(); tagList(selectInput('sort_col','Sort by column',names(d)),selectInput('sort_direction','Order',c('Lowest to highest'='ascending','Highest to lowest'='descending')))})
  observeEvent(input$apply_sort,{
    d<-data(); req(input$sort_col); if(!input$sort_col %in% names(d)){prepare_status('Choose a column from the current data.');return()}
    v<-d[[input$sort_col]]; idx<-order(v,decreasing=identical(input$sort_direction,'descending'),na.last=TRUE); working(d[idx,,drop=FALSE]);data_revision(isolate(data_revision())+1L);prepare_status(paste('Sorted by',input$sort_col,if(input$sort_direction=='descending') 'from highest to lowest.' else 'from lowest to highest.','Open Your data to see the first rows. Run the analysis again.'))
  })
  output$filter_fields <- renderUI({d<-data(); tagList(selectInput('filter_col','Column',names(d)),selectInput('filter_op','Keep rows where',c('equals'='eq','does not equal'='ne','less than'='lt','less than or equal to'='le','greater than'='gt','greater than or equal to'='ge')),textInput('filter_value','Value to compare'))})
  observeEvent(input$apply_filter, {
    d<-data(); req(input$filter_col); v<-d[[input$filter_col]]; val<-input$filter_value
    if(is.numeric(v)) {target<-suppressWarnings(as.numeric(val)); if(length(target)!=1 || !is.finite(target)){prepare_status('Enter a valid number for this numeric column.'); return()}} else {if(!input$filter_op %in% c('eq','ne')) {prepare_status('For text columns choose equals or does not equal.'); return()}; v<-as.character(v); target<-val}
    keep<-switch(input$filter_op,eq=v==target,ne=v!=target,lt=v<target,le=v<=target,gt=v>target,ge=v>=target); keep[is.na(keep)]<-FALSE
    d<-d[keep,,drop=FALSE]; working(d); data_revision(isolate(data_revision())+1L); prepare_status(paste('Filter applied:',nrow(d),'rows remain. Run your analysis again to use these rows.'))
  })
  observeEvent(input$reset_data,{working(raw_data());data_revision(isolate(data_revision())+1L);prepare_status('Original data restored. Run your analysis again.')})
  output$score_fields <- renderUI({d<-data(); nums<-names(d)[vapply(d,is.numeric,logical(1))]; tagList(textInput('score_name','New column name'),selectInput('score_method','Calculation',c('Sum selected columns'='sum','Average selected columns'='mean','Reverse a score (minimum + maximum − value)'='reverse','Standardise to z-scores'='z')),selectizeInput('score_cols','Numeric column(s)',nums,multiple=TRUE),conditionalPanel("input.score_method == 'reverse'",numericInput('score_min','Minimum possible value',0),numericInput('score_max','Maximum possible value',4)))})
  observeEvent(input$make_score,{
    d<-data(); nm<-trimws(input$score_name); cols<-input$score_cols; method<-input$score_method
    if(!nzchar(nm) || nm %in% names(d)){prepare_status('Enter a new, unused column name.');return()}
    if(!length(cols) || !all(cols %in% names(d)) || !all(vapply(d[cols],is.numeric,logical(1)))){prepare_status('Select at least one numeric column.');return()}
    if(method %in% c('reverse','z') && length(cols)!=1){prepare_status('Choose exactly one column for reverse coding or z-scores.');return()}
    m<-as.matrix(d[cols]); m[!is.finite(m)]<-NA_real_
    if(method=='sum') result<-rowSums(m,na.rm=FALSE) else if(method=='mean') result<-rowMeans(m,na.rm=FALSE) else if(method=='reverse') {if(!is.finite(input$score_min)||!is.finite(input$score_max)||input$score_min>=input$score_max){prepare_status('Set a valid minimum and maximum.');return()}; if(any(m<input$score_min | m>input$score_max,na.rm=TRUE)){prepare_status('Some values are outside the specified scale. Check the limits and data.');return()};result<-input$score_min+input$score_max-m[,1]} else {v<-m[,1]; sdv<-sd(v,na.rm=TRUE); if(!is.finite(sdv)||sdv==0){prepare_status('Z-scores need at least two different valid values.');return()};result<-(v-mean(v,na.rm=TRUE))/sdv}
    d[[nm]]<-result; working(d);data_revision(isolate(data_revision())+1L);prepare_status(paste('Created',nm,'. Run your analysis again to use it.'))
  })
  write_stamped_tables <- function(file, title, tables) {
    esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
    make_table <- function(d) {
      d <- as.data.frame(d, check.names=FALSE, stringsAsFactors=FALSE)
      d[] <- lapply(d, function(col) { if(is.numeric(col)) col <- ifelse(is.na(col), '—', format(round(col, 3), trim=TRUE, scientific=FALSE)); col[is.na(col)] <- '—'; as.character(col) })
      header <- paste0('<th>',esc(names(d)),'</th>',collapse='')
      rows <- if(nrow(d)) vapply(seq_len(nrow(d)), function(i) paste0('<tr>',paste0('<td>',esc(unlist(d[i,,drop=FALSE],use.names=FALSE)),'</td>',collapse=''),'</tr>'), character(1)) else character()
      paste0('<table><thead><tr>',header,'</tr></thead><tbody>',paste(rows,collapse=''),'</tbody></table>')
    }
    sections <- vapply(seq_along(tables), function(i) paste0('<h2>',esc(names(tables)[i]),'</h2>',make_table(tables[[i]])), character(1))
    doc <- paste0('<!doctype html><html><head><meta charset="utf-8"><title>',esc(title),'</title><style>body{font-family:Arial,sans-serif;color:#24304b;padding:32px}table{border-collapse:collapse;width:100%;margin-bottom:24px}th,td{padding:8px;border-bottom:1px solid #dce2ec;text-align:left}th{background:#f1f3ff}footer{text-align:right;font-size:12px;color:#67758f;margin-top:24px}@media print{body{padding:0}}</style></head><body><h1>',esc(title),'</h1>',paste(sections,collapse=''),'<footer>Made by simple-stats.co.uk</footer></body></html>')
    writeLines(doc,file,useBytes=TRUE)
  }
  output$download_preview_html <- downloadHandler(filename=function() 'simple-stats-data-preview.html', content=function(file) write_stamped_tables(file,'Data preview',list('First 10 rows'=head(data(),10))), contentType='text/html')
  output$download_descriptive_table_html <- downloadHandler(filename=function() 'simple-stats-descriptive-table.html', content=function(file) write_stamped_tables(file,'Descriptive statistics',list('Descriptive statistics'=all_descriptive())), contentType='text/html')
  output$download_group_table_html <- downloadHandler(filename=function() 'simple-stats-grouped-summary.html', content=function(file) write_stamped_tables(file,'Grouped summaries',list('Grouped summaries'=group_summary())), contentType='text/html')
  output$download_matrix_html <- downloadHandler(filename=function() 'simple-stats-correlation-matrix.html', content=function(file) {
    m<-matrix_result(); matrix_table <- function(x) data.frame(Variable=rownames(x),x,check.names=FALSE,row.names=NULL)
    write_stamped_tables(file,paste(toupper(m$method),'correlation matrix'),list('Correlations'=matrix_table(m$r),'P-values'=matrix_table(format_p_matrix(m$p)),'Complete pairs'=matrix_table(m$n)))
  }, contentType='text/html')
  output$download_data <- downloadHandler(filename=function() 'simple-stats-working-data.csv',content=function(file) write.csv(data(),file,row.names=FALSE,na=''))
  output$group_summary_fields <- renderUI({d<-data();nums<-names(d)[vapply(d,is.numeric,logical(1))];req(length(nums));tagList(selectInput('summary_group','Group column',names(d),selected=if('group' %in% names(d)) 'group' else names(d)[1]),selectInput('summary_value','Numeric column',nums))})
  group_summary <- reactive({d<-data(); req(input$summary_group,input$summary_value);g<-as.character(d[[input$summary_group]]);v<-d[[input$summary_value]];validate(need(is.numeric(v),'Choose a numeric column.'));keep<-!is.na(g)&nzchar(trimws(g));g<-g[keep];v<-v[keep];validate(need(length(g)>0,'There are no non-missing groups.'));groups<-unique(g);do.call(rbind,lapply(groups,function(label){x<-v[g==label];valid<-x[is.finite(x)];n<-length(valid);data.frame(group=label,valid_n=n,missing_n=length(x)-n,mean=if(n) mean(valid) else NA_real_,sd=if(n>1) sd(valid) else NA_real_,median=if(n) median(valid) else NA_real_,min=if(n) min(valid) else NA_real_,max=if(n) max(valid) else NA_real_,range=if(n) diff(range(valid)) else NA_real_,IQR=if(n) IQR(valid) else NA_real_,check.names=FALSE)}))})
  output$group_summary_table <- renderTable(group_summary(),digits=2,na='—')
  output$download_groups <- downloadHandler(filename=function() 'simple-stats-group-summaries.csv',content=function(file) write.csv(group_summary(),file,row.names=FALSE,na=''))
  output$matrix_fields <- renderUI({d<-data();nums<-names(d)[vapply(d,is.numeric,logical(1))]; tagList(selectizeInput('matrix_vars','Choose numeric variables',nums,multiple=TRUE),selectInput('matrix_method','Method',c('Pearson'='pearson','Spearman'='spearman')))})
  matrix_calculated <- eventReactive(input$run_matrix,{
    d<-data(); vars<-input$matrix_vars;validate(need(length(vars)>=2,'Choose at least two numeric variables.'));validate(need(all(vars %in% names(d))&&all(vapply(d[vars],is.numeric,logical(1))),'Choose numeric variables from the current data.')); k<-length(vars);mat<-matrix(NA_real_,k,k,dimnames=list(vars,vars));ps<-mat;ns<-mat
    for(i in seq_len(k)) for(j in seq_len(k)){x<-d[[vars[i]]];y<-d[[vars[j]]];keep<-is.finite(x)&is.finite(y);ns[i,j]<-sum(keep); if(i==j){if(sum(keep)>=2 && sd(x[keep])>0)mat[i,j]<-1;next};if(sum(keep)<3 || sd(x[keep])==0 || sd(y[keep])==0) next;z<-tryCatch(suppressWarnings(cor.test(x[keep],y[keep],method=input$matrix_method,exact=FALSE)),error=function(e) NULL);if(!is.null(z)){mat[i,j]<-unname(z$estimate);ps[i,j]<-z$p.value}}
    list(r=mat,p=ps,n=ns,method=input$matrix_method,revision=isolate(data_revision()))
  },ignoreInit=TRUE)
  matrix_result <- reactive({m<-matrix_calculated();validate(need(identical(m$revision,data_revision()),'Your working data changed. Calculate the matrix again.'));m})
  output$matrix_text<-renderText({m<-matrix_result();paste(toupper(m$method),'CORRELATIONS\n',paste(capture.output(print(round(m$r,3),na.print='—')),collapse='\n'),'\n\nP-VALUES\n',paste(capture.output(print(format_p_matrix(m$p),quote=FALSE)),collapse='\n'),'\n\nCOMPLETE PAIRS\n',paste(capture.output(print(m$n)),collapse='\n'),'\n\nEach pair uses its own complete rows. P-values are unadjusted.')})
  output$download_matrix<-downloadHandler(filename=function() 'simple-stats-correlations.csv',content=function(file){m<-matrix_result();pairs<-which(upper.tri(m$r),arr.ind=TRUE);out<-data.frame(variable_1=rownames(m$r)[pairs[,1]],variable_2=colnames(m$r)[pairs[,2]],method=m$method,n=m$n[pairs],correlation=m$r[pairs],p_value=m$p[pairs]);write.csv(out,file,row.names=FALSE,na='')})
  output$data_info <- renderText({d<-data(); paste(nrow(d),'rows and',ncol(d),'columns. Showing up to the first 10 rows.')})
  output$preview <- renderTable(head(data(),10),rownames=FALSE)
  observeEvent(input$run,{if(identical(input$analysis_kind,'descriptive')) updateTabsetPanel(session,'main_tabs',selected='Results')},ignoreInit=TRUE)
  observeEvent(input$step_descriptive,{updateRadioButtons(session,'analysis_kind',selected='descriptive');updateTabsetPanel(session,'main_tabs',selected='Results')})
  observeEvent(input$open_measures_graph,{updateRadioButtons(session,'analysis_kind',selected='descriptive');updateTabsetPanel(session,'main_tabs',selected='Descriptive report')})
  observeEvent(input$step_measures,{updateRadioButtons(session,'analysis_kind',selected='descriptive');updateTabsetPanel(session,'main_tabs',selected='Descriptive report')})
  observeEvent(input$open_apa,{updateTabsetPanel(session,'main_tabs',selected='Reporting results')})
  observeEvent(input$step_inferential,{updateRadioButtons(session,'analysis_kind',selected='inferential');updateTabsetPanel(session,'main_tabs',selected='Descriptive report')})
  output$test_picker <- renderUI({
    if(identical(input$analysis_kind,'inferential')) return(NULL); div(style='display:none',selectInput('test','Descriptive analysis',choices=c('Selected variables'='describe_selected'),selected='describe_selected'))
  })
  output$inferential_options <- renderUI({
    if(!identical(input$analysis_kind,'inferential')) return(NULL)
    tagList(h3('4. Choose an inferential test'),selectInput('test','Choose a test',choices=c('Select a test'='', 'Correlation (Pearson or Spearman)'='correlation','Independent-samples t-test'='ttest','Paired-samples t-test'='paired','One-way ANOVA'='anova','Mann–Whitney U'='mann','Wilcoxon signed-rank'='wilcoxon'),selected='',selectize=FALSE),conditionalPanel("input.test == 'correlation'",selectInput('method','Choose Pearson or Spearman',c('Select a correlation'='', 'Pearson’s correlation'='pearson','Spearman’s correlation'='spearman'),selected='',selectize=FALSE)),p(class='hint','Choose your test here, then select the variables on the left. Finally, return here and select Run test.'),actionButton('run_inferential','Run test',class='btn-primary'),textOutput('inferential_status'),div(class='well',h3('Choosing a test'),p('Correlation: explore an association between two numeric variables. Choose Pearson or Spearman after considering your data and the assumptions.'),p('Independent-samples t-test: compare means for two separate groups.'),p('Paired-samples t-test: compare two measurements from the same people.'),p('One-way ANOVA: compare means across three or more independent groups.'),p('Mann–Whitney U: compare two independent groups using ranks.'),p('Wilcoxon signed-rank: compare two paired measurements using signed ranks.'),p(class='hint','Your study design, measurement level, distribution and each test’s assumptions all matter. You choose the test.')),hr(),h3('Or analyse several pairs'),p(class='hint','Choose each pair and test separately. P-values are unadjusted for multiple testing.'),numericInput('pairs_count','Number of pairs',value=2,min=1,max=6,step=1),uiOutput('pairs_fields'),actionButton('run_pairs','Run all selected pairs',class='btn-primary'),verbatimTextOutput('pairs_text'),downloadButton('download_pairs','Download pair results'))
  })
  output$pairs_fields <- renderUI({
    d<-data();nums<-names(d)[vapply(d,is.numeric,logical(1))];n<-suppressWarnings(as.integer(input$pairs_count));validate(need(length(nums)>=2,'At least two numeric variables are required.'));validate(need(length(n)==1&&!is.na(n)&&n>=1&&n<=6,'Choose between 1 and 6 pairs.'))
    tagList(lapply(seq_len(n),function(i) div(class='well',h4(paste('Pair',i)),selectInput(paste0('pair_x_',i),'First variable',choices=c('Select a variable'='',stats::setNames(nums,nums)),selected='',selectize=FALSE),selectInput(paste0('pair_y_',i),'Second variable',choices=c('Select a variable'='',stats::setNames(nums,nums)),selected='',selectize=FALSE),selectInput(paste0('pair_test_',i),'Test for this pair',choices=c('Choose a test'='', 'Pearson correlation'='pearson','Spearman correlation'='spearman','Paired-samples t-test'='paired','Wilcoxon signed-rank'='wilcoxon'),selected='',selectize=FALSE))))
  })
  pair_calculated <- eventReactive(input$run_pairs,{
    d<-data();n<-suppressWarnings(as.integer(input$pairs_count));validate(need(length(n)==1&&!is.na(n)&&n>=1&&n<=6,'Choose between 1 and 6 pairs.'))
    items<-lapply(seq_len(n),function(i){xname<-input[[paste0('pair_x_',i)]];yname<-input[[paste0('pair_y_',i)]];method<-input[[paste0('pair_test_',i)]]
      if(!isTruthy(xname)||!isTruthy(yname)||!isTruthy(method)) return(list(label=paste0('Pair ',i),error='Choose two variables and a test.'))
      label<-paste0('Pair ',i,': ',xname,' and ',yname,' — ',switch(method,pearson='Pearson correlation',spearman='Spearman correlation',paired='paired-samples t-test',wilcoxon='Wilcoxon signed-rank'))
      if(identical(xname,yname)) return(list(label=label,error='Choose two different variables.'))
      if(!all(c(xname,yname)%in%names(d)))return(list(label=label,error='Selected variables are no longer available.'))
      x<-d[[xname]];y<-d[[yname]];valid<-is.finite(x)&is.finite(y);nv<-sum(valid);if(nv<3)return(list(label=label,error='At least three complete pairs are required.'))
      result<-tryCatch({if(method %in% c('pearson','spearman')) suppressWarnings(cor.test(x[valid],y[valid],method=method,exact=FALSE)) else if(method=='paired') t.test(x[valid],y[valid],paired=TRUE) else suppressWarnings(wilcox.test(x[valid],y[valid],paired=TRUE,exact=FALSE))},error=function(e)e)
      if(inherits(result,'error'))return(list(label=label,error=conditionMessage(result)))
      if(!is.finite(result$p.value))return(list(label=label,error='This test could not calculate a p-value for these data.'))
      effect<-effect_size(if(method %in% c('pearson','spearman')) 'correlation' else method,x[valid],y[valid],test=result,method=method)
      list(label=label,n=nv,excluded=sum(!valid),output=paste0(effect_size_text(effect),'\n\n','Reporting format: ',format_reporting_p(result$p.value),'\n\nR output:\n',format_test_output(paste(capture.output(print(result)),collapse='\n'),result$p.value)))
    })
    list(items=items,revision=isolate(data_revision()))
  },ignoreInit=TRUE)
  pair_text <- reactive({a<-pair_calculated();validate(need(identical(a$revision,data_revision()),'The data changed. Run the selected pairs again.'));paste(c(vapply(a$items,function(x) if(!is.null(x$error)) paste(x$label,x$error,sep='\n') else paste0(x$label,'\nComplete pairs: ',x$n,'; excluded rows: ',x$excluded,'\n',x$output),character(1)),'P-values are unadjusted for multiple testing. Check your course guidance.'),collapse='\n\n')})
  output$pairs_text <- renderText(pair_text())
  output$download_pairs <- downloadHandler(filename=function() 'simple-stats-pair-results.txt',content=function(file) writeLines(pair_text(),file,useBytes=TRUE))
  output$variables <- renderUI({req(input$test); d<-data(); nums<-names(d)[vapply(d,is.numeric,logical(1))]; all<-names(d); tagList(
    if(!length(nums)) p('No numeric columns found. Check your file and column headings.') else if(input$test=='describe_selected') selectizeInput('describe_vars','Select the variables you would like to describe',nums,multiple=TRUE,options=list(placeholder='Select one or more variables')) else if(input$test!='describe_all') selectInput('x',if(input$test %in% c('correlation','paired','wilcoxon')) 'First numeric variable' else 'Numeric variable',nums,selected=nums[1]),
    if(input$test %in% c('correlation','paired','wilcoxon') && length(nums)) selectInput('y','Second numeric variable',nums,selected=if(length(nums)>1) nums[2] else nums[1]),
    if(input$test %in% c('ttest','anova','mann')) selectInput('group','Group variable',all,selected=if('group' %in% all) 'group' else all[1])
  )})
  output$guidance <- renderUI({req(input$test); msgs<-c(describe='Summarises the values you selected.',describe_selected='Summarises only the numeric variables you choose. Missing and non-finite values are excluded for each variable.',describe_all='Summarises every numeric column separately. Missing and non-finite values are excluded for each column.',correlation='Tests association, not whether one variable causes the other.',ttest='Uses Welch’s independent-samples t-test. Each row should represent a different person or observation.',paired='Pairs values from the same row. Each row should represent the same person or observation at both times.',anova='Compares group means. A significant result does not identify which groups differ.',mann='Compares two independent groups using ranks. R reports W; the equivalent U depends on group order.',wilcoxon='Compares paired measurements using signed ranks. Each row should contain both measurements for the same person.'); div(class='well',msgs[[input$test]])})
  all_descriptive_calculated <- eventReactive(input$run,{
    req(input$test %in% c('describe_all','describe_selected'));d<-data();available<-names(d)[vapply(d,is.numeric,logical(1))];cols<-if(input$test=='describe_selected') input$describe_vars else available;validate(need(length(cols)>0,'Choose at least one numeric variable.'));validate(need(all(cols %in% available),'Choose numeric variables from the current data.'))
    table_result <- do.call(rbind,lapply(cols,function(nm){v<-d[[nm]];x<-v[is.finite(v)];n<-length(x); sk<-if(n>=3 && sd(x)>0) mean((x-mean(x))^3)/(mean((x-mean(x))^2)^(3/2))*((n-1)/n)^(3/2) else NA_real_;data.frame(Variable=nm,N=n,Excluded=length(v)-n,Mean=if(n) mean(x) else NA_real_,SD=if(n>1) sd(x) else NA_real_,Median=if(n) median(x) else NA_real_,Minimum=if(n) min(x) else NA_real_,Maximum=if(n) max(x) else NA_real_,IQR=if(n) IQR(x) else NA_real_,Skewness=sk,check.names=FALSE)}))
    list(table=table_result,revision=isolate(data_revision()))
  },ignoreInit=TRUE)
  all_descriptive <- reactive({a<-all_descriptive_calculated();validate(need(identical(a$revision,data_revision()),'Your working data changed. Select Describe again.'));a$table})
  descriptive_r_text <- reactive({
    d<-all_descriptive();parts<-lapply(seq_len(nrow(d)),function(i){row<-d[i,,drop=FALSE];v<-unlist(row[1,-1],use.names=TRUE);paste(c(paste0('Variable: ',row$Variable),capture.output(print(v,digits=3))),collapse='\n')});paste(unlist(parts),collapse='\n\n')
  })
  output$descriptive_r_output <- renderText(descriptive_r_text())
  output$download_descriptive_output <- downloadHandler(filename=function() 'descriptive-results.txt',content=function(file)writeLines(descriptive_r_text(),file,useBytes=TRUE))
  table_send_status <- reactiveVal('')
  output$table_to_r_status <- renderText(table_send_status())
  observeEvent(input$send_table_to_r, {
    tbl<-tryCatch(all_descriptive(),error=function(e) NULL)
    if(is.null(tbl)) {table_send_status('Run Describe first to create an up-to-date table.');return()}
    a<-last_descriptive()
    if(is.null(a)) {table_send_status('Run Describe first to create a table.');return()}
    if(isTRUE(append_generated_code(table_script_code(a)))) table_send_status('Table code added. Stop Simple Stats, then run it in RStudio to create and view the table.') else table_send_status('Could not add table code to the RStudio script.')
  },ignoreInit=TRUE)
  output$all_descriptive_table <- renderTable({all_descriptive()},digits=2,na='—')
  output$download_all_descriptive <- downloadHandler(filename=function() 'all-descriptive-statistics.csv',content=function(file)write.csv(all_descriptive(),file,row.names=FALSE,na=''))
  analysis_calculated <- eventReactive(list(input$run,input$run_inferential),{
    d<-data(); req(input$test); if(input$test %in% c('describe_all','describe_selected')) {cols<-if(input$test=='describe_selected') input$describe_vars else names(d)[vapply(d,is.numeric,logical(1))];validate(need(length(cols)>0 && all(cols %in% names(d)),'Choose at least one numeric variable.'));return(list(type=input$test,data=d[cols],revision=isolate(data_revision())))}; req(input$x); x<-d[[input$x]]; validate(need(is.numeric(x),'Please select a numeric variable.'))
    t<-input$test; y<-NULL; g<-NULL
    if(t %in% c('correlation','paired','wilcoxon')) {req(input$y); validate(need(input$x != input$y,'Choose two different variables.')); y<-d[[input$y]]; keep<-is.finite(x)&is.finite(y)} else if(t %in% c('ttest','anova','mann')) {req(input$group); validate(need(input$x != input$group,'Choose different outcome and group variables.')); g<-as.character(d[[input$group]]); keep<-is.finite(x)&!is.na(g)&nzchar(trimws(g))} else keep<-is.finite(x)
    omitted<-sum(!keep); x<-x[keep]; if(!is.null(y)) y<-y[keep]; if(!is.null(g)) g<-droplevels(factor(g[keep])); n<-length(x)
    validate(need(n>=3,'At least three complete observations are needed.'))
    tryCatch({
      if(t=='describe') {out<-paste0('Variable: ',input$x,'\nValid observations: ',n,'\nMean: ',round(mean(x),3),'\nMedian: ',round(median(x),3),'\nStandard deviation: ',round(sd(x),3),'\nMinimum: ',round(min(x),3),'\nMaximum: ',round(max(x),3),'\nRange: ',round(diff(range(x)),3),'\nSkewness (psych describe method): ',if(sd(x)>0) sprintf('%.2f',mean((x-mean(x))^3)/(mean((x-mean(x))^2)^(3/2))*((n-1)/n)^(3/2)) else 'not defined','\n\nR summary output:\n',paste(capture.output(summary(x)),collapse='\n')); plotdata<-data.frame(x=x)}
      if(t=='correlation') {validate(need(isTruthy(input$method),'Choose Pearson or Spearman before running the correlation.'));validate(need(n>=4,'At least four complete pairs are needed.')); test<-cor.test(x,y,method=input$method,exact=FALSE); out<-paste(capture.output(test),collapse='\n'); if(input$method=='pearson') { sk <- function(z) {if(length(z)<3 || sd(z)==0) return(NA_real_); m2<-mean((z-mean(z))^2); mean((z-mean(z))^3)/(m2^(3/2)) * ((length(z)-1)/length(z))^(3/2)}; desc <- paste0('Descriptive statistics (complete pairs)\n',input$x,': mean = ',sprintf('%.2f',mean(x)),', SD = ',sprintf('%.2f',sd(x)),', skewness = ',sprintf('%.2f',sk(x)),'\n',input$y,': mean = ',sprintf('%.2f',mean(y)),', SD = ',sprintf('%.2f',sd(y)),', skewness = ',sprintf('%.2f',sk(y))); r<-unname(test$estimate); pv<-test$p.value; ptext<-if(pv<.001) 'p < .001' else paste0('p = ',sub('^0','',sprintf('%.3f',pv))); rtext<-sub('^(-?)0\\.','\\1.',sprintf('%.2f',r)); apa<-paste0('Draft write-up: There was ',if(pv<.05) 'a statistically significant ' else 'no statistically significant ',if(r>=0) 'positive' else 'negative',' correlation between ',gsub('_',' ',input$x),' and ',gsub('_',' ',input$y),', r(',n-2,') = ',rtext,', ',ptext,'. Review the assumptions and interpretation before using this sentence.'); out<-paste(desc,apa,out,sep='\n\n') }; plotdata<-data.frame(x=x,y=y)}
      if(t %in% c('paired','wilcoxon')) {test<-if(t=='paired') t.test(x,y,paired=TRUE) else wilcox.test(x,y,paired=TRUE,exact=FALSE); out<-paste(capture.output(test),collapse='\n'); plotdata<-data.frame(value=c(x,y),measurement=factor(rep(c(input$x,input$y),each=n),levels=c(input$x,input$y)))}
      if(t %in% c('ttest','anova','mann')) {counts<-table(g); validate(need(all(counts>=2),'Each group needs at least two observations.')); validate(need(if(t %in% c('ttest','mann')) length(counts)==2 else length(counts)>=3,if(t %in% c('ttest','mann')) 'The group variable must have exactly two groups.' else 'The group variable must have at least three groups.')); plotdata<-data.frame(value=x,group=g); group_summary<-aggregate(value~group,plotdata,function(z) c(n=length(z),mean=mean(z),sd=sd(z))); test<-if(t=='ttest') t.test(value~group,data=plotdata) else if(t=='mann') wilcox.test(value~group,data=plotdata,exact=FALSE) else aov(value~group,data=plotdata); out<-paste(paste(capture.output(print(group_summary)),collapse='\n'),paste(capture.output(if(t %in% c('ttest','mann')) print(test) else print(summary(test))),collapse='\n'),sep='\n\n')}
      if(t != 'describe' && inherits(test,'htest')) out<-format_test_output(out,test$p.value)
      effect<-if(t=='describe') NULL else effect_size(t,x,y,group=g,test=test,method=input$method)
      if(t=='correlation' && input$method=='spearman') out<-paste0('Complete pairs: ',n,'\nReference value n - 2: ',n-2,'\nR does not report degrees of freedom for its Spearman test; n - 2 is shown only for course guidance and is not used to calculate this p-value.\n\n',out)
      if(!is.null(effect)) out<-paste0(effect_size_text(effect),'\n\n',out)
      if(t != 'describe' && inherits(test,'htest')) out<-paste0('Reporting format: ',format_reporting_p(test$p.value),'\n\n',out)
      if(t=='anova') out<-paste0('Reporting format: ',format_reporting_p(summary(test)[[1]][['Pr(>F)']][1]),'\n\n',out)
      list(data=data()[keep,,drop=FALSE], text=paste0(out,'\n\nComplete observations: ',n,'\nRows excluded because of missing or non-finite values: ',omitted,'\n\nInterpretation depends on the research question, study design and test assumptions.'),plotdata=plotdata,type=t,xname=input$x,yname=input$y,chart=if(t=='correlation') input$cor_chart else input$chart,method=if(t=='correlation') input$method else NULL,estimate=if(t=='correlation') unname(test$estimate) else NULL,pvalue=if(t=='correlation') test$p.value else NULL,test_result=if(t != 'describe') test else NULL,effect=effect,n=n,revision=isolate(data_revision()))
    },error=function(e) {if(inherits(e,'shiny.silent.error')) stop(e); validate(need(FALSE,paste('Unable to run this analysis:',conditionMessage(e))))})
  },ignoreInit=TRUE)
  analysis <- reactive({a<-analysis_calculated();validate(need(identical(a$revision,data_revision()),'Your working data changed. Run the analysis again to update the results.'));a})
  last_descriptive <- reactiveVal(NULL)
  observeEvent(data_revision(), {last_descriptive(NULL)},ignoreInit=TRUE,priority=50)
  observeEvent(analysis_calculated(), {a<-analysis_calculated(); if(a$type %in% c('describe','describe_all','describe_selected')) last_descriptive(a)},ignoreInit=FALSE)
  output$saved_descriptive_text <- renderText({a<-last_descriptive();validate(need(!is.null(a),'Run a descriptive analysis to see your report here.'));if(a$type %in% c('describe_all','describe_selected')) 'Your selected numeric variables have been described. Select the variables and measures you want to include in your report.' else a$text})
  output$measure_variable_picker <- renderUI({a<-last_descriptive();req(a);d<-a$data;nums<-names(d)[vapply(d,is.numeric,logical(1))];selectizeInput('report_variables','Choose variables to report',choices=nums,selected=nums,multiple=TRUE)})
  chosen_measures_text <- reactive({
    a<-last_descriptive();validate(need(!is.null(a),'Run a descriptive analysis first.'));vars<-input$report_variables;choices<-c(input$chosen_centre,input$chosen_spread,input$chosen_shape)
    validate(need(length(vars)>0,'Choose at least one variable to report.'));validate(need(all(vars %in% names(a$data)),'Choose variables from the current descriptive results.'));validate(need(length(choices)>0,'Choose at least one measure to create a report.'))
    fmt<-function(x)sprintf('%.2f',x)
    sections<-lapply(vars,function(name){
      x<-a$data[[name]];x<-x[is.finite(x)]
      if(!length(x)) return(paste0('Variable: ',name,'\nNo valid observations.'))
      freq<-table(x);mx<-max(freq);mode_text<-if(mx==1) 'No repeated values' else paste(names(freq)[freq==mx],collapse=', ')
      values<-c(mean=paste0('Mean: ',fmt(mean(x))),median=paste0('Median: ',fmt(median(x))),mode=paste0('Mode: ',mode_text),sd=paste0('Standard deviation: ',if(length(x)>1) fmt(sd(x)) else 'not defined'),range=paste0('Range: ',fmt(min(x)),' to ',fmt(max(x)),' (difference: ',fmt(diff(range(x))),')'),iqr=paste0('Interquartile range: ',fmt(IQR(x))),skew=paste0('Skewness: ',if(length(x)>=3 && sd(x)>0) fmt(mean((x-mean(x))^3)/(mean((x-mean(x))^2)^(3/2))*((length(x)-1)/length(x))^(3/2)) else 'not defined'))
      paste(c(paste0('Variable: ',name),paste0('Valid observations: ',length(x)),unname(values[choices])),collapse='\n')
    })
    paste(unlist(sections),collapse='\n\n')
  })
  output$review_variable_picker <- renderUI({a<-last_descriptive();req(a);nums<-names(a$data)[vapply(a$data,is.numeric,logical(1))];selectInput('measure_variable','Choose a variable (X-axis for scatterplots)',choices=nums,selected=nums[1])})
  output$graph_variable_picker <- renderUI({a<-last_descriptive();validate(need(!is.null(a),'Run a descriptive analysis first.'));nums<-names(a$data)[vapply(a$data,is.numeric,logical(1))];selectInput('graph_variable','Choose a variable (X-axis for scatterplots)',choices=nums,selected=if(!is.null(a$xname)) a$xname else nums[1])})
  output$graph_y_picker <- renderUI({a<-last_descriptive();req(a);nums<-names(a$data)[vapply(a$data,is.numeric,logical(1))];selectInput('graph_y','Choose the Y-axis variable',choices=nums,selected=if(length(nums)>1) nums[2] else nums[1])})
  output$review_y_picker <- renderUI({a<-last_descriptive();req(a);nums<-names(a$data)[vapply(a$data,is.numeric,logical(1))];selectInput('review_y','Choose the Y-axis variable',choices=nums,selected=if(length(nums)>1) nums[2] else nums[1])})
  descriptive_graph_object <- reactive({
    a<-last_descriptive();req(a,input$graph_variable,input$graph_type);x<-a$data[[input$graph_variable]]
    if(input$graph_type=='scatter') {
      req(input$graph_y); y<-a$data[[input$graph_y]]; keep<-is.finite(x)&is.finite(y);validate(need(sum(keep)>=2,'At least two complete pairs are needed for a scatterplot.'))
      return(ggplot(data.frame(x=x[keep],y=y[keep]),aes(x=x,y=y))+geom_point(color='#5266cc',size=3,alpha=.8)+{if(length(unique(x[keep]))>1) geom_smooth(method='lm',formula=y~x,se=FALSE,color='#ce3939') else NULL}+labs(x=input$graph_variable,y=input$graph_y)+theme_minimal(base_size=14))
    }
    x<-x[is.finite(x)];validate(need(length(x)>=2,'At least two valid values are needed for a graph.'));d<-data.frame(value=x)
    p<-switch(input$graph_type,histogram=ggplot(d,aes(x=value))+geom_histogram(bins=10,fill='#6275d9',color='white')+labs(x=input$graph_variable,y='Frequency (number of observations)'),boxplot=ggplot(d,aes(y=value))+geom_boxplot(fill='#dce2ff')+labs(x=NULL,y=input$graph_variable),density=ggplot(d,aes(x=value))+geom_density(fill='#dce2ff',color='#5266cc')+labs(x=input$graph_variable,y='Density'))
    p+theme_minimal(base_size=14)
  })
  review_graph_object <- reactive({
    a<-last_descriptive();req(a,input$measure_variable,input$review_graph);x<-a$data[[input$measure_variable]]
    if(input$review_graph=='scatter') {
      req(input$review_y); y<-a$data[[input$review_y]]; keep<-is.finite(x)&is.finite(y);validate(need(sum(keep)>=2,'At least two complete pairs are needed for a scatterplot.'))
      return(ggplot(data.frame(x=x[keep],y=y[keep]),aes(x=x,y=y))+geom_point(color='#5266cc',size=3,alpha=.8)+{if(length(unique(x[keep]))>1) geom_smooth(method='lm',formula=y~x,se=FALSE,color='#ce3939') else NULL}+labs(x=input$measure_variable,y=input$review_y)+theme_minimal(base_size=14))
    }
    x<-x[is.finite(x)];validate(need(length(x)>=2,'At least two valid values are needed for a graph.'));d<-data.frame(value=x)
    p<-switch(input$review_graph,histogram=ggplot(d,aes(x=value))+geom_histogram(bins=10,fill='#6275d9',color='white')+labs(x=input$measure_variable,y='Frequency (number of observations)'),boxplot=ggplot(d,aes(y=value))+geom_boxplot(fill='#dce2ff')+labs(x=NULL,y=input$measure_variable),density=ggplot(d,aes(x=value))+geom_density(fill='#dce2ff',color='#5266cc')+labs(x=input$measure_variable,y='Density'))
    p+theme_minimal(base_size=14)
  })
  output$descriptive_graph <- renderPlot(descriptive_graph_object())
  output$review_plot <- renderPlot(review_graph_object())
  save_stamped_graph <- function(plot, file) {
    p <- plot + labs(caption='Made by simple-stats.co.uk') + theme(plot.caption=element_text(size=9, colour='#67758f', hjust=1))
    ggsave(filename=file, plot=p, device='png', width=9, height=6, units='in', dpi=150, bg='white')
  }
  output$download_descriptive_graph <- downloadHandler(filename=function() 'simple-stats-graph.png', content=function(file) save_stamped_graph(descriptive_graph_object(),file), contentType='image/png')
  output$download_review_graph <- downloadHandler(filename=function() 'simple-stats-graph.png', content=function(file) save_stamped_graph(review_graph_object(),file), contentType='image/png')
  output$download_inference_graph <- downloadHandler(filename=function() 'simple-stats-test-graph.png', content=function(file) save_stamped_graph(inference_graph_object(),file), contentType='image/png')
  output$selected_measures <- renderText(chosen_measures_text())
  output$download_descriptive <- downloadHandler(filename=function() 'descriptive-report.txt',content=function(file) writeLines(chosen_measures_text(),file,useBytes=TRUE))
  observeEvent(input$continue_inference,{updateRadioButtons(session,'analysis_kind',selected='inferential')})
  observeEvent(list(input$run,input$run_inferential),{if(identical(input$analysis_kind,'inferential') && isTruthy(input$test)) updateTabsetPanel(session,'main_tabs',selected='Results')},ignoreInit=TRUE)
  output$inferential_status <- renderText({if(input$run_inferential > 0 && !isTruthy(input$test)) 'First choose a test above.' else ''})
  output$result<-renderText({a<-analysis();req(!a$type %in% c('describe_all','describe_selected'));a$text})
  apa_text <- reactive({
    a <- analysis(); validate(need(!a$type %in% c('describe_all','describe_selected'),'Choose a single variable to create a write-up.')); fmt <- function(v) sprintf('%.2f',v)
    fmt_r <- function(v) sub('^(-?)0\\.','\\1.',fmt(v))
    p_fmt <- format_reporting_p
    name <- function(z) gsub('_',' ',z)
    if(a$type=='describe') {
      v<-a$plotdata$x
      draft<-paste0('For ',name(a$xname),', the mean was ',fmt(mean(v)),' (SD = ',fmt(sd(v)),'), the median was ',fmt(median(v)),', and values ranged from ',fmt(min(v)),' to ',fmt(max(v)),' (N = ',length(v),').')
    } else if(a$type=='correlation') {
      r<-a$estimate; p<-a$pvalue; label<-if(a$method=='pearson') paste0('r(',a$n-2,')') else 'r_s'
      direction<-if(r>0) 'positive ' else if(r<0) 'negative ' else ''
      draft<-paste0('There was ',if(p<.05) 'a statistically significant ' else 'no statistically significant ',direction,if(a$method=='pearson') 'Pearson' else 'Spearman',' correlation between ',name(a$xname),' and ',name(a$yname),', ',label,' = ',fmt_r(r),', ',p_fmt(p),'.')
      if(a$method=='spearman') draft<-paste0(draft,'\nComplete pairs: ',a$n,'. Reference value n - 2: ',a$n-2,'. R does not report degrees of freedom for its Spearman test; this reference value is not used to calculate its p-value.')
    } else if(a$type %in% c('mann','wilcoxon')) {
      test<-a$test_result; pv<-test$p.value; label<-if(a$type=='mann') 'A Mann–Whitney test' else 'A Wilcoxon signed-rank test'; draft<-paste0(label,' found ',if(pv<.05) 'a statistically significant difference' else 'no statistically significant difference',', ',names(test$statistic),' = ',fmt(unname(test$statistic)),', ',p_fmt(pv),'. Check your handbook for the required statistic and interpretation. The p-value is approximate.')
    } else if(a$type %in% c('ttest','paired')) {
      test<-a$test_result; pv<-test$p.value
      detail<-if(a$type=='paired') paste0('A paired-samples t-test compared ',name(a$xname),' and ',name(a$yname)) else paste0('A Welch independent-samples t-test compared ',name(a$xname),' across ',paste(levels(a$plotdata$group),collapse=' and '))
      draft<-paste0(detail,' and found ',if(pv<.05) 'a statistically significant difference' else 'no statistically significant difference',', t(',fmt(unname(test$parameter)),') = ',fmt(unname(test$statistic)),', ',p_fmt(pv),'.')
      if(a$type=='paired') {d<-a$plotdata; stats<-tapply(d$value,d$measurement,function(v) paste0('M = ',fmt(mean(v)),', SD = ',fmt(sd(v)))); draft<-paste0(draft,'\nDescriptives: ',paste(paste0(names(stats),': ',stats),collapse='; '),'.')} else {d<-a$plotdata; stats<-tapply(d$value,d$group,function(v) paste0('M = ',fmt(mean(v)),', SD = ',fmt(sd(v)))); draft<-paste0(draft,'\nDescriptives: ',paste(paste0(names(stats),': ',stats),collapse='; '),'.')}
    } else {
      tab<-summary(a$test_result)[[1]]; f<-tab[['F value']][1]; pv<-tab[['Pr(>F)']][1]; df<-tab[['Df']]
      draft<-paste0('A one-way ANOVA compared ',name(a$xname),' across groups and found ',if(pv<.05) 'a statistically significant difference' else 'no statistically significant difference',', F(',df[1],', ',df[2],') = ',fmt(f),', ',p_fmt(pv),'.')
      d<-a$plotdata; stats<-tapply(d$value,d$group,function(v) paste0('M = ',fmt(mean(v)),', SD = ',fmt(sd(v)))); draft<-paste0(draft,'\nDescriptives: ',paste(paste0(names(stats),': ',stats),collapse='; '),'.')
      if(pv<.05) draft<-paste0(draft,'\nFollow-up comparisons are needed to identify which groups differ.')
    }
    if(!is.null(a$effect) && a$type!='correlation') draft<-paste0(draft,'\n',effect_size_text(a$effect))
    paste0(draft,'\n\nReview your study design, assumptions, rounding and interpretation before using this draft.')
  })
  output$apa_report <- renderText(apa_text())
  output$download_apa <- downloadHandler(filename=function() 'apa-write-up.txt',content=function(file) writeLines(apa_text(),file,useBytes=TRUE))
  report_text <- reactive({
    a <- analysis(); validate(need(!a$type %in% c('describe_all','describe_selected'),'Use the Results tab to view or download the all-variable table.')); d <- a$data
    vars <- unique(c(a$xname, if(a$type %in% c('correlation','paired','wilcoxon')) a$yname))
    summary_one <- function(nm) {
      v <- d[[nm]]; v <- v[is.finite(v)]; freq <- table(v); highest <- max(freq)
      modes <- if(highest == 1) 'No repeated values' else paste(names(freq)[freq == highest],collapse=', ')
      fmt <- function(z) sprintf('%.2f',z)
      paste0(nm, if('central' %in% input$report_sections) paste0('\n  Central tendency: mean = ',fmt(mean(v)),', median = ',fmt(median(v)),', mode = ',modes) else '', if('spread' %in% input$report_sections) paste0('\n  Spread: SD = ',fmt(sd(v)),', minimum = ',fmt(min(v)),', maximum = ',fmt(max(v)),', range = ',fmt(diff(range(v))),', IQR = ',fmt(IQR(v))) else '')
    }
    descriptive <- paste(vapply(vars,summary_one,character(1)),collapse='\n\n')
    heading <- if(a$type == 'describe') 'DETAILS OF DESCRIPTIVE ANALYSIS' else 'INFERENTIAL TEST RESULTS'
    paste(c(if(any(c('central','spread') %in% input$report_sections)) paste0('SELECTED DESCRIPTIVE STATISTICS\n',descriptive), if('analysis' %in% input$report_sections) paste0(heading,'\n',if(a$type=='correlation') format_test_output(paste(capture.output(print(a$test_result)),collapse='\n'),a$test_result$p.value) else a$text)),collapse='\n\n')
  })
  output$report <- renderText(report_text())
  output$download_report <- downloadHandler(filename=function() 'simple-stats-report.txt',content=function(file) writeLines(report_text(),file,useBytes=TRUE))
  sync_message <- reactiveVal('')
  observeEvent(input$send_to_r, {
    a<-analysis()
    result_text<-if(a$type %in% c('describe_all','describe_selected')) descriptive_r_text() else a$text
    if(isTRUE(append_generated_code(workspace_script_code(a,result_text)))) sync_message('Data and results code added. Stop Simple Stats and run it in RStudio.') else sync_message('Could not add code to the RStudio script.')
  })
  output$sync_status <- renderText(sync_message())
  inference_graph_object<-reactive({a<-analysis(); validate(need(!a$type %in% c('describe_all','describe_selected'),'Choose Describe one variable to create a graph.')); d<-a$plotdata; p<-switch(a$type,describe=if(a$chart=='boxplot') ggplot(d,aes(y=x))+geom_boxplot(fill='#dce2ff')+labs(x=NULL,y=a$xname) else if(a$chart=='density') ggplot(d,aes(x=x))+geom_density(fill='#dce2ff',color='#5266cc')+labs(x=a$xname,y='Density') else ggplot(d,aes(x=x))+geom_histogram(bins=10,fill='#6275d9',color='white')+labs(x=a$xname,y='Count'),correlation=ggplot(d,aes(x=x,y=y))+geom_point(color='#5266cc',size=3,alpha=.8)+{if(identical(a$chart,'line')) geom_smooth(method='lm',se=FALSE,color='#ce3939') else NULL}+labs(x=gsub('_',' ',a$xname),y=gsub('_',' ',a$yname)),wilcoxon=,paired=ggplot(d,aes(x=measurement,y=value))+geom_boxplot(fill='#dce2ff',outlier.shape=NA)+geom_jitter(width=.08,color='#5266cc',alpha=.7)+labs(x=NULL,y='Value'),mann=,ttest=,anova=ggplot(d,aes(x=group,y=value))+geom_boxplot(fill='#dce2ff',outlier.shape=NA)+geom_jitter(width=.08,color='#5266cc',alpha=.7)+labs(x='Group',y=a$xname)); p+theme_minimal(base_size=14)})
  output$plot <- renderPlot(inference_graph_object())
  source(system.file('simple-stats/code_capture.R',package='simplestats'), local=TRUE)
  output$download<-downloadHandler(filename=function() 'simple-stats-results.txt',content=function(file) writeLines(analysis()$text,file,useBytes=TRUE))
}
shinyApp(ui,server)
