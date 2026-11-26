# Simple Stats

Simple Stats provides a graphical interface for descriptive statistics,
graphs and selected inferential tests using R. In RStudio, open **Addins** and
choose **Simple Stats**. You can also start it with:

```r
simplestats::run_simple_stats()
```

Choose a CSV or Excel file, enter data, or select a data frame from the RStudio
Environment. Select variables, describe the data and choose your own measures,
graph and inferential test. Check the test assumptions and interpretations
against the requirements of your study or course.

In RStudio, the add-in can generate a script for the selected analysis. Review
and save the script yourself. It can refer to an RStudio data frame or include a
data snapshot; inspect it before sharing. The add-in runs in the current R
session, so stop it before entering commands in the Console. The **Update RStudio
results and plot** button sends a graph to the Plots pane; select **Viewer** to
return to the running app.

The add-in can add code for a descriptive table to the generated script. Stop
the app and run that code to create and view the table in RStudio. Package users remain
responsible for choosing appropriate statistical methods and checking results.
