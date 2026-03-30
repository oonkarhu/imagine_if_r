########################################################
### HOW TO CREATE DESCRIPTIVE TABLES USING GTSUMMARY ###
########################################################

#### INTRODUCTION ####
# Author: Oona A Karhunen
# This script is designed to help other doctoral researchers in the IMAGINE research consortium
# to use the gtsummary and gt packages to create publication-ready descriptive tables and export
# them into neat and easy to use .docx files

# see also https://www.danieldsjoberg.com/gtsummary/ for further instructions!


#### BEFORE WE BEGIN ####

# Set up your R so that your data is available
# For descriptive purposes, this script utilizes the (built-in) iris data
# with some modifications (no need to understand these but comments explain anyway)

data("iris")     # Load the data
set.seed(1996)   # Setting a seed makes "random" processes reproducible

# Randomly set 5 % of the values in Sepal.Length as missing
iris$Sepal.Length[sample(seq_len(nrow(iris)), size = 0.05 * nrow(iris))] <- NA

#  Add a new variable "Site" which receives values A B C at random.
iris$Site <- factor(sample(c("A", "B", "C"), size = nrow(iris), replace = TRUE))

#### REQUIRED PACKAGES ####

# If needed, install the gtsummary and gt packages
#install.packages(c("gtsummary", "gt")) 

library(gtsummary)
library(gt)

#### PREPARATION PHASE ####

# gtsummary will name the variables in the table by their column names
# Because we want a publication-ready table, we start by setting up a named list
# of the columns we want to include into the table

# Let's create a vector of the column names in our data that we want to include into the table
col_names <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width", "Species", "Site")

# Let's create a vector of the desired names to be shown in the table (= pretty names)
table_names <- c("Sepal length", "Sepal width", "Petal length", "Petal width", "Species of iris", "Site")

# Let's combine these into a named list
table_labels <- setNames(table_names, col_names) %>%
  as.list()

#### CREATING THE BASIC DESCRIPTIVES TABLE ####

# Create the table using tbl_summary
# See comments
descriptives_table <- tbl_summary(  #tbl_summary() is the function that creates the table
  data = iris[col_names],   # Select only the columns you want to include into the table
  by = Species,               # If you want, you can show separate descriptives for different groups (e.g., experiment vs. control)
  statistic = list(all_continuous() ~ "{mean}, {sd} ({min}–{max})",  # Specify what values you want to show and how (experiment with this!)
                   all_categorical() ~ "{n} ({p} %)"),               # You can do this separately for different scales (continuous, categorical)
  missing_text = "missing",  # If any values are NAs, their count is shown on a row named "missing"
  digits = list(all_continuous() ~ c(1, 2, 1, 1),    # You can specify the number of decimals for each value in the same order they appear in the statistic -part
                all_categorical() ~ c(0, 0)),        # You can do this separately for different scales     
  label = table_labels)    # Use the named list we created earlier to name your variables

# To see the table, you need to call the object after running the above
descriptives_table 
# The table shows in the Viewer

# Now you have a basic descriptives table!

#### ADDING ADDITIONAL ELEMENTS ####

# Basic is not enough for a publication-ready table. Let's add stuff!
# We add components to the table using the pipeline command %>% 

# MODIFY HEADINGS
descriptives_table <- descriptives_table %>%    # If you don't reassign the object, the changes will not be saved
  modify_header(label = "**Variable**",         # Changes the "row heading"
                stat_1 = "**Iris Setosa**",     # Using ** ** makes the heading bolded
                stat_2 = "**Iris Versicolor**", # stat_1 etc. refers to the columns created with by = Species
                stat_3 = "**Iris Virginica**") %>%  # with pipeline command (%>%) we can chain the modifications
  modify_spanning_header(all_stat_cols() ~ "**Species of Iris**") %>%
  bold_labels() # Make the variable names bolded

descriptives_table # Call the object to see what has changed


# ADD OTHER STATISTIC COLUMNS
descriptives_table <- descriptives_table %>%
  add_p(test = list(all_categorical() ~ "chisq.test",       # gtsummary can run basic comparisons and report their p-values 
                    all_continuous() ~ "kruskal.test")) %>% # run ?tests to see available tests
  add_significance_stars() %>%   # adds significance stars next to the p-values
  add_n()  # add a column which states n per variable (omitting missing values)

descriptives_table # Call the object to see what has changed  
 
# MODIFY FOOTNOTES
# Footnotes are added in relation to columns. You can modify the texts as you please.
descriptives_table <- descriptives_table %>%
  modify_footnote(all_stat_cols() ~ "Continuous variables: mean, sd (range); Categorical variables: n (%)",
                  p.value = "Continuous variables: Kruskal-Wallis test, Categorical variables: χ2 test",
                  n = "Non-missing observations")

descriptives_table # Call the object to see what has changed  

# CUSTOM FUNCTION TO FORMAT P-VALUES

# You can use custom functions to format the table

# The function below (format_p_values) removes leading zeroes, rounds to two decimals and
# for p-values below 0.01 shows either '< .01' or '< .001', as appropriate
# Create the function before adding it to the table pipeline

library(dplyr) # dplyr package is required for the function to work

format_p_values <- function(p) {  # This function requires one argument (p, a p-value)
  formatted_p <- case_when(       # case_when() is a dplyr function, works similar to if statements
    p < 0.001 ~ "< .001",         # When p is below 0.001, return "< .001"
    p < 0.01 ~ "< .01",           # this row is executed if the condition on the previous row is not met
    TRUE ~ sprintf("%.2f", p)     # TRUE means "in all other cases"; round to 2 decimals
  )
  formatted_p <- sub("^0\\.", ".", formatted_p) # This removes leading zeroes
  return(formatted_p) # The function returns the final formatted p-value (as a character string)
}

# Test the function!
format_p_values(c(0.5235, 0.0001, 0.0499, 0.0032))

# Use the custom function with the table
descriptives_table <- descriptives_table %>%
  modify_fmt_fun(
  p.value = format_p_values)

descriptives_table # Call the object to see the changes 

#### A FULL DESCRIPTIVE TABLE ####

# You can also put everything into a single pipeline!

descriptives_table <- tbl_summary(iris[col_names],
                                  by = Species,
                                  statistic = list(all_continuous() ~ "{mean}, {sd} ({min}–{max})",
                                                   all_categorical() ~ "{n} ({p} %)"),
                                  missing_text = "missing",
                                  digits = list(all_continuous() ~ c(1, 2, 1, 1),
                                                all_categorical() ~ c(0, 0)),
                                  label = table_labels) %>%
  add_p(test = list(all_categorical() ~ "chisq.test",
                    all_continuous() ~ "kruskal.test")) %>%
  add_significance_stars() %>%
  add_n() %>%
  modify_header(label = "**Variable**",
                stat_1 = "**Iris Setosa**",
                stat_2 = "**Iris Versicolor**",
                stat_3 = "**Iris Virginica**",
                p.value = "**P**") %>%  # We can also rename the p-value column after it has been added
  modify_spanning_header(all_stat_cols() ~ "**Species of Iris**") %>%
  bold_labels() %>%
  modify_footnote(all_stat_cols() ~ "Continuous variables: mean, sd (range); Categorical variables: n (%)",
                  p.value = "Continuous variables: Kruskal-Wallis test, Categorical variables: χ2 test",
                  n = "Non-missing observations") %>%
  modify_fmt_fun(
    p.value = format_p_values)

descriptives_table

#### SAVE THE TABLE AS A DOCX FILE ####
library(gt) # Make sure gt package is activated

# The best part of this is that you can export the table straight into .docx file
# It is easily modifiable there, but you probably won't need to do much

# First we need to transform the table into a gt-object
descriptives_table_gt <- descriptives_table %>%
  as_gt()

#The .docx will be saved to your working directory, for example:
# setwd('C:/Desktop') 

# This gives you an error if there already exists a file with the same name!
gtsave(descriptives_table_gt, filename = "Descriptives_table.docx")

# You are done!
