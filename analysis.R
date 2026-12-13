# =============================================================
# analysis.R
# Analysis script for the practice data (example-coding.csv)
# Open Science and Meta-Science for Communication Research
#
# How to use: open this file in RStudio and run it one line at a
# time (Ctrl+Enter on Windows, Cmd+Enter on a Mac). Look at the
# result of each line in the Console before moving on.
#
# Lines starting with # are comments: R does not run them.
# They are notes for you (and for anyone reading your script).
# =============================================================


# ---- Step 2: Read the data ----------------------------------

# read.csv() reads a CSV file into R.
# "<-" stores the result under a name; here we call the data "d".
# For your project, the path will be "data/raw/your-file.csv".
d <- read.csv("example-coding.csv")

nrow(d)    # number of rows: should match the number of articles you coded
names(d)   # the names of all variables (columns)
head(d)    # the first six rows of the data


# ---- Step 3: Check every variable ---------------------------

# table() counts how often each value occurs in a variable.
# "$" picks one column of the data: d$data_statement is the
# column "data_statement" in the data "d".
# Look for typos, different spellings, and empty cells.

table(d$data_statement)
table(d$data_location)
table(d$link_works)
table(d$code_shared)
table(d$materials_shared)
table(d$preregistered)


# ---- Step 4: Clean the data ---------------------------------
# Fix every problem here, never in the CSV file.
# Write one comment for every fix: what was wrong, and how you know.

# remove stray spaces and capital letters
# trimws() removes spaces at the start and end; tolower() makes text lower case
d$data_statement <- tolower(trimws(d$data_statement))

# one consistent spelling for OSF
# read as: in data_location, where the value is "osf", put "OSF"
# "==" means "is equal to"; [ ] selects the rows where this is true
d$data_location[d$data_location == "osf"] <- "OSF"

# article A08 had an empty cell; 
# After re-checking the article (hypothetically): the link is broken so a "no" is assigned
d$link_works[d$id == "A08"] <- "no"

# check again: the problems should be gone
table(d$data_statement)
table(d$data_location)
table(d$link_works)


# ---- Step 5: Count and compute percentages ------------------

# RQ1: How common is a data-availability statement?
counts <- table(d$data_statement)    # count the values and store them as "counts"
counts                               # typing a name shows what is stored in it
round(100 * prop.table(counts), 1)   # prop.table() gives proportions;
                                     # x 100 = percentages; round(..., 1) = 1 decimal

# store the key numbers under names, to use in the manuscript
n_total <- nrow(d)                                  # number of articles
n_statement <- sum(d$data_statement == "yes")       # sum() counts the "yes" answers
pct_statement <- round(100 * n_statement / n_total) # percentage, no decimals

# Optional: 95% confidence interval for the percentage
ci <- binom.test(n_statement, n_total)$conf.int     # the interval, as proportions
round(100 * ci[1:2], 1)                             # as percentages

# RQ2: Among articles WITH a statement, where are the data?
# keep only the rows where data_statement is "yes" (and all columns:
# that is what the empty space after the comma means)
with_statement <- d[d$data_statement == "yes", ]
nrow(with_statement)                    # how many articles are left?

location <- table(with_statement$data_location)
location
round(100 * prop.table(location), 1)    # percentages of articles WITH a statement

# store for the manuscript
n_request <- sum(with_statement$data_location == "on request")

# Several yes/no variables at once
# c() combines several items into one list; here, four variable names
practices <- c("data_statement", "code_shared", "materials_shared", "preregistered")
# d[, practices] == "yes" marks every "yes" as TRUE;
# colMeans() gives the share of TRUE in each column; x 100 = percentage
round(100 * colMeans(d[, practices] == "yes"), 1)


# ---- Step 6: Compare groups and years -----------------------

# by journal: table() with two variables gives a cross-table
tab <- table(d$journal, d$data_statement)
tab
# margin = 1: percentages within each row (each row adds up to 100)
round(100 * prop.table(tab, margin = 1), 1)

# RQ3: by year
by_year <- table(d$year, d$link_works)   # counts: year by link_works
by_year
year_pct <- round(100 * prop.table(by_year, margin = 1), 1)   # percentages within each year
year_pct
link_pct <- year_pct[, "yes"]            # keep only the column "yes"
link_pct


# ---- Step 7: A table for the paper --------------------------

# data.frame() makes a small table; each line inside is one column
tbl_practices <- data.frame(
  Practice = c("Data-availability statement", "Analysis code shared",
               "Materials shared", "Preregistration reported"),   # labels in words
  n = colSums(d[, practices] == "yes"),                          # number of "yes"
  Percent = round(100 * colMeans(d[, practices] == "yes"), 1)    # percentage of "yes"
)
tbl_practices   # check that the table is right


# ---- Step 8: Figures ----------------------------------------

# barplot() draws a bar chart from a set of numbers
barplot(link_pct,
        ylim = c(0, 100),                        # y axis from 0 to 100
        col = "#0f4c81",                         # color of the bars
        xlab = "Publication year",               # label of the x axis
        ylab = "Articles with a working link (%)")  # label of the y axis

barplot(tbl_practices$Percent,
        names.arg = c("Data statement", "Code", "Materials", "Preregistration"),  # bar labels
        ylim = c(0, 100),
        col = "#0f4c81",
        ylab = "Articles (%)")

# Done. To check that the whole script runs from top to bottom,
# click "Source" (top right of this window).
