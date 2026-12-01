# Statistics_2026_2027

In this repository you can find out the laboratory sessions
of the course of statistics for Bioinformatics and Computational
Engineering and Risk Engineering

Prof. Alessandra Menafoglio
T.A. Darvin Koka 

OUTLINE:
____________________________________________________________________________________________
LAB0:

Exercise session with R. Introduction to the software R. Basics: R installation,
set working directory, use help(). Main objects: numeric, vectors, matrices, booleans.
Operators: sum, product, matrix product, columnwise/rowise sum and product. 
Conditionals: If/else. Dataframe implementation; for cycle, personal functions and debugging 
using browser()
____________________________________________________________________________________________
LAB1:

Exercises on descriptive statistics: analysis and visualization of simple datasets. 
Differences between qualitative and quantitative variables, how to represent them. 
Qualitative: frequency tables, barplots and pie charts. Quantitative: summary statistics,
histograms, boxplots, assess (visually) the symmetry of the distribution.
Relation between a categorical and a quantitative variable: histogram/boxplot by factor. 
Relation between two quantitative variables: plot x-y, correlation. 
____________________________________________________________________________________________
LAB2:

Before doing any inference, we learn to explore the data. 
Using clinical data on heart-attack patients, we compute summary statistics when
some values are missing, look at distributions with histograms and boxplots, 
and find outliers and decide whether to remove them. 
We then compare groups (males vs females) and study how several variables relate
to each other through scatterplot matrices and correlations. A second dataset, 
national running records from 55 countries, extends this to more variables: 
covariance and correlation matrices, 3D scatterplots, finding outlying countries, 
and a first look at normality with Q-Q plots.
____________________________________________________________________________________________
LAB3:

### Confidence intervals and hypothesis tests

This lab moves from describing the data to inference about the population. 
We build confidence intervals for the mean with known and unknown variance, 
and check their coverage by simulation. Then we set up hypothesis tests step by 
step (test statistic, rejection region, p-value) and compare them with R's 
built-in functions. 
Before each test we check normality with Q-Q plots and the Shapiro–Wilk test. 
Using real datasets (body temperature, spaghetti box weights, anorexia treatment, referendum polls), 
we cover one-sample tests, paired and independent two-sample tests, 
the F test for equal variances, and tests on one proportion and on the difference 
between two proportions.