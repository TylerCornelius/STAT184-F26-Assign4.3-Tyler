# Load packages:
# tidyverse, tidyr, rvest
library(tidyverse)
library(tidyr)
library(rvest)

# Load data:
# use read.csv to load in active duty data
activeDutyData <- read.csv("C:/Users/tyler/OneDrive/US Armed Forces (6_2024) - Sheet1.csv")
# use read.html to load in rank data
rankData <- read_html("https://neilhatfield.github.io/Stat184_PayGradeRanks.html") %>%
  html_elements(css = "table") %>%
  html_table()

rawRankData <- rankData[[1]]

# Check data:
# Use View to examine the data, use str to look at the data types to see if any need to be changed.

# Data Wrangling:
# Functions needed: %>%, pivot_longer, mutate, rename, select, uncount, separate_wider_delim, filter

CleanActiveDutyData <- activeDutyData %>%
  # rename columns so that they can be separated easily in the future
  rename(
    PayGrade = Active.Duty.Personnel.by.Service.Branch..Sex..and.Pay.Grade,
    Army_M = X,
    Army_F = X.1,
    Navy_M = X.3,
    Navy_F = X.4,
    MarineCorps_M = X.6,
    MarineCorps_F = X.7,
    AirForce_M = X.9,
    AirForce_F = X.10,
    SpaceForce_M = X.12,
    SpaceForce_F = X.13
  ) %>%
  # Get rid of the columns that weren't renamed, that are not needed
  select(
    !starts_with("X")
  ) %>%
  # get rid of rows that aren't needed like total rows or rows that aren't representing a pay grade
  filter(
    PayGrade != "Pay Grade",
    PayGrade != "",
    PayGrade != "Total Enlisted",
    PayGrade != "Total Warrant Officers",
    PayGrade != "Total Officers",
    PayGrade != "Total",
    PayGrade != "Source: DMDC Active-Duty Military Personnel Master File (June 2024)"
  ) %>%
  # changes columns of branch and gender to cases so that each case is a combination of pay grade, branch, and gender
  pivot_longer(
    cols = c(Army_M:SpaceForce_F),
    names_to = "Branch",
    values_to = "Personnel"
  ) %>%
  # Splits the combination of branch and gender into 2 separate attributes
  separate_wider_delim(
    cols = Branch,
    delim = "_",
    names = c("Branch", "Gender")
  ) %>%
  # changes the personnel column to be numbers instead of characters
  mutate(
    Personnel = parse_number(Personnel)
  )

# Part 2: cleaning rank data

# Creates an alternating vector of M and F for adding a gender column to the rank data in the future
# Probably a better way to do this
x <- c(1:240)
y <- ifelse(x %% 2 == 0, "F", "M")

# makes it so that I can use rename() without an error
colnames(rawRankData) <- make.unique(colnames(rawRankData))

CleanRankData <- rawRankData %>%
  # gets rid of unneeded first and last column, first column was also causing rename to not work properly,
  # since its name was empty
  select(2:7) %>%
  # renames columns so that they represent the branch of those ranks 
  rename(
    PayGrade = `Pay Grade`,
    Army = `Ranks by Branch of Service`,
    Navy = `Ranks by Branch of Service.1`,
    MarineCorps = `Ranks by Branch of Service.2`,
    AirForce = `Ranks by Branch of Service.3`,
    SpaceForce = `Ranks by Branch of Service.4`
  ) %>%
  # removes unwanted rows
  filter(
    PayGrade != "Pay Grade",
    PayGrade != "Note: -- indicates that a pay grade is not currently used by a service branch"
  ) %>%
  # Converts columns of ranks into rows of pay grade and branch combinations.
  pivot_longer(
    cols = c(Army:SpaceForce),
    names_to = "Branch",
    values_to = "Rank"
  ) %>%
  # doubles each case so that there is one for males and one for females (to match the active duty data)
  uncount(2) %>%
  # adding new gender column to match up with other data frame
  mutate(
    # using vector of alternating M and F from earlier
    Gender = y
  )

# Joining data frames

ArmedForcesData <- inner_join(
  x = CleanActiveDutyData,
  y = CleanRankData,
  by = join_by(PayGrade == PayGrade, Branch == Branch, Gender == Gender)
)

##############################################################################
# Each case is a soldier

IndividualArmedForcesData <- ArmedForcesData %>%
  # remove na values so uncount() works
  drop_na() %>%
  # duplicates each case by the number in Personnel, so that there is a case for each soldier
  uncount(Personnel)


