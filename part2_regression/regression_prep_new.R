
# First and foremost, let's load the necessary libraries for our analysis:

library(tidyverse) # For our data manipulation and visualization
library(lubridate) # For working with dates
library(modelr) # For evaluating the predictive performance of our regression


# Establishing the paths for both the original data frame and the 
# output that we eventually use for the interactive dashboard:

raw_path = "FinalProject_Data/detention_stays_half.csv"
output_path = "regression_app/regression_results.rds" # Creating output path
# to remain consistent with process my teammates used for Part 1


# Here I am establishing the time frame for the regression analysis.

# Given that the dataset has information through March 10, 2026,
# we can use this date as the cut-off:

first_date = ymd("2022-10-01")
data_cutoff = ymd("2026-03-10")

# For the purposes of the analysis, we decided to do a logistic regression, so
# we set a threshold of 90 days to determine what would be considered a
# prolonged stay:

prolonged_threshold = 90

# Given the prolonged cutoff, we want to make sure
# that the observations included in the analysis had at least 90 days
# of potential follow-up before the data cut-off date:

last_admission = data_cutoff - days(prolonged_threshold)


# Now, let's actually load the ICE detention data. Given the considerable size 
# of our original data set, we can make use of the 'col_select' argument within 
# our well-known read_csv() function to only import the variables of interest 
# for our analysis:

detention_regression_df =
  read_csv( raw_path,
    
    # Selecting the variables we are interested in:
    col_select = c(
      detention_days, age, gender, race, ethnicity,
      book_in_criminality, book_in_aor, year, book_in, book_out
    ),
    
    # Specifying the data types for our variables from the get-go.
    # This is particularly useful for making sure that our dates
    # and numerical variables are read appropriately:
    
    col_types = cols(
      detention_days = col_double(),
      age = col_double(),
      year = col_integer(),
      book_in = col_datetime(),
      book_out = col_datetime(),
      .default = col_character()
    ),
    
    show_col_types = FALSE
  ) %>%
  
  # Using our old and reliable mutate() function to extract the
  # dates of admission and release without their corresponding times:
  
  mutate(
    admission_date = as_date(book_in),
    release_date = as_date(book_out)
  )


# Now, let's load our ICE detention data!
# Given the considerable size of our original data set, we can make
# use of the 'col_select' argument within our well-known read_csv()
# function to only import the variables of interest for our analysis:

detention_regression_df =
  read_csv(
    raw_path,
    
    # Selecting our variables of interest:
    
    col_select = c(
      detention_days, age, gender, race, ethnicity,
      book_in_criminality, book_in_aor, year, book_in, book_out
    ),
    
    # Specifying the data types for our variables from the get-go.
    # This is particularly useful for making sure that our dates
    # and numerical variables are read appropriately:
    
    col_types = cols(
      detention_days = col_double(),
      age = col_double(),
      year = col_integer(),
      book_in = col_datetime(),
      book_out = col_datetime(),
      .default = col_character()
    ),
    
    show_col_types = FALSE
  ) %>%
  
  # Using our old and reliable mutate() function to extract the
  # dates of admission and release without their corresponding times:
  
  mutate(
    admission_date = as_date(book_in),
    release_date = as_date(book_out)
  )


# As we discussed during our meeting with Jeff, it is important to
# understand not only how much missing data we have, but also whether
# there are any patterns in the missingness of our observations.

# Let's first look at the missingness of some of our variables
# of interest across the different admission years:

missing_by_year =
  detention_regression_df %>%
  
  # Restricting this initial exploration to the years of interest:
  
  filter(year %in% 2022:2026) %>%
  
  # Grouping our observations by admission year:
  
  group_by(year) %>%
  
  # Obtaining the percentage of missing observations for each
  # of the following variables within each year:
  
  summarize(
    n_obs = n(),
    pct_missing_duration = 100 * mean(is.na(detention_days)),
    pct_missing_book_out = 100 * mean(is.na(book_out)),
    pct_missing_ethnicity = 100 * mean(is.na(ethnicity)),
    .groups = "drop"
  )


# Now, just like we did in Homework 6 for the birthweight data,
# we can make use of summarize() and across() to count the number
# of missing observations for each of our variables of interest:

missing_overall =
  detention_regression_df %>%
  
  select(
    detention_days, age, gender, race, ethnicity,
    book_in_criminality, book_in_aor, year, book_in, book_out
  ) %>%
  
  # Recall that is.na() gives us a Boolean evaluation, so we can
  # simply sum these values to obtain the number of missing values:
  
  summarize(
    across(everything(), \(x) sum(is.na(x)))
  ) %>%
  
  # Using pivot_longer() to make our resulting data frame
  # easier to visualize and interpret:
  
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  
  # Obtaining the corresponding percentage of missing observations:
  
  mutate(
    pct_missing = 100 * n_missing / nrow(detention_regression_df)
  ) %>%
  
  # Ordering our variables from the highest to the lowest
  # percentage of missing observations:
  
  arrange(desc(pct_missing))


# Note that an observation classified by ICE as 'Unknown' is not
# necessarily the same as a missing value (NA) in our data frame.


# Now that we have done an initial inspection of our missing data,
# we can move into cleaning and filtering the data frame that we
# will eventually use for our regression analysis.

# Given our definition of prolonged detention (90 days or more),
# we will first restrict our analysis to detention stays with at
# least 90 days of potential follow-up before our data cut-off:

eligible =
  detention_regression_df %>%
  filter(
    admission_date >= first_date,
    admission_date <= last_admission
  )


# Now, let's apply the rest of our inclusion and exclusion criteria:

detention_regression_cleaned =
  eligible %>%
  
  # For the purposes of this analysis, we will only be looking at
  # completed detention stays with a valid detention duration.
  
  # It is important to note, however, that missing book-out dates
  # may correspond to individuals who were still being detained
  # when the data were collected. Thus, excluding these observations
  # is a limitation of our analysis that we need to acknowledge:
  
  filter(
    !is.na(book_out),
    release_date <= data_cutoff,
    !is.na(detention_days),
    detention_days >= 0
  ) %>%
  
  mutate(
    
    # Creating our binary outcome of interest, just like we did
    # for the homicide resolution variable in Homework 6.
    # Here, 1 corresponds to a prolonged detention (90+ days)
    # and 0 corresponds to a detention lasting less than 90 days:
    
    prolonged_detention =
      as.numeric(detention_days >= prolonged_threshold),
    
    
    # Given the considerable right-skewness of detention duration,
    # we will also create a log-transformed version of this variable
    # for our exploratory data analysis and visualization.
    # We add 1 to account for observations with a duration of 0 days:
    
    log_detention_days = log(detention_days + 1),
    
    
    # Relabeling the criminality classifications provided by ICE
    # using our case_match() function, just like we did for the
    # categorical variables in the birthweight data in Homework 6:
    
    criminality = case_match(
      book_in_criminality,
      "1 Convicted Criminal" ~ "Convicted Criminal",
      "2 Pending Criminal Charges" ~ "Pending Charges",
      "3 Other Immigration Violator" ~ "Other Immigration Violator"
    ),
    
    
    # Now, recalling the content from our Strings and Factors
    # and Linear Models lectures, we can use fct_relevel() to
    # establish the reference categories for our regression:
    
    criminality = fct_relevel(
      criminality, "Other Immigration Violator"
    ),
    
    gender = fct_relevel(gender, "Male"),
    
    race = fct_relevel(race, "White"),
    
    
    # For our Area of Responsibility (AOR) variable, we will use
    # New Orleans as our reference category, given that it is
    # the most frequently represented AOR in our original data:
    
    book_in_aor = fct_relevel(
      book_in_aor, "New Orleans Area of Responsibility"
    ),
    
    
    # Lastly, we want to treat admission year as a categorical
    # variable rather than a continuous variable, since we do not
    # necessarily expect a linear relationship between year and
    # the log odds of experiencing prolonged detention:
    
    year = factor(year, levels = 2022:2025)
  )


# Now that we have cleaned and transformed our variables of interest,
# we can create the final data frame that we will use for regression.

# Note that we are only dropping missing observations AFTER selecting
# the variables included in our proposed model. This is particularly
# important given the substantial missingness of some of the other
# variables in our original data frame (e.g., ethnicity):

detention_model_df =
  detention_regression_cleaned %>%
  select(
    prolonged_detention,
    age,
    gender,
    race,
    criminality,
    book_in_aor,
    year
  ) %>%
  drop_na()


# To better understand how our different inclusion and exclusion
# criteria affected the number of observations in our analytical
# sample, let's create a little table documenting this process:

flow =
  tibble(
    stage = c(
      "Original records",
      "Eligible admission dates",
      "Completed stays with valid duration",
      "Complete model records"
    ),
    
    n = c(
      nrow(detention_regression_df),
      nrow(eligible),
      nrow(detention_regression_cleaned),
      nrow(detention_model_df)
    )
  )

print(flow)


# Before jumping directly into our regression, I thought it would
# be interesting to look at some descriptive statistics regarding
# detention duration across ICE's criminality classifications.

# We will use the same complete-case analytical population that
# we will eventually use in our regression so that our EDA and
# regression results are based on the same group of observations:

detention_eda =
  detention_regression_cleaned %>%
  
  drop_na(
    age, gender, race, criminality, book_in_aor, year
  ) %>%
  
  # Grouping our observations by criminality classification:
  
  group_by(criminality) %>%
  
  # Obtaining some descriptive statistics for detention duration,
  # as well as the percentage of prolonged detention stays
  # within each of the three criminality classifications:
  
  summarize(
    n_obs = n(),
    mean_days = mean(detention_days),
    median_days = median(detention_days),
    prolonged_pct = 100 * mean(prolonged_detention),
    .groups = "drop"
  )



# Given that one of the goals of our regression analysis is to
# evaluate how well our proposed model performs at prediction,
# we will divide our data frame into training and testing data,
# following the general principles covered in our Cross-Validation
# lecture and applied in Homework 6.

# However, given the considerable size of our data set and the fact
# that we are only interested in evaluating one regression model,
# we will perform a single training and testing split rather than
# repeating this process multiple times as we did in Homework 6:

set.seed(1) # Making sure the lovely TA Team can reproduce our results :)


# We can make use of runif() to generate a random number between
# 0 and 1 for each observation. If this number is less than 0.20,
# the observation will be assigned to our testing data set:

detention_split =
  detention_model_df %>%
  mutate(
    test_set = runif(n()) < 0.20
  )


# Now, let's separate our observations based on the Boolean
# evaluation that we just created, leaving us with approximately
# 80% of our observations for training and 20% for testing:

detention_train =
  detention_split %>%
  filter(!test_set) %>%
  select(-test_set)

detention_test =
  detention_split %>%
  filter(test_set) %>%
  select(-test_set)


# Before moving forward, we want to make sure that all the
# categorical values represented in our testing data were also
# represented in our training data.

# Otherwise, our regression model would not know how to generate
# predictions for categories it has not encountered before:

for (v in c("gender", "race", "criminality", "book_in_aor", "year")) {
  
  stopifnot(
    all(
      unique(pull(detention_test, v)) %in%
        unique(pull(detention_train, v))
    )
  )
}

# It is important to note that, since we are randomly splitting
# observations from the same historical period, our evaluation
# does not constitute a prediction of future detention trends.



# Now that we have established our final analytical data frame
# and separated our training and testing data, we can finally
# move into running our proposed regression!

# Given that our outcome of interest is binary (i.e., whether or
# not a detention stay lasted 90 days or more), we can follow
# a very similar approach to the one we used in Homework 6
# for the Washington Post homicide data.

# We will make use of the glm() function, specifying family = binomial() precisely 
# because we have a binary outcome:

detention_regression =
  glm(
    prolonged_detention ~ age + gender + race +
      criminality + book_in_aor + year,
    data = detention_train,
    family = binomial()
  )



