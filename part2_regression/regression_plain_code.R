
# First and foremost, let's load the necessary libraries for our analysis:

library(tidyverse) # For our data manipulation and visualization
library(lubridate) # For working with dates
library(modelr) # For evaluating the predictive performance of our regression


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
  read_csv("FinalProject_Data/detention_stays_half.csv.gz",
           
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


# As we discussed during our meeting with Jeff, it is important to
# understand not only how much missing data we have, but also whether
# there are any patterns in the missing values of our observations.

# Let's first look at the missing values of some of our variables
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
    release_date >= admission_date,
    !is.na(detention_days),
    detention_days >= 0
  ) %>%
  
  mutate(
    
    # Creating our binary outcome of interest, just like we did for the homicide 
    # resolution variable in Homework 6.
    # 1 corresponds to a prolonged detention (90+ days) and 0 corresponds to a 
    # detention lasting less than 90 days:
    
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
# repeating this process multiple times as we did in Homework 6.
# This is a single holdout evaluation, rather than repeated cross-validation:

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


# Now that we have fitted our regression model, let's obtain the adjusted
# odds ratios, just like we did for the homicide data in Homework 6.
# We can use broom::tidy() to obtain the coefficients and their standard
# errors in a tidy data frame. Given that the coefficients are expressed
# in log odds, we will exponentiate them to obtain our odds ratios.
# We will also calculate the Wald 95% confidence intervals using the
# standard errors and then exponentiate the lower and upper limits:

detention_coefficients =
  detention_regression %>%
  broom::tidy() %>%
  mutate(
    odds_ratio = exp(estimate),
    conf_low = exp(estimate - 1.96 * std.error),
    conf_high = exp(estimate + 1.96 * std.error)
  ) %>%
  filter(term != "(Intercept)") %>%
  select(term, odds_ratio, conf_low, conf_high, p.value)

# These odds ratios represent associations adjusted for the other
# variables included in our model, not necessarily causal effects.


# Now, recalling the Linear Models and Cross-Validation lectures,
# let's use our fitted regression model to obtain predictions for
# the observations in our testing data set.
# Just as in the logistic regression example from class, add_predictions()
# initially gives us predictions on the log-odds scale, so we need to
# use the inverse logit to convert them into probabilities of a
# prolonged detention stay:

detention_predictions =
  detention_test %>%
  add_predictions(detention_regression) %>%
  mutate(pred = boot::inv.logit(pred))


# Before evaluating our model's predictive performance, let's obtain
# the proportion of prolonged detention stays in our training data.
# We can use this as a baseline for comparison: what would our
# prediction error be if we assigned every observation the same
# probability, without taking any of its characteristics into account?

baseline_probability = mean(detention_train$prolonged_detention)


# As discussed during the Cross-Validation lecture, RMSE allows us to
# evaluate the accuracy of our predictions. In this case, we calculate
# it directly rather than using modelr::rmse(), since we want to compare
# the observed binary outcomes to predicted probabilities (not log odds).
# We will also retain the mean squared prediction error, which is known
# as the Brier score when applied to probabilities of binary outcomes.
# A lower RMSE or Brier score corresponds to better prediction accuracy
# under squared-error loss. The Brier score is simply the squared RMSE.

detention_performance =
  detention_predictions %>%
  summarize(
    n_train = nrow(detention_train),
    n_test = n(),
    rmse = sqrt(mean((prolonged_detention - pred)^2)),
    brier_score = mean((prolonged_detention - pred)^2),
    baseline_rmse = sqrt(
      mean((prolonged_detention - baseline_probability)^2)
    ),
    observed_pct = 100 * mean(prolonged_detention),
    predicted_pct = 100 * mean(pred)
  )


# Now that we have obtained our predictions, let's prepare the aggregate
# data frames that we will use for our interactive regression page.
# Although age was included as a continuous variable in our model,
# grouping age into categories will make the visualization easier to
# interpret. These categories are ONLY used for the visualization:

detention_predictions =
  detention_predictions %>%
  mutate(
    age_group = case_when(
      age < 18 ~ "Under 18",
      age < 30 ~ "18-29",
      age < 45 ~ "30-44",
      age < 65 ~ "45-64",
      age >= 65 ~ "65+"
    ),
    overall = "All stays"
  )


# Given the sensitive nature of the data, we will not publish group
# estimates with fewer than 100 observations, fewer than 10 prolonged
# stays, or fewer than 10 non-prolonged stays. These are project-specific
# display rules, not requirements of the logistic regression itself.

minimum_n = 100L


# Recalling our Writing Functions lecture, we can write a simple
# function to avoid repeating the same group_by() and summarize()
# operations for every variable of interest.
# Our input data frame will have a column called 'group', which we
# will create from the corresponding variable before calling the function.
# This lets us use the same familiar dplyr verbs for all our summaries:

aggregate_groups = function(data, dimension_name) {
  
  data %>%
    group_by(year, group) %>%
    summarize(
      n = n(),
      events = sum(prolonged_detention),
      observed_pct = 100 * mean(prolonged_detention),
      predicted_pct = 100 * mean(pred),
      .groups = "drop"
    ) %>%
    mutate(
      dimension = dimension_name,
      publish = n >= minimum_n & events >= 10 & (n - events) >= 10,
      n = if_else(publish, n, NA_integer_),
      observed_pct = if_else(publish, observed_pct, NA_real_),
      predicted_pct = if_else(publish, predicted_pct, NA_real_)
    ) %>%
    select(dimension, year, group, n, observed_pct, predicted_pct)
}


# Now we can apply our function to each of the variables of interest.
# We use as.character() so that all our grouping variables have the same
# data type when we eventually combine their resulting data frames.
# The overall category provides the annual summary for all testing stays:

overall_groups =
  detention_predictions %>%
  mutate(group = overall) %>%
  aggregate_groups("Overall")

criminality_groups =
  detention_predictions %>%
  mutate(group = as.character(criminality)) %>%
  aggregate_groups("Criminality")

aor_groups =
  detention_predictions %>%
  mutate(group = as.character(book_in_aor)) %>%
  aggregate_groups("AOR")

race_groups =
  detention_predictions %>%
  mutate(group = as.character(race)) %>%
  aggregate_groups("Recorded race")

gender_groups =
  detention_predictions %>%
  mutate(group = as.character(gender)) %>%
  aggregate_groups("Recorded gender")

age_groups =
  detention_predictions %>%
  mutate(group = age_group) %>%
  aggregate_groups("Age group")


# Finally, we can use bind_rows() to combine these data frames into
# one tidy data frame that we can filter using our dashboard inputs:

detention_groups =
  bind_rows(
    overall_groups,
    criminality_groups,
    aor_groups,
    race_groups,
    gender_groups,
    age_groups
  )

# Note that these percentages correspond to the actual composition
# of the testing data within each group. They are not standardized
# predictions holding the other covariates constant.


# As an additional way to visualize our model's predictive performance,
# let's compare the observed proportion of prolonged detention stays
# to the average predicted probability within groups of similar predictions.
# We use ntile() here to divide the predictions into ten approximately
# equally sized groups for our calibration plot (not ten equal-width
# probability intervals). This is a small extension to our course material:

detention_calibration =
  detention_predictions %>%
  mutate(probability_group = ntile(pred, 10)) %>%
  group_by(probability_group) %>%
  summarize(
    n = n(),
    events = sum(prolonged_detention),
    predicted_pct = 100 * mean(pred),
    observed_pct = 100 * mean(prolonged_detention),
    .groups = "drop"
  ) %>%
  filter(
    n >= minimum_n,
    events >= 10,
    (n - events) >= 10
  ) %>%
  select(-events)

# For a well-calibrated model, the observed proportion should be close
# to the average predicted probability within each of these groups.


# Lastly, in order to remain consistent with the process my teammates
# used for Part 1, we will save the results that we need for our regression
# page in an RDS file. This way, our website will not need to load the
# original detention data or fit the regression model every time it runs.
# We use a list so that we can save our different tables and analytical
# parameters together in a single file:

results = list(
  flow = flow,
  missing_overall = missing_overall,
  missing_by_year = missing_by_year,
  eda = detention_eda,
  coefficients = detention_coefficients,
  performance = detention_performance,
  groups = detention_groups,
  calibration = detention_calibration,
  first_date = first_date,
  last_admission = last_admission,
  data_cutoff = data_cutoff,
  threshold = prolonged_threshold,
  minimum_n = minimum_n,
  prevalence = mean(detention_model_df$prolonged_detention)
)


# Creating the folder for our regression results if it does not exist
# and saving our aggregate tables to the output path established above:

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)

write_rds(results, output_path)

# We are only saving aggregate results, not individual detention records,
# individual predictions, or the fitted regression model. The small-cell
# display rules above do not guarantee anonymity across overlapping tables;
# review the aggregate tables for disclosure risk before public release.



