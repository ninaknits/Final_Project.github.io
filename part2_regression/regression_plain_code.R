
# First and foremost, let's load the necessary libraries for our analysis:

library(tidyverse) # For our data manipulation and visualization
library(lubridate) # For working with dates
library(modelr) # For evaluating the predictive performance of our regression

# Creating output path
# to remain consistent with process my teammates used for Part 1:

output_path = "part2_regression/regression_shiny/regression_results.rds" 


# Establishing the time frame for the regression analysis:

# Given that the dataset has information through March 2026,
# we can use this as the cut-off:

first_date = ymd("2020-01-01")
data_cutoff = ymd("2026-03-10")

# For the purposes of the analysis, we dividedour observations into two periods
# based on the admission date:

period_cutoff = ymd("2025-01-01")

# Again, for the purposes of a simpler analysis, we decided to do a logistic regression, so
# we set a threshold of 90 days to determine what would be considered a
# prolonged stay:

prolonged = 90

last_admission = data_cutoff - days(prolonged)

# Given the prolonged cutoff, we want to make sure that the observations included
# in the analysis had at least 90 days of potential follow-up before the data 
# cut-off date:

last_admission = data_cutoff - days(prolonged)

# Now we load the actual ICE detention data. Given the very big size of the original 
# data set, we can make use of the 'col_select' argument within the read_csv() function 
# to only import the variables of interest:

detention_regression_df =
  read_csv(
    "FinalProject_Data/detention_stays_half.csv.gz",
    # Selecting the variables we are interested in:
    col_select = c(detention_days, age, gender, citizenship_country,
                   book_in_criminality, book_in, book_out)) %>%
  
  # Specifying the data types for our variables to make sure that our dates
  # and numerical variables are read correctly:
  mutate(
    detention_days = as.numeric(detention_days),
    age = as.numeric(age),
    gender = as.factor(gender),
    citizenship_country = as.factor(citizenship_country),
    book_in_criminality = as.character(book_in_criminality),
    book_in = as_datetime(book_in),
    book_out = as_datetime(book_out),
    admission_date = as_date(book_in),
    release_date = as_date(book_out),
    
    # In order to keep the regression analysis simple, we are interested
    # in comparing the odds of prolonged detention before January 2025and after 
    # January 2025 (i.e., when Trump took office). We can use 'case_when()' to create 
    # this new categorical variable based on the date of admission:
    
    trump = case_when(
      admission_date < period_cutoff ~ "Pre-Trump",
      admission_date >= period_cutoff ~ "Post-Trump"),
    
    # Establishing the pre-Trump period as our reference category:
    trump = fct_relevel(trump, "Pre-Trump"))

# As we discussed during our meeting with Prof. Goldsmith, it is important to understand
# not only how much missing data we have, but also whether there are any patterns in the missing
# values of our observations. Therefore, we did a quick look at the missing values between Trump periods:

missing_by_trump =
  detention_regression_df %>%
  group_by(trump) %>%
  summarize(
    n_obs = n(),
    pct_missing_duration = 100*mean(is.na(detention_days)),
    pct_missing_book_out = 100*mean(is.na(book_out)),
    pct_missing_citizenship = 100*mean(is.na(citizenship_country))
  )


# Now, just like we did in Homework 6 we can use of summarize() and across() to
# count the number of missing observations for each of our variables of interest:

missing_overall =
  detention_regression_df %>%
  select(detention_days, age, gender, citizenship_country,book_in_criminality,
         trump, book_in, book_out) %>% 

  # Recall that is.na() gives us a Boolean evaluation, so we can simply sum these
  # values to obtain the number of missing values:
  summarize( across(everything(), \(x) sum(is.na(x)))) %>%
  
  # Using pivot_longer() to make our resulting data frame easier to visualize:
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  # Obtaining the corresponding percentage of missing observations:
  mutate(
    pct_missing = 100*(n_missing)/nrow(detention_regression_df)
  ) %>%
  
  # Ordering our variables from the highest to the lowest
  # percentage ofmissingness:
  arrange(desc(pct_missing))


# Note that an observation classified by ICE as 'Unknown' is not the same as a missing
# value in the data!

# After that initial inspection, we can clean the actual regression data set:

# Given our definition of prolonged detention (90 days or more), we first restrict our
# analysis to detention stays with at least 90 days of potential follow-up before the data cut-off:

eligible =
  detention_regression_df %>%
  filter(admission_date >= first_date, admission_date <= last_admission)

# Now, we apply the inclusiono criteria:
detention_regression_cleaned =
  eligible %>%
  # For the purposes of this analysis, we only look at the completed detention stays
  # with a valid detention duration. Missing book-out dates may correspond to individuals
  # who were still being detained when the data was collected. Thus, excluding these observations
  # is a limitation of our analysis that we need to acknowledge:
  filter(!is.na(book_out),
         release_date <= data_cutoff,
         release_date >= admission_date,
         !is.na(detention_days),
         detention_days >= 0) %>%
  mutate(
    
    # Creating binary outcome, just like in Homework 6. 1 corresponds to prolonged 
    # detention (90+ days) and 0 corresponds to less than 90 days:
    prolonged_detention = as.numeric(detention_days >= prolonged),
    
    # Given right-skewness of detention duration data, we create a log-transformed
    # version of this variable for EDA and viz. We add 1 to account for observations
    # with a duration of 0 days:
    log_detention_days = log(detention_days + 1),

    # Relabeling the criminality classifications provided by ICE
    # using the 'case_match()' function. Using same nanming convention as df:
    criminality = case_match(
      book_in_criminality,
      "1 Convicted Criminal" ~ "Convicted Criminal",
      "2 Pending Criminal Charges" ~ "Pending Charges",
      "3 Other Immigration Violator" ~ "Other Immigration Violator"),
    
    
    # Now, grabbing from our Strings and Factors and Linear Models lectures, we 
    # can use 'fct_relevel()' to establish the reference categories for the regression:
    criminality = fct_relevel( criminality, "Other Immigration Violator"),
    gender = fct_relevel(gender, "Male"),
    
    # To keep the regression simplified, we also recategorized country of citizenship
    # to encompassing categories:
    
    citizenship_group = case_when(is.na(citizenship_country) ~ NA_character_,
      citizenship_country == "MEXICO" ~ "Mexico",
      citizenship_country %in% c(
        "BELIZE", "COSTA RICA", "EL SALVADOR", "GUATEMALA",
        "HONDURAS", "NICARAGUA", "PANAMA"
      ) ~ "Central America",
      citizenship_country %in% c(
        "ARGENTINA", "BOLIVIA", "BRAZIL", "CHILE", "COLOMBIA",
        "ECUADOR", "GUYANA", "PARAGUAY", "PERU", "SURINAME",
        "URUGUAY", "VENEZUELA"
      ) ~ "South America",
      TRUE ~ "Caribbean and Other"),
    
    # Establishing Mexico as our reference category.Mexico was chosen as the reference
    # category since it is the nationality with the highest number of detainees overall:
    citizenship_group = fct_relevel(citizenship_group, "Mexico"))
  

# Now that we cleaned and transformed the variables of interest, so
# we can create the final data frame that we will use for the regression.
# Please note that we are only dropping missing observations AFTER selecting the 
# variables included in our proposed model:
    
    detention_model_df =
      detention_regression_cleaned %>%
      select(prolonged_detention, age, gender, citizenship_group, criminality, trump) %>%
      drop_na()

# To better understand how the inclusioncriteria choices affected the number of
# observations in our final analytical sample, we documented the observations for each
# of the stages of data cleaning thus far:

choices =
  tibble(
    original = nrow(detention_regression_df),
    eligible = nrow(eligible),
    cleaned = nrow(detention_regression_cleaned),
    final = nrow(detention_model_df))

# Creating a table to visualize the changes in our sample size:

choices %>%
  knitr::kable(
    caption = "Sample Size Across Data Cleaning Stages",
    col.names = c("Original Records", "Eligible Records", "Completed Stays", "Analytical Sample"),
    format.args = list(big.mark = ","),
    align = "c") %>%
  kableExtra::kable_styling(full_width = FALSE)

# Before jumping directly into the regression, we thought it would be interesting to
# look at some descriptive statistics regarding detention duration across ICE's criminality
# classifications.

# We use the same complete-case analytical population that we eventually use in our regression
# so that our EDA and regression results are based on the same group of observations:

detention_eda =
  detention_regression_cleaned %>%
  drop_na( age, gender, citizenship_group, criminality, trump) %>%
  group_by(criminality) %>%
  summarize(n_obs = n(),
    mean_days = mean(detention_days),
    median_days = median(detention_days),
    prolonged_pct = 100 * mean(prolonged_detention)
  )

# Visualizing:

detention_eda

# Now exploring when grouping by trump period:

detention_eda_trump =
  detention_regression_cleaned %>%
  drop_na( age, gender, citizenship_group, criminality, trump) %>%
  group_by(trump) %>%
  summarize(n_obs = n(),
            mean_days = mean(detention_days),
            median_days = median(detention_days),
            prolonged_pct = 100 * mean(prolonged_detention)
  )

# Visualizing:

detention_eda_trump

# Since we want our regression analysis to evaluate how well our proposed model 
# performs at prediction (shoutout to Athena's ML background),we divided our data frame
# into training and testing data, following the same thought process covered in the Cross-Validation lecture
# However, given the big size of our data set and the fact that we are only interested in evaluating one
# regression model (although we make more in Shiny), we performed a single training and testing split rather
# than repeating this process:

set.seed(1) # Making sure the lovely Teaching Team can reproduce our results :)

# We can make use of 'runif()' to generate a random number between 0 and 1 for each
# observation. If the number is less than 0.20, then the observation is assigned to the testing
# dataset:

detention_split =
  detention_model_df %>%
  mutate(test_set = runif(n()) < 0.20)

# We also separate our observations based on the Boolean evaluation that we just created,
# leaving us with approximately 80% of our observations for training and 20% for testing:

detention_train =
  detention_split %>%
  filter(!test_set) %>%
  select(-test_set)

detention_test =
  detention_split %>%
  filter(test_set) %>%
  select(-test_set)

# Now that we have established our final analytical data frame and separated our 
# training and testing data, we can finally move into running our proposed regression! (OMG)

# Given that our outcome of interest is binary (i.e., whether or not a detention stay lasted 
# 90 days or more), we can follow a very similar approach to the one we used in Homework 6
# for the Washington Post homicide data:

# Using glm(), specifying family = binomial() since we have a binary outcome:

detention_regression =
  glm(
    prolonged_detention ~ age + gender + citizenship_group + criminality + trump,
    data = detention_train,
    family = binomial())

# Now that we fitted the regression model, we obtain the adjusted odds ratios just like in
# Homework 6. We can use broom::tidy() to obtain the coefficients and their standard errors.
# Since the coefficients are in log odds, we exponentiate them to obtain the actual odds ratios.
# We also calculate the 95% CI using the standard errors and then exponentiate the lower and upper limits:

detention_coefficients =
  detention_regression %>%
  broom::tidy() %>%
  mutate(odds_ratio = exp(estimate), conf_low = exp(estimate-1.96 * std.error),
    conf_high = exp(estimate+1.96 * std.error)) %>%
  select(term, odds_ratio, conf_low, conf_high, p.value)

# Odds ratios represent associations adjusted for the other variables included in the model,
# NOT directly establishing causality.

# Now, grabbing from Linear Models and Cross-Validation lectures, we use the fitted regression
# model to obtain predictions for the observations in our testing data set. Just like the logistic
# regression example from class, 'add_predictions()' gives us the predictions in log-odds scale, 
# so we need to use the inverse logit to convert them into the probabilities of prolonged detention:

detention_predictions =
  detention_test %>%
  add_predictions(detention_regression) %>%
  mutate(pred = boot::inv.logit(pred)) #'boot' allows us to obtain the probabilities

# Before evaluating our model's predictive performance, we get the proportion of
# prolonged detention stays in the training data. We can use this as a baseline for
# comparison. Thinking of it as askiing:
# What would our prediction error be if we assigned every observation the same
# probability, without taking any of its characteristics into account?

baseline_probability = mean(detention_train$prolonged_detention)

# As discussed during the Cross-Validation lecture, RMSE allows us to evaluate the accuracy of
# our predictions (and we want to know this). In this case, we calculate RMSE directl since we want
# to compare the observed binary outcomes to predicted probabilities (not log odds). A lower RMSE
# corresponds to better prediction accuracy:

detention_performance =
  detention_predictions %>%
  summarize(n_train = nrow(detention_train),
            n_test = n(),
            rmse = sqrt(mean((prolonged_detention - pred)^2)),
            baseline_rmse = sqrt(mean((prolonged_detention - baseline_probability)^2)),
            observed_pct = 100*mean(prolonged_detention),
            predicted_pct = 100*mean(pred))

###### Maybe we can delete this? Let's see how crowded the landing page looks and then we choose.

# Creating a function to obtain the observed and predicted percentages of prolonged
# detention across different population characteristics for our Shiny dashboard:

# Creating a function to obtain the observed and predicted percentages of prolonged
# detention across different population characteristics for our Shiny dashboard:

agg_groups = function(data, dimension_name) {
  data %>%
    group_by(trump, group) %>%
    summarize(
      n = n(),
      observed_pct = 100 * mean(prolonged_detention),
      predicted_pct = 100 * mean(pred),
      .groups = "drop") %>%
    mutate(dimension = dimension_name)
}

# Now we can apply our function to each of the variables of interest, and use bind_rows()
# to combine these data frames into
# one tidy data frame that we can filter using our dashboard inputs:

detention_groups =
  bind_rows(
    detention_predictions %>%
      mutate(group = "All stays") %>%
      agg_groups("Overall"),
    detention_predictions %>%
      mutate(group = as.character(criminality)) %>%
      agg_groups("Criminality"),
    detention_predictions %>%
      mutate(group = as.character(citizenship_group)) %>%
      agg_groups("Country of Citizenship"),
    detention_predictions %>%
      mutate(group = as.character(gender)) %>%
      agg_groups("Gender"))

# Note that these percentages correspond to the actual composition of the testing data within each group

# As an additional way to visualize our model's predictive powe, we compare the distribution of
# predicted probabilities between observations that experienced prolonged detention and those that did not:

det_pred_fig =
  detention_predictions %>%
  mutate(
    prolonged_detention = factor(
      prolonged_detention,
      levels = c(0, 1),
      labels = c("Non-prolonged", "Prolonged"))) %>%
  ggplot(aes(x = prolonged_detention, y = pred, fill = prolonged_detention)) +
  geom_violin(alpha = 0.5) +
  geom_boxplot(width = 0.1) +
  labs(
    title = "Distribution of Predicted Probabilities",
    subtitle = "Logistic Regression Predictions Using the Testing Data",
    x = "Observed Detention Outcome",
    y = "Predicted Probability of Prolonged Detention"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Visualizing:

det_pred_fig

# Saving:

ggsave(
  "part2_regression/regression_shiny/det_pred_fig.png",
  plot = det_pred_fig,
  width = 8,
  height = 5
)

# Lastly, in order to remain consistent with the process my teammates used for Part 1,
# we can save the results that we need for our regression page in an RDS file. This way,
# our website will not need to load the original detention data or fit the regression model
# every time it runs:

results =
  list(
    flow = choices,
    missing_overall = missing_overall,
    missing_by_trump = missing_by_trump,
    eda = detention_eda,
    eda_trump = detention_eda_trump,
    coefficients = detention_coefficients,
    performance = detention_performance,
    groups = detention_groups,
    first_date = first_date,
    last_admission = last_admission,
    data_cutoff = data_cutoff,
    period_cutoff = period_cutoff,
    threshold = prolonged,
    prevalence = mean(detention_model_df$prolonged_detention)
  )


# And finally, we save our results:

write_rds(results, output_path)


# The End :) (of Part 2 at least)