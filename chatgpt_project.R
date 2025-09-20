install.packages("scales")
install.packages("vctrs")
install.packages("ggplot2")
library(ggplot2)
install.packages("cowplot")
library(cowplot)
install.packages("readxl")
library(readxl)
install.packages("ggpubr")
library(ggpubr)
install.packages("dplyr")
library(dplyr)
install.packages("geomtextpath")
library(geomtextpath)


torts_dat <- read.csv("G:/My Drive/Computational/chatgpt_project/torts.csv")
con_law_dat <- read.csv("G:/My Drive/Computational/chatgpt_project/con_law.csv")
emp_ben_dat <- read_excel("G:/My Drive/Computational/chatgpt_project/employee_benefits.xlsx")
taxation_dat <- read.csv("G:/My Drive/Computational/chatgpt_project/taxation.csv")
taxation_dat_alt <- read.csv("G:/My Drive/Computational/chatgpt_project/taxation_full.csv")



# Create plot function
plot_histogram <- function(dat, col, chat_gpt_result, xlab, vjust_def = 0.5, hjust_def = 0.4) {
  mu <- dat %>% 
    summarise(grp.mean = median(col))
  mu
  
  percentile <- (1 - mean(col >= chat_gpt_result)) * 100
  percentile_rounded <- ceiling(percentile)
  percentile_text <- paste("P(", percentile_rounded, ")", sep = "")
  
  plot <- ggplot(dat, aes(x = col)) +
  geom_density(alpha = 0.4, fill = "lightgray") +
    geom_textvline(label = percentile_text, aes(xintercept = chat_gpt_result), linetype = "solid", color = "dark red", vjust = vjust_def, hjust = hjust_def) +
    geom_vline(aes(xintercept = grp.mean),
               data = mu, linetype = "dashed") +
    theme(axis.title.y=element_blank()) +
    xlab(xlab)
  
  return (plot)
}

# # # TORTS
torts_mc_plot <- plot_histogram(torts_dat, torts_dat$MC, 6, "Multiple Choice")
torts_mc_plot
torts_eq1_plot <- plot_histogram(torts_dat, torts_dat$EQ1, 23, "Issue Spotter 1")
torts_eq1_plot
torts_eq2_plot <- plot_histogram(torts_dat, torts_dat$EQ2, 29, "Issue Spotter 2", hjust_def = 0.7)
torts_eq2_plot
torts_policy_plot <- plot_histogram(torts_dat, torts_dat$Policy, 3, "Policy Question")
torts_policy_plot
torts_total_plot <- plot_histogram(torts_dat, torts_dat$Total, 73, "Total")
torts_total_plot

# Use the 'cowplot' package to arrange plots horizontally
torts_grid_1 <- plot_grid(torts_mc_plot, torts_eq1_plot, torts_eq2_plot, 
          ncol = 3, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/torts_grid_1.png", 
       torts_grid_1, width = 7.5, height = 2, dpi = 300)

torts_grid_2 <- plot_grid(torts_policy_plot, torts_total_plot, 
                        ncol = 2, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/torts_grid_2.png", 
       torts_grid_2, width = 5, height = 2, dpi = 300)




# # # CON LAW
con_law_mc_plot <- plot_histogram(con_law_dat, con_law_dat$mc, 21, "Multiple Choice", hjust_def = 0.1)
con_law_mc_plot
con_law_is_plot <- plot_histogram(con_law_dat, con_law_dat$issue_spotter_raw, 7, "Issue Spotter")
con_law_is_plot
con_law_theo_plot <- plot_histogram(con_law_dat, con_law_dat$theo_raw, 14, "Policy Question", -.5)
con_law_theo_plot
con_law_total_plot <- plot_histogram(con_law_dat, con_law_dat$total, 55.2, "Total", hjust_def = 0.5)
con_law_total_plot

# Use the 'cowplot' package to arrange plots horizontally
con_law_grid_1 <- plot_grid(con_law_mc_plot, con_law_is_plot, 
                          ncol = 2, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/con_law_grid_1.png", 
       con_law_grid_1, width = 5, height = 2, dpi = 300)

con_law_grid_2 <- plot_grid(con_law_theo_plot, con_law_total_plot, 
                          ncol = 2, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/con_law_grid_2.png", 
       con_law_grid_2, width = 5, height = 2, dpi = 300)



# # # EMPLOYEE BENEFITS
emp_ben_is1_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q1, 19, "Issue Spotter 1", vjust_def = 1)
emp_ben_is1_plot
emp_ben_is2_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q2, 8, "Issue Spotter 2")
emp_ben_is2_plot
emp_ben_sa1_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q3, 3, "Short Answer 1", hjust_def = 0.5)
emp_ben_sa1_plot
emp_ben_sa2_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q4, 4, "Short Answer 2", hjust_def = 0.3)
emp_ben_sa2_plot
emp_ben_sa3_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q5, 0, "Short Answer 3", hjust_def = 0.3)
emp_ben_sa3_plot
emp_ben_sa4_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q6, 3, "Short Answer 4", hjust_def = 0.6)
emp_ben_sa4_plot
emp_ben_sa5_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$q7, 9, "Short Answer 5", hjust_def = 0.2)
emp_ben_sa5_plot
emp_ben_total_plot <- plot_histogram(emp_ben_dat, emp_ben_dat$weighted_average, .315077, "Total", hjust_def = 0.6)
emp_ben_total_plot

# Use the 'cowplot' package to arrange plots horizontally
emp_ben_grid_1 <- plot_grid(emp_ben_is1_plot, emp_ben_is2_plot, emp_ben_sa1_plot,
                            ncol = 3, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/emp_ben_grid_1.png", 
       emp_ben_grid_1, width = 7.5, height = 2, dpi = 300)

emp_ben_grid_2 <- plot_grid(emp_ben_sa2_plot, emp_ben_sa3_plot, emp_ben_sa4_plot,
                            ncol = 3, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/emp_ben_grid_2.png", 
       emp_ben_grid_2, width = 7.5, height = 2, dpi = 300)

emp_ben_grid_2 <- plot_grid(emp_ben_sa5_plot, emp_ben_total_plot,
                            ncol = 2, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/emp_ben_grid_3.png", 
       emp_ben_grid_2, width = 5, height = 2, dpi = 300)




# # # ALTERNATIVE TAXATION ANALYSIS
taxation_dat_alt_clean <- taxation_dat_alt[taxation_dat_alt$id != "q_type" & taxation_dat_alt$id != "answers" & taxation_dat_alt$id != "chatgpt_cor" & taxation_dat_alt$id != "Chatgpt_ranked",]
taxation_neither = taxation_dat_alt_clean[, c("id", "Pts")]
taxation_neither$total = 0
taxation_math = taxation_dat_alt_clean[, c("id", "Pts")]
taxation_math$total = 0
taxation_numbers_only = taxation_dat_alt_clean[, c("id", "Pts")]
taxation_numbers_only$total = 0
taxation_numbers_or_math = taxation_dat_alt_clean[, c("id", "Pts")]
taxation_numbers_or_math$total = 0
taxation_no_math = taxation_dat_alt_clean[, c("id", "Pts")]
taxation_no_math$total = 0
math_count = 0

for (i in 1:60) {
  column <- paste0("Q", i)
  column_pts = paste0("Q", i, ".Pts")
  if (is.na(taxation_dat_alt[71, column])) {
    #print(column)
    next
  }
  
  if (taxation_dat_alt[71,column] == "neither") {
    for (i in 1:nrow(taxation_neither)) {
      taxation_neither[i, "total"] = taxation_neither[i, "total"] + as.numeric(taxation_dat_alt_clean[i, column_pts])
    }
  }

  if (taxation_dat_alt[71,column] == "math, numbers") {
    math_count = math_count + 1
    for (i in 1:nrow(taxation_math)) {
      taxation_math[i, "total"] = taxation_math[i, "total"] + as.numeric(taxation_dat_alt_clean[i, column_pts])
    }
  }
  
  if (taxation_dat_alt[71,column] == "numbers") {
    for (i in 1:nrow(taxation_numbers_only)) {
      taxation_numbers_only[i, "total"] = taxation_numbers_only[i, "total"] + as.numeric(taxation_dat_alt_clean[i, column_pts])
    }
  }
  
  if ((taxation_dat_alt[71,column] == "numbers") | (taxation_dat_alt[71,column] == "math, numbers")) {
    for (i in 1:nrow(taxation_numbers_or_math)) {
      taxation_numbers_or_math[i, "total"] = taxation_numbers_or_math[i, "total"] + as.numeric(taxation_dat_alt_clean[i, column_pts])
    }
  }
  
  if ((taxation_dat_alt[71,column] == "numbers") | (taxation_dat_alt[71,column] == "neither")) {
    for (i in 1:nrow(taxation_no_math)) {
      taxation_no_math[i, "total"] = taxation_no_math[i, "total"] + as.numeric(taxation_dat_alt_clean[i, column_pts])
    }
  }
}


# # # TAxATION
taxation_math_plot <- plot_histogram(taxation_math, taxation_math$total, 8, "Math")
taxation_math_plot
taxation_numerical_plot <- plot_histogram(taxation_numbers_only, taxation_numbers_only$total, 5, "Numerical (Non-Mathematical) Questions")
taxation_numerical_plot
taxation_neither_plot <- plot_histogram(taxation_neither, taxation_neither$total, 11, "Neither")
taxation_neither_plot
taxation_no_math_plot <- plot_histogram(taxation_no_math, taxation_no_math$total, 16, "No Math")
taxation_no_math_plot

taxation_all_plot = plot_histogram(taxation_dat, taxation_dat$score, 24, "Total")
taxation_all_plot

ggsave("G:/My Drive/Computational/chatgpt_project/taxation_plot.png", 
       taxation_mc_plot, width = 2.5, height = 2, dpi = 300)

# Use the 'cowplot' package to arrange plots horizontally
taxation_grid <- plot_grid(taxation_math_plot, taxation_no_math_plot, taxation_all_plot, 
                          ncol = 3, align = "h", axis = "tb")

ggsave("G:/My Drive/Computational/chatgpt_project/taxation_grid.png", 
       taxation_grid, width = 7.5, height = 2, dpi = 300)





# # # Bootstrap to see which version of ChatGPT is better
# Create data for each student
student1_data <- rep(c(1, 0), c(44, 51))
student2_data <- rep(c(1, 0), c(51, 44))

# Define the number of bootstrap samples
n_samples <- 100000

# Create an empty vector to store the difference in means
diff_means <- numeric(n_samples)

# Perform bootstrap resampling and calculate the mean difference
for (i in 1:n_samples) {
  student1_sample <- sample(student1_data, size = length(student1_data), replace = TRUE)
  student2_sample <- sample(student2_data, size = length(student2_data), replace = TRUE)
  diff_means[i] <- mean(student1_sample) - mean(student2_sample)
}

# Calculate the p-value
p_value <- mean(diff_means > 0)

# Print the p-value
p_value




# # # Bootstrap whether MC is better than chance
# Set the number of questions and choices per question
num_questions <- 29
num_choices <- 4

# Set the number of correct answers
correct_answers <- 8

# Set the number of simulations for bootstrapping
num_simulations <- 100000

# Create an empty vector to store the results of the simulations
simulation_results <- numeric(num_simulations)

# Use a for loop to conduct the bootstrap simulations
for (i in 1:num_simulations) {
  # Draw a random sample of answers from a uniform distribution
  simulated_answers <- sample(1:num_choices, num_questions, replace = TRUE)
  # Count the number of correct answers in the simulated sample
  simulated_correct_answers <- sum(simulated_answers == 1)
  # Store the result in the simulation_results vector
  simulation_results[i] <- simulated_correct_answers
}

# Calculate the p-value as the proportion of simulated results that are greater than or equal to the observed number of correct answers
p_value <- mean(simulation_results >= correct_answers)

# Print the p-value
print(p_value)
