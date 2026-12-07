rm(list = ls())

# Import libraries
library(tidyverse)
library(igraph)
library(patchwork)

# Set seed
set.seed(211)

# Generate students' school preferences and schools' student priority list ####
# Matching market (Based on Cerrone et al., 2024)
generate_student_school_list <- function(num_schools, num_seats) {
  
  # Number of students
  num_students <- num_schools * num_seats
  
  # Student preferences
  student_pref <- t(replicate(num_students, sample(1:num_schools)))
  
  # School priorities
  school_priority <- t(replicate(num_schools, sample(1:num_students)))
  
  # Number of seats available per school
  seats_avail <- rep(num_seats, num_schools)
  
  return(list(
    num_students = num_students,
    num_schools = num_schools,
    student_pref = student_pref,
    school_priority = school_priority,
    seats_avail = seats_avail
  ))
}

# 5 schools, 2 seats each, 10 students total
market <- generate_student_school_list(5, 2)
market

# Write two main algorithms: DA and EADA ####
## Deferred Acceptance (DA) ====
DA <- function(market, interrupter_pairs = matrix(FALSE, nrow = market$num_students, ncol = market$num_schools)) {

  # Set the objects
  num_students <- market$num_students
  num_schools <- market$num_schools
  student_pref <- market$student_pref
  school_priority <- market$school_priority
  seats_avail <- market$seats_avail
  
  # School ranks students based on their priority list (contains student IDs)
  # rank_mx: row is school, columns are students, values are rankings 1 to 10 (example)
  rank_mx <- matrix(NA, nrow = num_schools, ncol = num_students)
  for (s in 1:num_schools) {
    rank_mx[s, school_priority[s, ]] <- 1:num_students
  }
  
  # Next school each student applies to
  next_school <- rep(1, num_students)
  
  # Current student matches (0 means unmatched)
  student_match <- rep(0, num_students)
  
  # Keep track of rejections to identify interrupters
  # Interrupters: Students who proposed to school j initially but are rejected by school j later
  rejects <- list()
  round <- 0
  
  # Start DA algorithm
  # Check if there are any unmatched students who have not been matched to remaining schools
  while(any(student_match == 0 & next_school <= num_schools)) {
    # Round number
    round <- round + 1
    
    # Identify unmatched students who have not been matched to remaining schools
     unmatched_students <- which(student_match == 0 & next_school <= num_schools)
    
    # Each unmatched student proposes to first choice or their next school preference
    for (i in unmatched_students) {
      # Skip schools that have waived during EADA
      # TRUE = rejected, FALSE = apply
      while(next_school[i] <= num_schools && interrupter_pairs[i, student_pref[i, next_school[i]]]) {
        next_school[i] <- next_school[i] + 1
      }
      
      if (next_school[i] <= num_schools) {
        school <- student_pref[i, next_school[i]]
        next_school[i] <- next_school[i] + 1
        # Match student to this school
        student_match[i] <- school
      }
    }
     
    # School will review held students and keep highest priority student who applies
    # Everyone else is rejected
    round_rejects <- list()
     
    for (j in 1:num_schools) {
      # Which students proposed to school j?
      applicants <- which(student_match == j)
      
      if (length(applicants) > seats_avail[j]) {
        # Sort students by school priority ranking
        sort_applicants <- applicants[order(rank_mx[j, applicants])]
        
        # Keep top students based on seat availability for school j and reject everyone else
        kept_applicants <- sort_applicants[1:seats_avail[j]]
        rejected_applicants <- sort_applicants[(seats_avail[j] + 1):length(sort_applicants)]
        student_match[rejected_applicants] <- 0 # unmatched
        
        # Held and rejected students for each school in each round
        round_rejects[[as.character(j)]] <- data.frame(
          student = rejected_applicants,
          school = j,
          round = round,
          held_applicants = I(rep(list(kept_applicants), length(rejected_applicants)))
        )
      }
    }
    if(length(round_rejects) > 0) {
      rejects[[round]] <- do.call(rbind, round_rejects)
    }
    
  }
  # Return a list of student match, rejected applicants, and number of rounds needed
  return(list(
    student_match = student_match, 
    rejects = rejects,
    rounds = round
  ))
}

# Test DA function
DA(market)

## Efficiency Adjusted Deferred Acceptance (EADA) ====
### Students who proposed to school j initially but are rejected by school j later are removed
### Interrupter student must have had another student be rejected from school j in a previous round as well
EADA <- function(market) {
  # Set the objects
  num_students <- market$num_students
  num_schools <- market$num_schools
  
  # Interrupter pairs empty matrix (student, school)
  interrupter_pairs <- matrix(FALSE, nrow = num_students, ncol = num_schools)
  
  repeat {
    # Run Deferred Acceptance to identify interrupter pairs
    results <- DA(market, interrupter_pairs)
    
    # Remove rounds with no rejections
    rounds_rejects <- Filter(Negate(is.null), results$rejects)
    
    # Make rejected applicants into dataframe
    rejects <- do.call(rbind, rounds_rejects)
    # No rejected applicants, then break
    if(is.null(rejects) || nrow(rejects) == 0) break
    
    # If there are interrupters:
    interrupters <- list()
    
    # Check each rejected applicant and school in each round
    for (m in 1:nrow(rejects)) {
      student_r <- rejects[m, "student"]
      school_r <- rejects[m, "school"]
      round_r <- rejects[m, "round"]
      
      # Check if another student was rejected at earlier step
      earlier_rejects <- rejects[rejects[,"school"] == school_r & rejects[,"round"] < round_r, ,drop = FALSE]
      # Check who was held in an earlier round and were rejected. Save the student and school as interrupter pair.
      if (nrow(earlier_rejects) > 0) {
        held_earlier <- unique(unlist(earlier_rejects$held_applicants))
        if (student_r %in% held_earlier) {
        interrupters[[length(interrupters) + 1]] <- c(
          student = student_r,
          school = school_r,
          final_rejected_round = round_r
        )
      }                               
      }
    }
    # If no interrupters exist, then break
    if (length(interrupters) == 0) break
    
    # Save interrupter pairs into dataframe
    interrupt_df <- unique(do.call(rbind, interrupters))
    
    # Find last interrupter
    max_int_round <- max(interrupt_df[,"final_rejected_round"])
    last_interrupter <- interrupt_df[interrupt_df[,"final_rejected_round"] == max_int_round, , drop = FALSE]
    
    # Remove the interrupter pair and repeat EADA
    for (k in 1:nrow(last_interrupter)) {
      i <- last_interrupter[k, "student"]
      j <- last_interrupter[k, "school"]
      interrupter_pairs[i, j] <- TRUE
    }
  }
  return(student_match = results$student_match)
}

# Test EADA function
EADA(market)
DA(market)

# Find position of student's school assignment to their preference ####
student_pref_rank <- function(student_match, student_pref) {
  num_students <- nrow(student_pref)
  ranks <- numeric(num_students)
  # Rank student assignment and student preference
  for (i in 1:num_students) {
    ranks[i] <- match(student_match[i], student_pref[i, ])
  }
  return(ranks)
}

# Check DA and EADA student ranks
DA_student_match <- DA(market)$student_match
EADA_student_match <- EADA(market)

DA_rank <- student_pref_rank(DA_student_match, market$student_pref)
EADA_rank <- student_pref_rank(EADA_student_match, market$student_pref)

DA_rank
EADA_rank

# Check student preference ranks to see if weak Pareto dominance exists ####
## EADA ranking should be same or better than DA
## Weak Pareto dominance since EADA and DA are different mechanism
pareto_dominance <- function(match1, match2, student_pref) {
  rank1 <- student_pref_rank(match1, student_pref)
  rank2 <- student_pref_rank(match2, student_pref)
  return(all(rank1 <= rank2)) # will return TRUE if every student has same or better ranking in match1 over match2
}

pareto_dominance(EADA_student_match, DA_student_match, market$student_pref)

# Check Pareto efficiency of DA and EADA ####
## EADA should be Pareto efficient. DA tends to be not Pareto efficient
### b/c students can trade schools and potentially be "better off" and no one "worse off"
pareto_efficiency <- function(student_match, student_pref) {
  # Number of students
  num_students <- nrow(student_pref)
  
  # Stop function if any student is unmatched
  stopifnot(all(student_match > 0))
  
  # Convert preferences into rankings of schools
  rank_mx <- t(apply(student_pref, 1, order))
  
  # Check if one student prefers another student's school over their assigned school
  graph_mx <- matrix(
    0, nrow = num_students,
    ncol = num_students
  )
  # 1 = student i prefers student j's school over their own school, 0 = otherwise
  for (i in 1:num_students) {
    for (j in 1:num_students) {
      if(rank_mx[i, student_match[j]] < rank_mx[i, student_match[i]]) {
        graph_mx[i, j] <- 1
      }
    }
  }
  # Create a graph showing whether students can trade schools
  graph <- graph_from_adjacency_matrix(graph_mx, mode = "directed")
  
  # Return 1 if no trading cycle exists, 0 if trading cycle exists
  # If student 9->10 and student 10 -> 9 can trade to each other, the algorithm is Pareto inefficient
  return(as.integer(is_dag(graph)))
}

# Test Pareto Efficiency function
pareto_efficiency(DA(market)$student_match, market$student_pref)
pareto_efficiency(EADA(market), market$student_pref)

# Manipulation Implementation ####
## Top-Dropping (Shirakawa, 2025) ====
### Top-dropping: moving first choice to lower positions in hopes of getting better preferences
### Providing different combinations of top-dropping
top_dropping <- function(student_pref) {
  num_schools <- length(student_pref)
  
  td_manipulate <- list()
  
  for (k in 2:num_schools) {
    td_manipulate[[k-1]] <- append(
      student_pref[-1],
      student_pref[1],
      after = k-1
    )
  }
  return(td_manipulate)
}

top_dropping(market$student_pref[1, ])

## Second Choice Manipulation (PROPOSED) ====
### Safe second choice: Keeping most preferred and popular school first and less popular school for a 'safe' second choice
### Not safe second choice: manipulated second choice is equally as popular or more popular than true first choice
### second_choice(): promoting third or lower ranking school into second choice (no popularity yet)
second_choice <- function(student_pref) {
  num_schools <- length(student_pref)
  
  # Remove school k from current position and move after first position
  sc_manipulate <- lapply(3:num_schools, function(k) {
    append(
      student_pref[-k],
      student_pref[k],
      after = 1
    )
  })
  return(sc_manipulate)
}
second_choice(market$student_pref[1, ])

# Find the less popular schools to figure out second choice ordering
## Compute popularity of each school relative to number of seats
popular_schools <- function(market) {
  # Count number of student preferences have school k at first position
  first_choice_count <- tabulate(
    market$student_pref[,1],
    nbins = market$num_schools
  )
  # Divide first choice count / number of seats available per school
  popularity <- first_choice_count / market$seats_avail
  
  return(popularity)
}
popular_schools(market)

# Safe Second Choice with school popularity
safe_second_choice <- function(market, student) {
  # Student true preference
  student_pref <- market$student_pref[student, ]
  
  # Compute popularity of each school relative to number of seats
  popularity <- popular_schools(market)
  
  # Second choice function
  sc_manipulate <- second_choice(student_pref)
  
  # Safe second choice manipulation
  safe_sc_manipulate <- lapply(sc_manipulate, function(misreport) {
    safe <- popularity[misreport[2]] < popularity[student_pref[1]]
    
    # misreport: second choice, safe = whether misreport is a safe second choice (less popular school)
    return(list(misreport = misreport,
                safe = safe))
  })
  return(safe_sc_manipulate)
}
safe_second_choice(market, student = 1)

# Evaluate students' matching assignments with manipulations
evaluate_manipulation <- function(market, student, misreport,
                                  mechanism, true_student_match) {
  
  # Original true preference
  true_student_pref <- market$student_pref
  
  # Manipulated Market
  manipulated_market <- market
  
  # Change student's true school preference to misreported preference
  manipulated_market$student_pref[student, ] <- misreport
  
  # Run the mechanism
  if (mechanism == "DA") {
    manipulated_student_match <- DA(manipulated_market)$student_match
  } else if (mechanism == "EADA") {
    manipulated_student_match <- EADA(manipulated_market)
  }
  
  # Compare rankings with truth and manipulated matches and true preferences
  true_ranking <- student_pref_rank(true_student_match, true_student_pref)
  manipulated_ranking <- student_pref_rank(manipulated_student_match, true_student_pref)
  
  # Ranking Change (does manipulation get you a better school?)
  # rank_change > 0: profitable (yes it does)
  # rank_change = 0: same (same school)
  # rank_change < 0: harmful (no you get a worse school)
  # Comparing against same mechanism
  rank_change <- true_ranking[student] - manipulated_ranking[student]
  
  # Check against DA true match
  DA_true_match <- DA(market)$student_match
  
  return(data.frame(
    student = student,
    mechanism = mechanism,
    misreport = paste(misreport, collapse = ","),
    true_school_assign = true_student_match[student],
    manipulated_school_assign = manipulated_student_match[student],
    true_ranking = true_ranking[student],
    manipulated_ranking = manipulated_ranking[student],
    rank_change = rank_change,
    profitable = rank_change > 0,
    harmful = rank_change < 0,
    unchanged = rank_change == 0,
    pareto_efficient = pareto_efficiency(manipulated_student_match, true_student_pref),
    pareto_dominant = pareto_dominance(manipulated_student_match, DA_true_match, true_student_pref),
    num_students_harmed = sum(manipulated_ranking > true_ranking),
    num_students_improved = sum(manipulated_ranking < true_ranking)
  ))
}

# Evaluate market containing manipulations/misreports ####
evaluate_market <- function(market, mechanism) {
  # Truthful reporting
  if (mechanism == "DA") {
    true_student_match <- DA(market)$student_match
  } else if (mechanism == "EADA") {
    true_student_match <- EADA(market)
  }
  results <- list()
  k <- 1
  
  # Manipulations
  for (i in 1:market$num_students) {
    student_pref <- market$student_pref[i, ]
    
    # Top-dropping
    td_manipulate <- top_dropping(student_pref)
    
    for (misreport in td_manipulate) {
      result <- evaluate_manipulation(market, i, misreport, 
                                      mechanism, true_student_match)
      result$manipulation <- "Top dropping"
      result$safe <- NA
      
      results[[k]] <- result
      k <- k + 1
    }
    
    # Second choice manipulation
    sc_manipulate <- safe_second_choice(market, i)
    
    for (sc in sc_manipulate) {
      result <- evaluate_manipulation(market, i, sc$misreport,
                                      mechanism, true_student_match)
      
      result$manipulation <- "Second Choice"
      result$safe <- sc$safe
      
      results[[k]] <- result
      k <- k + 1
    }
  }
  return(do.call(rbind, results))
}

# Run DA and EADA
DA_results <- evaluate_market(market, "DA")
EADA_results <- evaluate_market(market, "EADA")
results <- rbind(DA_results, EADA_results)

# Results from one market (5 schools, 10 students)
# Count number of manipulations per mechanism
table(results$mechanism, results$manipulation)

# Number of profitable manipulations
results %>%
  filter(profitable == TRUE)

# Number of profitable manipulations by EADA and manipulation
# Top-dropping
results %>%
  filter(profitable == TRUE) %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Top dropping")

# Second Choice Manipulation
results %>%
  filter(profitable == TRUE) %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Second Choice")

# Safe Second Choice Manipulation
results %>%
  filter(profitable == TRUE) %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Second Choice") %>%
  filter(safe == TRUE)

# Compute various statistics for each manipulation
manipulation_stats_one_market <- results %>%
  group_by(mechanism, manipulation) %>%
  summarise(
    num_misreports = n(),
    profitable_percent = mean(profitable) * 100,
    harmful_percent = mean(harmful) * 100,
    pareto_efficient_percent = mean(pareto_efficient) * 100,
    pareto_dominant_percent = mean(pareto_dominant) * 100,
    mean_rank_change = mean(rank_change),
    mean_students_harmed = mean(num_students_harmed),
    .groups = "drop"
  )
manipulation_stats_one_market

# Summary Statistics for Safe and Not Safe Second Choice
second_choice_stats_one_market <- results %>%
  filter(manipulation == "Second Choice") %>%
  group_by(mechanism, safe) %>%
  summarise(
    num_misreports = n(),
    profitable_percent = mean(profitable) * 100,
    harmful_percent = mean(harmful) * 100,
    pareto_efficient_percent = mean(pareto_efficient) * 100,
    pareto_dominant_percent = mean(pareto_dominant) * 100,
    mean_rank_change = mean(rank_change),
    mean_students_harmed = mean(num_students_harmed),
    .groups = "drop"
  )
second_choice_stats_one_market

# Conduct simulation for different conditions; 100 runs per condition
num_simulations <- 100

simulation_design <- expand_grid(
  num_schools = c(5, 10),
  num_seats = c(1, 2, 4),
  simulation = 1:num_simulations
) %>%
  mutate(num_students = num_schools * num_seats,
         market_id = row_number(),
         market = map2(
    num_schools, num_seats, generate_student_school_list
  ))

handlers("txtprogressbar")

with_progress({
  p <- progressor(steps = nrow(simulation_design))
  # Run simulation study for each condition and mechanism
  simulation_design <- simulation_design %>%
  mutate(
    results = future_pmap(
      list(market, market_id, simulation),
      function(market, market_id, simulation) {
        
        results <- bind_rows(
          evaluate_market(market, "DA"),
          evaluate_market(market, "EADA")
        )
        
        p(message = paste("Completed market", market_id))
        
        return(results)
      },
        .options = furrr_options(
          seed = TRUE,
          packages = c("dplyr", "igraph"),
          scheduling = 4
        )
    )
  )
})

# Compile simulation results
plan(sequential)
simulation_results <- simulation_design %>%
  select(-market) %>%
  unnest(results) %>%
  mutate(
    harmful = rank_change < 0,
    unchanged = rank_change == 0
  )

# Save simulation results so do not need to run it again
saveRDS(simulation_design, "simulation_design.rds")
saveRDS(simulation_results, "simulation_results.rds")

# Import simulation results
simulation_design <- readRDS("simulation_design.rds")
simulation_results <- readRDS("simulation_results.rds")

# Number of misreports
simulation_results %>%
  group_by(num_schools, num_seats, num_students) %>%
  summarise(
    num_markets = n_distinct(market_id),
    num_misreports = n(),
    .groups = "drop"
  )

# Manipulation Outcomes by Mechanism
manipulation_outcomes <- simulation_results %>%
  group_by(mechanism, manipulation) %>%
  summarise(
    num_misreports = n(),
    num_profitable = sum(profitable),
    profitable_percent = mean(profitable) * 100,
    harmful_percent = mean(harmful) * 100,
    unchanged_percent = mean(unchanged) * 100,
    pareto_efficient_percent = mean(pareto_efficient) * 100,
    pareto_dominant_percent = mean(pareto_dominant) * 100,
    mean_rank_change = mean(rank_change),
    mean_students_harmed = mean(num_students_harmed),
    .groups = "drop"
  )
manipulation_outcomes

second_choice_outcomes <- simulation_results %>%
  filter(manipulation == "Second Choice") %>%
  group_by(mechanism, safe) %>%
  summarise(
    num_misreports = n(),
    num_profitable = sum(profitable),
    profitable_percent = mean(profitable) * 100,
    harmful_percent = mean(harmful) * 100,
    unchanged_percent = mean(unchanged) * 100,
    pareto_efficient_percent = mean(pareto_efficient) * 100,
    pareto_dominant_percent = mean(pareto_dominant) * 100,
    mean_rank_change = mean(rank_change),
    mean_students_harmed = mean(num_students_harmed),
    .groups = "drop"
  )
second_choice_outcomes

# Market outcomes by manipulation
market_stats <- simulation_results %>%
  filter(mechanism == "EADA",
         manipulation == "Second Choice") %>%
  group_by(num_schools, num_seats, market_id) %>%
  summarise(manipulable = any(profitable),
            safe_manipulable = any(profitable & safe),
            num_profitable = sum(profitable),
            num_safe_profitable = sum(profitable & safe),
            .groups = "drop")
market_stats_overall <- market_stats %>%
  group_by(num_schools, num_seats) %>%
  summarise(num_markets = n(),
            manipulable_markets = sum(manipulable),
            manipulable_percent = mean(manipulable) * 100,
            safe_manipulable_markets = sum(safe_manipulable),
            safe_manipulable_percent = mean(safe_manipulable) * 100,
            .groups = "drop")
market_stats_overall

# Student outcomes for Second Choice
second_choice_student_stats <- simulation_results %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Second Choice") %>%
  group_by(num_schools, num_seats, market_id, student) %>%
  summarise(manipulable = any(profitable),
            safe_manipulable = any(profitable & safe),
            .groups = "drop")
second_choice_student_stats

# Second choice table with profitable misreports
second_choice_table_profit <- simulation_results %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Second Choice") %>%
  filter(profitable == TRUE) %>%
  group_by(safe) %>%
  summarise(num_profitable = n(),
            efficient_percent = mean(pareto_efficient) * 100,
            dominant_percent = mean(pareto_dominant) * 100,
            mean_students_harmed = mean(num_students_harmed),
            mean_students_improved = mean(num_students_improved))
second_choice_table_profit

# Unique profitable students in second choice manipulation
profitable_students <- simulation_results %>%
  filter(mechanism == "EADA") %>%
  filter(manipulation == "Second Choice") %>%
  group_by(market_id, simulation, num_schools, num_seats) %>%
  summarise(num_students = n_distinct(student),
    # Number of misreports
    num_safe_misreports = sum(safe),
    num_not_safe_misreports = sum(!safe),
    
    # Number of profitable misreports
    num_safe_profitable_misreports = sum(profitable & safe),
    num_not_safe_profitable_misreports = sum(profitable & !safe),
    
    # Number of unique profitable students
    num_safe_profitable_students = n_distinct(student[profitable & safe]),
    num_not_safe_profitable_students = n_distinct(student[profitable & !safe]),
    
    # Percentage of profitable students
    safe_profitable_percent = num_safe_profitable_students / num_students * 100,
    not_safe_profitable_percent = num_not_safe_profitable_students / num_students * 100,
            .groups = "drop")

# Compute average profitable students across markets
market_profitable_students <- profitable_students %>%
  group_by(num_schools, num_seats) %>%
  summarise(
    num_markets = n(),
    mean_students = mean(num_students),
    
    # Average number of misreports
    mean_safe_misreports = mean(num_safe_misreports),
    mean_not_safe_misreports = mean(num_not_safe_misreports),
    
    # Average number of profitable misreports
    mean_safe_profitable_misreports = mean(num_safe_profitable_misreports),
    mean_not_safe_profitable_misreports = mean(num_not_safe_profitable_misreports),
    
    # Average number of profitable students
    mean_safe_profitable_students = mean(num_safe_profitable_students),
    mean_not_safe_profitable_students = mean(num_not_safe_profitable_students),
    
    # Average percentage of profitable students
    mean_safe_profitable_percent = mean(safe_profitable_percent),
    mean_not_safe_profitable_percent = mean(not_safe_profitable_percent),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
market_profitable_students

# Plot profitability rate of misreports
misreport_profitability <- profitable_students %>%
  mutate(safe_rate = if_else(
    num_safe_misreports > 0,
    num_safe_profitable_misreports / num_safe_misreports * 100,
    NA_real_
  ),
  
  not_safe_rate = if_else(
    num_not_safe_misreports > 0,
    num_not_safe_profitable_misreports / num_not_safe_misreports * 100,
    NA_real_
  )
  ) %>%
  group_by(num_schools, num_seats) %>%
  summarise(
    `Safe` = mean(safe_rate, na.rm = TRUE),
    `Not Safe` = mean(not_safe_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(Safe, `Not Safe`),
               names_to = "type",
               values_to = "percentage")

misreport_plot <- ggplot(misreport_profitability,
                         aes(x = factor(num_seats),
                             y = percentage, fill = type)) +
  geom_col(position = "dodge", width = 0.7) +
  facet_wrap(~num_schools, labeller = labeller(
    num_schools = function(x) paste(x, "Schools")
  )) + 
  labs(title = "(a) Profitability of Second-Choice Manipulation",
       x = "Seats Per School", y = "Percentage of Profitable Misreports",
       fill = NULL) +
  theme_bw()
misreport_plot

# Percentage of Profitable Students
student_profitability <- market_profitable_students %>%
  select(num_schools, num_seats, Safe = mean_not_safe_profitable_students,
         `Not Safe` = mean_not_safe_profitable_students) %>%
  pivot_longer(cols = c(Safe, `Not Safe`),
               names_to = "type",
               values_to = "percentage")

student_plot <- ggplot(student_profitability,
                         aes(x = factor(num_seats),
                             y = percentage, fill = type)) +
  geom_col(position = "dodge", width = 0.7) +
  facet_wrap(~num_schools, labeller = labeller(
    num_schools = function(x) paste(x, "Schools")
  )) + 
  labs(title = "(b) Students with Profitable Second-Choice Manipulation",
       x = "Seats Per School", y = "Percentage of Profitable Students",
       fill = NULL) +
  theme_bw()
student_plot

# Combine two plots for paper
(misreport_plot | student_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# Pareto Efficiency + Weak Pareto Dominance
# Create a welfare table 
## (is there be trading? do students receive same or better school under EADA manipulation?)
# Welfare under truthful reporting
truth_welfare <- simulation_design %>%
  select(num_schools, num_seats, market_id, market) %>%
  mutate(DA_match = map(market, ~ DA(.x)$student_match),
         EADA_match = map(market, ~EADA(.x)),
         
         # Check if truthful DA and EADA assignments are Pareto Efficient
         DA_PE = map2_dbl(DA_match, market, ~pareto_efficiency(.x, .y$student_pref)
                         ),
         
         EADA_PE = map2_dbl(EADA_match, market, ~pareto_efficiency(.x, .y$student_pref)),
         
         # Does truthful EADA weakly Pareto dominate truthful DA?
         EADA_WPD = pmap_lgl(
           list(EADA_match, DA_match, market),
           function(eada, da, m) {
             pareto_dominance(eada, da, m$student_pref)
           }
         )
         )
# Pareto Efficiency
# Percentage of Pareto efficient (PE) and Weak Pareto Dominance (WPD) truthful assignments
truthful_PE_WPD <- truth_welfare %>%
  group_by(num_schools, num_seats) %>%
  summarise(PE_DA = mean(DA_PE)*100,
            PE_EADA = mean(EADA_PE)*100,
            WPD_EADA = mean(EADA_WPD) * 100,
            .groups = "drop")


# Percentage of PE and WPD in manipulated EADA
manipulated_welfare <- simulation_results %>%
  filter(mechanism == "EADA",
         manipulation == "Second Choice",
         !is.na(safe)) %>%
  mutate(type = if_else(safe, "Safe", "Not Safe")) %>%
  group_by(num_schools, num_seats, market_id, simulation, type) %>%
  summarise(num_misreports = n(),
    PE = mean(pareto_efficient) * 100,
    WPD = mean(pareto_dominant) * 100,
            .groups = "drop") %>%
  group_by(num_schools, num_seats, type) %>%
  summarise(
    num_markets = n(),
    mean_PE = mean(PE),
    mean_WPD = mean(WPD),
    sd_PE = sd(PE),
    sd_WPD = sd(WPD),
            .groups = "drop")
 
# Combine truthful DA and EADA and manipulated EADA to one table
welfare_table <- manipulated_welfare %>%
  select(num_schools, num_seats, type, mean_PE, mean_WPD) %>%
  pivot_wider(names_from = type,
              values_from = c(mean_PE, mean_WPD)) %>%
  left_join(truthful_PE_WPD,
            by = c("num_schools", "num_seats")
            ) %>%
  select(num_schools, num_seats,
         PE_DA, PE_EADA,
         mean_PE_Safe,
         `mean_PE_Not Safe`,
         WPD_EADA, mean_WPD_Safe, `mean_WPD_Not Safe`) %>%
  arrange(num_schools, num_seats) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))
welfare_table

# How many students improved, harmed, unchanged by profitable manipulation
profitable_welfare <- simulation_results %>%
  filter(mechanism == "EADA",
         manipulation == "Second Choice",
         profitable == TRUE,
         !is.na(safe)) %>%
  mutate(type = if_else(safe, "Safe", "Not Safe"),
         harmed = num_students_harmed,
         improved = num_students_improved - 1) %>% # subtract out misreported student
  group_by(num_schools, num_seats, market_id, simulation, type) %>%
  summarise(rank_gain = mean(rank_change),
            PE = mean(pareto_efficient) * 100,
            WPD = mean(pareto_dominant) * 100,
            students_harmed = mean(harmed),
            students_improved = mean(improved),
            .groups = "drop"
  ) %>%
  group_by(num_schools, num_seats, type) %>%
  summarise(
    num_markets = n(),
    across(
      c(rank_gain, PE, WPD, students_harmed, students_improved),
      mean
    ),
    .groups = "drop"
  ) %>%
  mutate(type = factor(type, levels = c("Safe", "Not Safe")),
         across(
           c(rank_gain, PE, WPD, students_harmed, students_improved),
           ~round(.x, 2)
         )) %>%
  arrange(num_schools, num_seats, type)
            
# Pareto Efficiency and Weak Pareto Dominance Comparison Plot
# Make data into long format
welfare_long <- bind_rows(
  truthful_PE_WPD %>%
    pivot_longer(col = -c(num_schools, num_seats),
                 names_to = c("statistics", "type"),
                 names_sep = "_",
                 values_to = "percentage") %>%
    mutate(type = paste("Truthful", type)),
  
  manipulated_welfare %>%
    select(num_schools, num_seats, type,
           mean_PE, mean_WPD) %>%
    rename(PE = mean_PE, WPD = mean_WPD) %>%
    pivot_longer(col = c(PE, WPD),
                 names_to = "statistics",
                 values_to = "percentage") %>%
    mutate(type = paste0("EADA: ", type, " Second Choice")) 
) %>%
  mutate(factor(
    type,
    levels = c(
      "Truthful EADA",
      "EADA: Safe Second Choice",
      "EADA: Not Safe Second Choice",
      "Truthful DA"
    )
  ))

# Plot settings
welfare_colors <- c(
  "Truthful EADA" = "blue" ,
  "EADA: Safe Second Choice" = "red",
  "EADA: Not Safe Second Choice" = "green",
  "Truthful DA" = "darkgrey"
)

welfare_linetypes <- c(
  "Truthful EADA" = "dashed",
  "EADA: Safe Second Choice" = "solid",
  "EADA: Not Safe Second Choice" = "solid",
  "Truthful DA" = "dotted"
)

welfare_theme <- theme_bw() +
  theme(legend.position = "bottom",
panel.grid.minor = element_blank())

# General Plot Function
plot_welfare <- function(data, title, y_label) {
  ggplot(data, aes(x = factor(num_seats),
                   y = percentage,
                   color = type, linetype = type,
                   group = type)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) + facet_wrap(~ num_schools, labeller =
                                          labeller(num_schools = function(x) paste(x, "Schools"))) +
    scale_color_manual(values = welfare_colors, drop = FALSE) +
    scale_linetype_manual(values = welfare_linetypes,
                          drop = FALSE) +
    scale_y_continuous(limits = c(0, 105),
                       breaks = seq(0, 100, 20)) +
    labs(title = title,
         x = "Seats per School",
         y = y_label, color = NULL, linetype = NULL) +
    welfare_theme
}

# PE plot
PE_plot <- welfare_long %>%
  filter(statistics == "PE") %>%
  plot_welfare(title = "(a) Pareto Efficiency",
               y_label = "Pareto Efficient Percentage")
PE_plot

# WPD Plot
WPD_plot <- welfare_long %>%
  filter(statistics == "WPD") %>%
  plot_welfare(title = "(b) Weak Pareto Dominance",
               y_label = "Weakly Pareto Dominance Percentage")
WPD_plot

# Combine into one plot
((PE_plot + guides(linetype = "none")) / (WPD_plot + guides(color = "none", linetype = "none"))
                                           ) + 
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# Student Impact Plot
student_impact_plot <- ggplot(student_impact,
                              aes(x = type, y = percentage,
                                  fill = impact)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
  coord_flip() + 
  facet_grid(num_schools ~ num_seats,
             labeller = labeller (num_schools = function(x) paste(x, "Schools"),
             num_seats = function(x) paste(x, "Seats"))
  ) +
               scale_fill_manual(
    values = c(
      "Harmed" = "red",
      "Unchanged" = "darkgrey",
      "Improved" = "darkgreen"
    ),
    breaks = c("Harmed", "Unchanged", "Improved")
  ) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0,0))) +
  labs(x = NULL,
       y = "Percentage of Students",
       fill = NULL) +
  guides(fill = guide_legend(nrow = 1)) + 
  theme_bw() +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())
student_impact_plot

# Example (Profitable EADA Second Choice Manipulation)
example <- simulation_results %>%
  filter(market_id == 1,
         simulation == 1,
         mechanism == "EADA",
         manipulation == "Second Choice",
         profitable == TRUE) %>%
  slice(1)

# Get the corresponding market
market_ex <- simulation_design %>%
  filter(market_id == example$market_id,
         simulation == example$simulation,
         num_schools == example$num_schools,
         num_seats == example$num_seats) %>%
  pull(market) %>%
  .[[1]]

# True student preference
market_ex$student_pref

# School priorities
market_ex$school_priority

# Truthful matches
DA(market_ex)$student_match
EADA(market_ex)

# Manipulated market
manipulated_market_ex <- market_ex
misreport <- as.integer(strsplit(example$misreport[[1]], ",")[[1]])
storage.mode(manipulated_market_ex$student_pref) <- "integer"

manipulated_market_ex$student_pref[example$student, ] <- misreport

# Manipulated student preferences
manipulated_market_ex$student_pref

# Manipulated matches
DA(manipulated_market_ex)$student_match
EADA(manipulated_market_ex)
