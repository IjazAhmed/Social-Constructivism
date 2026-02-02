
# ==============================================================================
# COMPLETE R CODE FOR STUDENT CIRCLE TERNARY PLOTS WITH DRIVER FUNCTION
# ==============================================================================

# 1. CLEAR ENVIRONMENT AND LOAD PACKAGES
rm(list = ls())
cat("\014")

# Install if needed: install.packages(c("readxl", "tidyverse", "ggtern", "RColorBrewer", "patchwork"))
library(readxl)
library(tidyverse)
library(ggtern)
library(RColorBrewer)
library(patchwork)

# ==============================================================================
# 2. CONFIGURATION
# ==============================================================================

inputFile = "/Users/sm25113/PGCEDATA/Responses.xlsx"
outputPath = "/Users/sm25113/PGCEDATA/output/"

# Create output directory if it doesn't exist
if (!dir.exists(outputPath)) {
  dir.create(outputPath, recursive = TRUE)
  cat("Created output directory:", outputPath, "\n")
}

# ==============================================================================
# 3. DATA LOADING AND PREPARATION FUNCTION
# ==============================================================================

load_and_prepare_data <- function(input_file) {
  # Load your data
  df <- read_excel(input_file)
  
  # Clean column names
  clean_names <- function(name) {
    name <- gsub("\\?|\\/|\\(|\\)|\\:|\\,", "", name)
    name <- gsub("\\s+", "_", trimws(name))
    name <- tolower(name)
    return(name)
  }
  
  names(df) <- clean_names(names(df))
  
  # Rename key columns and create StudentID
  df <- df %>%
    rename(
      q1_value = what_did_you_value_most_about_pair_programming,  # ADD THIS LINE
      q2_roles = which_roles_did_you_feel_comfortable_in,
      q3_emotions = what_emotions_did_you_feel_during_pair_programming,
      q4_time = what_does_pair_programming_offer_in_terms_of_time_use,
      q5_final_work = what_does_pair_programming_offer_for_the_final_work,
      q6_collab = what_does_pair_programming_offer_for_collaboration,
      q7_skill_growth = what_does_pair_programming_offer_for_skill_growth,
      q8_recommend = based_on_what_you_know_would_you_recommend_pair_programming,
      q9_assess_help = how_does_pair_programming_help_in_completing_programming_assessments,
      q10_quality = does_pair_programming_improve_the_quality_of_your_submitted_assessment_work,
      q11_fairness = how_fairly_do_you_think_you_are_evaluated_in_pair_programming_assessments
    ) %>%
    mutate(StudentID = paste0("S", sprintf("%02d", row_number())))
  
  return(df)
}

# ==============================================================================
# 4. TERNARY COORDINATES CALCULATION FUNCTION
# ==============================================================================


# Add this function
calculate_q2_coords <- function(responses) {
  result <- data.frame(
    P1 = numeric(length(responses)),
    P2 = numeric(length(responses)),
    P3 = numeric(length(responses))
  )
  
  for (i in 1:length(responses)) {
    resp <- ifelse(is.na(responses[i]), "", responses[i])
    
    has_driver <- str_detect(resp, "Driver")
    has_navigator <- str_detect(resp, "Navigator")
    
    if (has_driver && !has_navigator) {
      # Driver only
      result[i, ] <- c(0.95, 0.025, 0.025)
    } else if (!has_driver && has_navigator) {
      # Navigator only
      result[i, ] <- c(0.025, 0.95, 0.025)
    } else if (has_driver && has_navigator) {
      # Both (Balanced)
      result[i, ] <- c(0.33, 0.33, 0.34)
    } else {
      # Neither (also Balanced)
      result[i, ] <- c(0.33, 0.33, 0.34)
    }
  }
  
  return(result)
}


calculate_ternary_coords <- function(responses, cat1_pattern, cat2_pattern, cat3_pattern) {
  # Initialize result data frame
  result <- data.frame(
    P1 = numeric(length(responses)),
    P2 = numeric(length(responses)),
    P3 = numeric(length(responses))
  )
  
  # Store base coordinates and group information
  base_coords_list <- list()
  pattern_groups <- list()
  
  for (i in 1:length(responses)) {
    resp <- ifelse(is.na(responses[i]), "", responses[i])
    c1 <- str_count(resp, cat1_pattern)
    c2 <- str_count(resp, cat2_pattern)
    c3 <- str_count(resp, cat3_pattern)
    total <- c1 + c2 + c3
    
    if (total == 0) {
      base_coords <- c(1/3, 1/3, 1/3)
      pattern_key <- "no_response"
    } else {
      base_coords <- c(c1/total, c2/total, c3/total)
      pattern_key <- paste(round(base_coords, 3), collapse = "|")
    }
    
    base_coords_list[[i]] <- base_coords
    
    if (!pattern_key %in% names(pattern_groups)) {
      pattern_groups[[pattern_key]] <- list(
        base = base_coords,
        students = c(),
        count = 0
      )
    }
    pattern_groups[[pattern_key]]$students <- c(pattern_groups[[pattern_key]]$students, i)
    pattern_groups[[pattern_key]]$count <- pattern_groups[[pattern_key]]$count + 1
  }
  
  # Generic vertex packing function
  create_vertex_packing <- function(base_coords, n_students) {
    # Determine center based on vertex
    if (all(round(base_coords, 2) == c(1, 0, 0))) {
      center <- c(0.92, 0.04, 0.04)  # Tech vertex
    } else if (all(round(base_coords, 2) == c(0, 1, 0))) {
      center <- c(0.04, 0.92, 0.04)  # Comm vertex
    } else if (all(round(base_coords, 2) == c(0, 0, 1))) {
      center <- c(0.04, 0.04, 0.92)  # Limited vertex
    } else {
      center <- base_coords
    }
    
    positions <- list()
    
    # Circular packing - works for any n_students
    for (j in 1:n_students) {
      angle <- (j - 1) * (2 * pi / n_students)
      radius <- min(0.06, 0.02 * sqrt(n_students))  # Scale with cluster size
      
      u <- radius * cos(angle) * 0.7
      v <- radius * sin(angle) * 0.7
      w <- -(u + v) * 0.5
      
      position <- center + c(u, v, w)
      position <- pmax(position, 0.001)
      position <- position / sum(position)
      
      positions[[j]] <- position
    }
    
    return(positions)
  }
  
  # Assign coordinates
  for (pattern_key in names(pattern_groups)) {
    group <- pattern_groups[[pattern_key]]
    base <- group$base
    students <- group$students
    n_students <- group$count
    
    rounded_base <- round(base, 2)
    is_vertex <- any(rounded_base == 1) && sum(rounded_base > 0) == 1
    
    if (is_vertex && n_students > 1) {
      # Vertex cluster - use packing
      packed_positions <- create_vertex_packing(base, n_students)
      
      for (j in 1:n_students) {
        i <- students[j]
        result[i, ] <- packed_positions[[j]]
      }
      
    } else {
      # Non-vertex - simple spread
      for (j in 1:n_students) {
        i <- students[j]
        
        if (n_students == 1) {
          noise <- runif(3, -0.02, 0.02)
        } else {
          spread <- (j - (n_students + 1)/2) * 0.04
          noise <- c(spread, -spread/2, -spread/2)
        }
        
        noisy_coords <- base + noise
        noisy_coords <- pmax(noisy_coords, 0.001)
        noisy_coords <- noisy_coords / sum(noisy_coords)
        result[i, ] <- noisy_coords
      }
    }
  }
  
  return(result)
}
# 5. QUESTION PROCESSING FUNCTIONS
# ==============================================================================

# ==============================================================================
# 5. QUESTION PROCESSING FUNCTIONS
# ==============================================================================

# Define question configurations with IMPROVED LABELS
question_configs <- list(
  
  q1 = list(  # ADD THIS BLOCK
    column = "q1_value",
    patterns = c("Learned new skills", "Got tasks done faster", "Wasted time"),
    names = c("Learning", "Efficiency", "Wasted"),
    title = "Q1: Most Valued Aspect",
    labels = c("Learning Skills", "Task Efficiency", "Wasted Time")
  ),
  q2 = list(
    column = "q2_roles",
    patterns = c("Driver(?![^,]*(?:Navigator|Both))", 
                 "Navigator(?![^,]*(?:Driver|Both))", 
                 "Both|Driver.*Navigator|Navigator.*Driver|.*"),
    names = c("Driver", "Navigator", "Balanced"),
    title = "Q2: Role Comfort Preferences",
    labels = c("Driver Role", "Navigator Role", "Balanced Preference")
  ),
  q3 = list(
    column = "q3_emotions",
    patterns = c("Enjoyment|accomplishment", "Stress|fatigue", ".*"),
    names = c("Positive", "Negative", "Mixed"),
    title = "Q3: Emotional Experience",
    labels = c("Positive Emotions", "Negative Emotions", "Mixed Emotions")  # IMPROVED
  ),
  q4 = list(
    column = "q4_time",
    patterns = c("Time coding actively", "Time debugging and fixing", "Time wasted or unproductive"),
    names = c("Productive", "Debugging", "Unproductive"),
    title = "Q4: Time Use",
    labels = c("Active Coding", "Debugging Time", "Unproductive Time")  # IMPROVED
  ),
  q5 = list(
    column = "q5_final_work",
    patterns = c("High-quality code", "Faster completion", "Excessive rework"),
    names = c("Quality", "Speed", "Problems"),
    title = "Q5: Final Work Quality",
    labels = c("Code Quality", "Completion Speed", "Rework Needed")  # IMPROVED
  ),
  q6 = list(
    column = "q6_collab",
    patterns = c("Good learning exchange|High productivity together", "Poor communication", ".*"),
    names = c("High", "Poor", "Medium"),
    title = "Q6: Collaboration Experience",
    labels = c("High Collaboration", "Poor Communication", "Moderate Collaboration")  # IMPROVED
  ),
  q7 = list(
    column = "q7_skill_growth",
    patterns = c("Technical skill improvement", "Communication skill", "Limited or no improvement"),
    names = c("Technical", "Communication", "Limited"),
    title = "Q7: Skill Growth Preferences",
    labels = c("Technical Skills", "Communication Skills", "Limited Improvement")  # IMPROVED
  ),
  q8 = list(
    column = "q8_recommend",
    patterns = c("Recommended for learning", "Recommended for productivity", "Not recommended"),
    names = c("Learning", "Productivity", "NotRecommended"),
    title = "Q8: Recommendation Preferences",
    labels = c("Recommend for Learning", "Recommend for Productivity", "Do Not Recommend")  # IMPROVED
  ),
  q9 = list(
    column = "q9_assess_help",
    patterns = c("Makes it easier to understand requirements", "Helps divide the workload efficiently", "Creates confusion or slows progress"),
    names = c("Understanding", "Workload", "Confusion"),
    title = "Q9: Assessment Help",
    labels = c("Clarifies Requirements", "Divides Workload", "Creates Confusion")  # IMPROVED
  ),
  q10 = list(
    column = "q10_quality",
    patterns = c("Leads to higher-quality code", "Helps catch errors before submission", "Introduces more mistakes or inconsistencies"),
    names = c("HigherQuality", "ErrorCatching", "Mistakes"),
    title = "Q10: Quality Improvement",
    labels = c("Higher Code Quality", "Error Detection", "Introduces Mistakes")  # IMPROVED
  ),
  q11 = list(
    column = "q11_fairness",
    patterns = c("My individual contribution is recognized fairly", "Our team's joint outcome is evaluated fairly", "Unspecified*"),
    names = c("Individual", "Team", "Unspecified"),
    title = "Q11: Evaluation Fairness",
    labels = c("Individual Recognition", "Team Outcome", "Unspecified")  # IMPROVED
  )
)

# Function to process a specific question
process_question <- function(df, question_id) {
  config <- question_configs[[question_id]]
  
  if (is.null(config)) {
    stop(paste("Question", question_id, "not found in configurations"))
  }
  
  if (question_id == "q2") {
    
    responses <- df[[config$column]]
    processed_responses <- sapply(responses, function(resp) {
      if (is.na(resp) || resp == "") return("Neither")
      
      has_driver <- str_detect(resp, "Driver")
      has_navigator <- str_detect(resp, "Navigator")
      
      if (has_driver && !has_navigator) return("Driver_only")
      if (!has_driver && has_navigator) return("Navigator_only")
      if (has_driver && has_navigator) return("Both")
      return("Neither")
    })
    
    # Now use simple patterns
    coords <- calculate_ternary_coords(
      processed_responses,
      cat1_pattern = "Driver_only",
      cat2_pattern = "Navigator_only", 
      cat3_pattern = "Both|Neither"
    )
  } else {
  
  # Calculate coordinates
  coords <- calculate_ternary_coords(
    df[[config$column]],
    cat1_pattern = config$patterns[1],
    cat2_pattern = config$patterns[2],
    cat3_pattern = config$patterns[3]
  )
}
  
  # Create dataframe
  result <- df %>%
    select(StudentID, !!sym(config$column)) %>%
    bind_cols(coords) %>%
    rename(
      !!paste0(question_id, "_", config$names[1]) := P1,
      !!paste0(question_id, "_", config$names[2]) := P2,
      !!paste0(question_id, "_", config$names[3]) := P3
    )
  
  return(list(
    data = result,
    config = config
  ))
}

# ==============================================================================
# 6. PLOTTING FUNCTION
# ==============================================================================

# ==============================================================================
# 6. PLOTTING FUNCTION - CORRECTED VERSION
# ==============================================================================

# ==============================================================================
# 6. PLOTTING FUNCTION - MODIFIED TO INCLUDE LEGEND OPTION
# ==============================================================================

create_student_circle_plot <- function(data, 
                                       x_var, y_var, z_var,
                                       title, x_label, y_label, z_label,
                                       point_size = 6,
                                       label_size = 0,
                                       jitter_amount = 0.02,
                                       show_legend = FALSE) {  # ADDED show_legend parameter
  
  # Prepare data WITH JITTER
  plot_data <- data %>%
    mutate(
      # Get original coordinates
      orig_x = .data[[x_var]],
      orig_y = .data[[y_var]], 
      orig_z = .data[[z_var]],
      
      # Add unique jitter for each student based on StudentID
      # Use StudentID to create reproducible but unique jitter
      jitter_seed = as.numeric(factor(StudentID)),
      
      # Apply jitter (small random noise)
      x = orig_x + (runif(n(), -jitter_amount, jitter_amount) / 3),
      y = orig_y + (runif(n(), -jitter_amount, jitter_amount) / 3),
      z = orig_z + (runif(n(), -jitter_amount, jitter_amount) / 3),
      
      # Re-normalize to ensure x + y + z ≈ 1
      total = x + y + z,
      x = x / total,
      y = y / total,
      z = z / total
    )
  
  # CALCULATE COUNTS FOR AXIS LABELS
  # Count students who selected each category as primary (highest value)
  x_count <- plot_data %>%
    mutate(
      max_val = pmax(x, y, z),
      is_primary = (x == max_val) & (x > 0)
    ) %>%
    summarise(count = sum(is_primary, na.rm = TRUE)) %>%
    pull(count)
  
  y_count <- plot_data %>%
    mutate(
      max_val = pmax(x, y, z),
      is_primary = (y == max_val) & (y > 0)
    ) %>%
    summarise(count = sum(is_primary, na.rm = TRUE)) %>%
    pull(count)
  
  z_count <- plot_data %>%
    mutate(
      max_val = pmax(x, y, z),
      is_primary = (z == max_val) & (z > 0)
    ) %>%
    summarise(count = sum(is_primary, na.rm = TRUE)) %>%
    pull(count)
  
  # CREATE LABELS WITH COUNTS
  x_label_with_count <- paste0(x_label, " (", x_count, ")")
  y_label_with_count <- paste0(y_label, " (", y_count, ")")
  z_label_with_count <- paste0(z_label, " (", z_count, ")")
  
  # Create plot
  p <- ggtern(data = plot_data, aes(x = x, y = y, z = z)) +
    
    # Students as colored circles - NO TEXT LABELS
    geom_point(
      aes(fill = StudentID),  # Different color for each student
      shape = 21,
      size = point_size,
      alpha = 0.3,
      color = "black",
      stroke = 0.5
    ) +
    
    # Ternary plot elements
    geom_mask() +
    labs(
      title = title,
      x = x_label_with_count,
      y = y_label_with_count,
      z = z_label_with_count,
      fill = "Student ID"
    ) +
    theme_rgbw() +
    theme_showarrows() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      tern.axis.title.T = element_blank(),
      tern.axis.title.L = element_blank(),
      tern.axis.title.R = element_blank(),
      tern.axis.arrow.text = element_text(size = 11, color = "black"),
      legend.position = ifelse(show_legend, "right", "none")  # MODIFIED
    ) +
    scale_fill_brewer(palette = "Set3")
  
  return(p)
}

# ==============================================================================
# FUNCTION TO CREATE LEGEND PLOT
# ==============================================================================

create_legend_plot <- function(n_students = 11) {
  # Create dummy data for legend - spread them out properly
  # Create 2 columns, 6 rows layout
  n_cols <- 2
  n_rows <- 6
  
  # Calculate positions for 2x6 grid
  x_pos <- rep(1:n_cols, each = n_rows)[1:n_students]
  y_pos <- rep(n_rows:1, times = n_cols)[1:n_students]  # Reverse for top-to-bottom
  
  dummy_data <- data.frame(
    StudentID = paste0("S", sprintf("%02d", 1:n_students)),
    x = x_pos,
    y = y_pos
  )
  
  # Create a simple ggplot just for the legend
  legend_plot <- ggplot(dummy_data, aes(x = x, y = y, fill = StudentID)) +
    geom_point(shape = 21, size = 6, alpha = 0.6, color = "black") +
    geom_text(aes(label = StudentID), vjust = -1.2, size = 3.5) +
    scale_fill_brewer(palette = "Set3", guide = "none") +  # Turn off default legend
    
    # Use minimal theme with clean background
    theme_minimal() +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      plot.background = element_rect(fill = "white", color = "black", linewidth = 0.5),
      panel.background = element_rect(fill = "white"),
      plot.margin = margin(10, 10, 10, 10),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14)
    ) +
    
    # Set fixed aspect ratio and limits
    coord_fixed(ratio = 1) +
    xlim(0.5, n_cols + 0.5) +
    ylim(0.5, n_rows + 0.5) +
    
    labs(title = "Student Legend")
  
  return(legend_plot)
}
# ==============================================================================
# 7. DRIVER FUNCTION - MODIFIED TO ADD LEGEND AS LAST PICTURE
# ==============================================================================

run_ternary_analysis <- function(
    input_file = inputFile,
    output_path = outputPath,
    questions = c("q1","q2", "q3", "q4", "q5", "q6", "q7", "q8", "q9", "q10", "q11"),
    create_individual_plots = TRUE,
    create_combined_plot = TRUE,
    save_data = TRUE,
    point_size = 14,
    label_size = 4,
    include_legend_in_combined = TRUE  # NEW PARAMETER
) {
  
  cat("Starting ternary plot analysis...\n")
  cat("Input file:", input_file, "\n")
  cat("Output path:", output_path, "\n")
  cat("Questions to analyze:", paste(questions, collapse = ", "), "\n")
  
  # 1. Load data
  cat("\n1. Loading and preparing data...\n")
  df <- load_and_prepare_data(input_file)
  cat(sprintf("   Loaded %d students\n", nrow(df)))
  
  # 2. Process selected questions
  cat("\n2. Processing questions...\n")
  processed_data <- list()
  plots <- list()
  
  for (q in questions) {
    cat(sprintf("   Processing %s...\n", q))
    
    # Process question
    result <- process_question(df, q)
    processed_data[[q]] <- result
    
    # Create plot
    config <- result$config
    plot_data <- result$data
    
    # Determine which columns to use for plotting
    x_col <- paste0(q, "_", config$names[1])
    y_col <- paste0(q, "_", config$names[2])
    z_col <- paste0(q, "_", config$names[3])
    
    # Create plot - all plots without legend
    plot <- create_student_circle_plot(
      data = plot_data,
      x_var = x_col,
      y_var = y_col, 
      z_var = z_col,
      title = config$title,
      x_label = config$labels[1],
      y_label = config$labels[2],
      z_label = config$labels[3],
      point_size = 6,
      label_size = 0,
      jitter_amount = 0.01,
      show_legend = FALSE  # No legend in individual plots
    )
    
    plots[[q]] <- plot
    
    # Save individual plot if requested
    if (create_individual_plots) {
      filename <- file.path(output_path, paste0(q, "_student_circles.png"))
      ggsave(filename, plot, width = 10, height = 8, dpi = 300, bg = "white")
      cat(sprintf("     Saved: %s\n", basename(filename)))
    }
  }
  
  # 3. Create combined plot if requested
  if (create_combined_plot && length(plots) > 1) {
    cat("\n3. Creating combined plot...\n")
    
    # Create legend plot if requested
    if (include_legend_in_combined) {
      cat("   Creating legend plot...\n")
      legend_plot <- create_legend_plot(n_students = nrow(df))
      plots[["legend"]] <- legend_plot
    }
    
    # Arrange plots in a grid
    n_plots <- length(plots)
    n_cols <- ifelse(include_legend_in_combined, 4, 3)  # Adjust columns if legend included
    n_rows <- ceiling(n_plots / n_cols)
    
    # Create combined plot
    combined_plot <- wrap_plots(plots, ncol = n_cols, nrow = n_rows) +
      plot_annotation(
        title = "Pair Programming Survey: Student Preference Distributions",
        subtitle = paste("Analysis of", length(questions), "questions - Each circle represents a student"),
        theme = theme(
          plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5)
        )
      )
    
    # Save combined plot
    filename <- file.path(output_path, "all_questions_combined_with_legend.png")
    ggsave(filename, combined_plot, 
           width = n_cols * 5, 
           height = n_rows * 4.5, 
           dpi = 300, bg = "white")
    cat(sprintf("   Saved: %s\n", basename(filename)))
    
    # Display combined plot
    print(combined_plot)
  }
  
  # 4. Save processed data if requested
  if (save_data) {
    cat("\n4. Saving processed data...\n")
    
    # Combine all processed data
    all_data <- df %>% select(StudentID)
    
    for (q in questions) {
      plot_data <- processed_data[[q]]$data
      # Remove original response column, keep only coordinates
      coord_cols <- names(plot_data)[3:5]
      all_data <- all_data %>%
        left_join(plot_data %>% select(StudentID, all_of(coord_cols)), 
                  by = "StudentID")
    }
    
    # Save to CSV
    filename <- file.path(output_path, "all_ternary_coordinates.csv")
    write_csv(all_data, filename)
    cat(sprintf("   Saved: %s\n", basename(filename)))
  }
  
  # 5. Summary
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("ANALYSIS COMPLETE\n")
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat(sprintf("Questions analyzed: %d\n", length(questions)))
  cat(sprintf("Total students: %d\n", nrow(df)))
  cat(sprintf("Output location: %s\n", output_path))
  cat("\n", strrep("=", 70), "\n", sep = "")
  
  # Return results
  return(list(
    data = df,
    processed = processed_data,
    plots = plots
  ))
}

# ==============================================================================
# 8. RUN THE ANALYSIS WITH LEGEND
# ==============================================================================

# Run analysis with legend as last picture
results_all <- run_ternary_analysis(
  questions = c("q1","q2", "q3", "q4", "q5", "q6", "q7", "q8", "q9", "q10", "q11"),
  create_individual_plots = TRUE,
  create_combined_plot = TRUE,
  save_data = TRUE,
  include_legend_in_combined = TRUE  # This adds legend as last picture
)