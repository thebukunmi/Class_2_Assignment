setwd("C:\\Users\\Bukunmi\\OneDrive\\Documents\\R Studio Practice 2")

# Define the function
classify_gene <- function(logFC, padj) {
  if (logFC > 1 & padj < 0.05) {
    return("Upregulated")
  } else if (logFC < -1 & padj < 0.05) {
    return("Downregulated")
  } else {
    return("Not_Significant")
  }
}
classify_gene(2.0, 0.01)
classify_gene(-2.5, 0.001)
classify_gene(0.5, 0.2)


# Define input/output directories
input_dir <- "Raw_Data"
output_dir <- "Results"

# Files to process
files_to_process <- c("DEGs_Data_1.csv", "DEGs_Data_2.csv")

# Empty list for results
result_list <- list()
View(result_list)

list.files("Raw_Data")

# Loop through files
for (file_name in files_to_process) {
  cat("\nProcessing:", file_name, "\n")
  input_file_path <- file.path(input_dir, file_name)
  
  # Import dataset
  data <- read.csv(input_file_path, header = TRUE)
  cat("File imported.\n")
  
  # Handle missing padj
  if ("padj" %in% names(data)) {
    missing_count <- sum(is.na(data$padj))
    cat("Missing padj values:", missing_count, "\n")
    data$padj[is.na(data$padj)] <- 1   # Replace NA with 1
  } else {
    stop("Column 'padj' not found in ", file_name)
  }
  
  # Classify genes
  data$Category <- mapply(classify_gene, data$logFC, data$padj)
  
  # Save results into list
  result_list[[file_name]] <- data
} 

# Get list of files from Raw_Data folder
files <- list.files("Raw_Data", full.names = TRUE)

# Loop over each file
for (file in files) {
  cat("Processing:", basename(file), "\n")
  # Read data
  data <- read.csv(file)
  
  # Replace missing padj with 1
  data$padj[is.na(data$padj)] <- 1
  cat("Missing padj values:", sum(is.na(data$padj)), "\n")
  
  # Add status column
  data$status <- "Not_Significant"
  data$status[data$padj < 0.05 & data$logFC > 0] <- "Upregulated"
  data$status[data$padj < 0.05 & data$logFC < 0] <- "Downregulated"
  
  # Save processed file to Results folder
  out_file <- file.path("Results", paste0("Processed_", basename(file)))
  write.csv(data, out_file, row.names = FALSE)
  
  # Print summary counts
  cat("Summary for", basename(file), ":\n")
  print(table(data$status))
  cat("\n")
}
list.files("Results")

summary_list <- lapply(result_list, function(x) table(x$status))
summary_list

# Save the entire workspace to a file
save.image(file = "Results/AbikoyeOlwabukunmi_Class_2_Assignment.RData")


