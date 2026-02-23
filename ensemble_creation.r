library(data.table)

# Code to create a family of Ng graphs with the same properties constrained from the real graph

# Choose the number of graphs to create for each year
Ng <- 5

years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	path <- paste0("sc-gm_variables_", year, ".csv")
	
	folder <- as.character(year)
	
	# Create folder if it doesn't exist
	if (!dir.exists(folder)) {
	  dir.create(folder, recursive = TRUE)
	}
	
	# To create ensembles use only selected columns from dataframe
	selected_cols <- c("node_source", "node_target", "ps", "ws")
	df <- fread(path, select = selected_cols)

	# Generate a list of random numbers at each iteration an use it to compute a graph of the ensemble family
	for (i in 1:Ng) {
	  print(i)

	  # Generate list of random numbers
	  random_numbers <- runif(nrow(df))
	  df$randoms <- random_numbers

	  mask2 <- df$randoms / df$ps < 1  # Where this is true, I have a link

	  df <- df[mask2, ]

	  fwrite(df, file.path(folder, paste0("edgelist_", i, '.csv'), row.names = FALSE)
	}
}
