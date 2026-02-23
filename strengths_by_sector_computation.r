library(igraph)

# Code used to compute the in-strenghts by sector, necessary to realize the ensemble of reconstructed graphs using the stripe-corrected gravity model
# doi.org/10.1038/s41598-022-13996-3

years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	path = paste0("dummy_data_", year, ".csv")
	savepath = paste0("sin_sectors_", year, ".csv")

	# Read data
	frame <- read.table(path, sep = ",", header = TRUE)

	# switch the column order to get an edgelist from firm2 to firm1 meaning that 
	# firm2 sold to firm1
	frame <- frame[, c("firm2", "firm1", "buy_value", "nace4d_1", "nace4d_2")]

	frame$buy_value <- as.integer(frame$buy_value)

	frame$firm1 <- as.character(frame$firm1)
	frame$firm2 <- as.character(frame$firm2)
	
	# compute in-strength by sector
	sin_sectors <- aggregate(buy_value ~ firm1 + nace4d_2, data = frame, FUN = sum)

	# Write the data to csv to be used by other codes
	write.csv(sin_sectors, savepath, row.names = FALSE)

}
