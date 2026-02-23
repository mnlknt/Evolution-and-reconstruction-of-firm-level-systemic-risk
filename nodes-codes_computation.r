rm(list = ls())
gc()

library(igraph)
library(data.table)

years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	path = paste0("dummy_data_", year, ".csv")
	datasave = paste0("nodes-codes_", year, ".csv")

	# Read the data
	frame <- read.table(path, sep = ",", header = TRUE)

	# switch the column order to get an edgelist from firm2 to firm1 meaning that 
	# firm2 sold to firm1
	frame <- frame[, c("firm2", "firm1", "buy_value", "nace4d_1", "nace4d_2")]

	frame$buy_value <- as.numeric(frame$buy_value)

	# Create a dataframe with node names and corresponding nace code
	df_1 <- unique(frame[, c("firm1", "nace4d_1")])
	names(df_1) <- c("node", "code")  # Rename columns

	# Create a dataframe for node2
	df_2 <- unique(frame[, c("firm2", "nace4d_2")])
	names(df_2) <- c("node", "code")  # Rename columns

	# Combine the two dataframes
	df <- rbind(df_1, df_2)

	# Get unique nodes along with their attributes
	df <- unique(df)
	df$node = as.numeric(df$node)

	# create graph with node names and codes, and edge weight
	edgelist <- frame[, c("firm2", "firm1", "buy_value")]
	G <- graph_from_data_frame(edgelist, directed = TRUE, vertices = df)

	# How many different nace codes are there?
	sectors <- unique(df$code)

	# Create dataframe with node properties
	sin <- strength(G, mode = "in", weights = E(G)$buy_value)
	sout <- strength(G, mode = "out", weights = E(G)$buy_value)
	kin <- degree(G, mode = "in")
	kout <- degree(G, mode = "out")

	nodes <- data.frame(matrix(ncol = 6, nrow = length(sin)))
	colnames(nodes) <- c("kin", "kout", "sin", "sout", "node", "code")

	nodes$kin <- kin
	nodes$kout <- kout
	nodes$sin <- sin
	nodes$sout <- sout
	nodes$node <- V(G)$name
	nodes$code <- V(G)$code

	nodes <- data.table(nodes)
	fwrite(nodes, datasave)

}
