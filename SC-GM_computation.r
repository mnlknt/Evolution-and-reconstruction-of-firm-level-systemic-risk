library(igraph)
library(dplyr)
library(data.table)

# Code to compute all necessary values to build the ensemble using the stripe-corrected gravity model
# doi.org/10.1038/s41598-022-13996-3

years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	nodepath = paste0("nodes-codes_", year, ".csv")
	zpath = paste0("zs_sectors_", year, ".csv")
	sin_sec_path = paste0("sin_sectors_", year, ".csv")
	savepath = paste0("sc-gm_variables_", year, ".csv")

	# Read the data
	nodes <- fread(nodepath, sep = ",", header = TRUE)

	# Read the in-strengths by sectors
	sin_sectors <- fread(sin_sec_path, sep = ",", header = TRUE)

	# Create a dataframe with all possible links between pairs of nodes
	pair_nodes <- merge(nodes, nodes, by = NULL, suffixes = c('_source', '_target'))

	# Remove self-links
	mask <- pair_nodes$node_source != pair_nodes$node_target
	pair_nodes <- pair_nodes[mask,]
	row.names(pair_nodes) <- NULL

	# For each value of target node and source nace code, create a list of values of the corresponding
	# in-strength by sector from sin_sectors

	pair_nodes_dt <- as.data.table(pair_nodes)

	# Set key for sin_sectors for faster subsetting
	setkey(pair_nodes_dt, code_source, node_target)
	setkey(sin_sectors, firm1, nace4d_2)

	sin_sectors$firm1 <- as.character(sin_sectors$firm1)

	# Join pair_nodes with sin_sectors using data.table's fast join on two columns to get
	# a dataferame with the additional column "buy_value" from sin_sectors, for each pair of 
	# target node and nace code of source node

	joined <- sin_sectors[pair_nodes_dt, on = .(firm1 = node_target, nace4d_2 = code_source)]

	# Replace NA values with 0, because not every pair in pair_nodes_dt has a match in sin_sectors
	joined[is.na(buy_value), buy_value := 0]

	# Rename columns
	colnames(joined)[colnames(joined) == "buy_value"] <- "sin_sector"
	colnames(joined)[colnames(joined) == "firm1"] <- "node_target"
	colnames(joined)[colnames(joined) == "nace4d_2"] <- "code_source"

	# Read the zs values, used to create the ensemble of reconstructed graphs
	zs <- fread(zpath, sep = " ", header = TRUE)
	setkey(zs, sector)

	# Join the two dataframes to have a column with z values for the corresponding sector
	merged <- joined[zs, on = .(code_source = sector)]

	# Remove unused variables and free RAM using gc()
	rm(pair_nodes, pair_nodes_dt, joined)
	gc()

	# Add a new column with the probability values for each possible link
	merged$ps <- (merged$z * merged$sout_source * merged$sin_sector)/(1 + merged$z * merged$sout_source * merged$sin_sector)

	# Compute the outgoing strength of each sector
	wtot_sectors <- aggregate(sout ~ code, data = nodes, FUN = sum)

	# Join the two dataframes to have a column with wtot values for the corresponding sector
	merged_df <- merged[wtot_sectors, on = .(code_source = code)]

	# Rename column
	colnames(merged_df)[colnames(merged_df) == "sout"] <- "wtot_sector"

	# Remove unused variables and free RAM using gc()
	rm(merged)
	gc()

	# Add column with link weights
	merged_df$ws <- (merged_df$sout_source * merged_df$sin_sector)/(merged_df$wtot_sector * merged_df$ps)
	merged_df[is.na(ws), ws := 0]

	# Write file to csv
	write.csv(merged_df, savepath, row.names = FALSE)

}
