library(igraph)
library(data.table)

# Code used to find the roots of eq. (18) in doi.org/10.1038/s41598-022-13996-3, which correspond to the zs values necessary to compute the 
# family of graphs using the stripe-corrected gravity model

equation_to_solve <- function(z, snodes, sin_sector) {
  
  #get only elements from snodes that are also in sinsector
  fnodes <- snodes[snodes$node %in% as.character(sin_sector$firm1),]
  rownames(fnodes) <- NULL

  cols <- which(as.character(sin_sector$firm1) %in% fnodes$node)

  rows <- 1:length(fnodes$node)

  paired_list <- Map(c, rows, cols)
  paired_matrix <- matrix(unlist(paired_list), ncol = 2, byrow = TRUE)

  enodes <- snodes[!snodes$node %in% as.character(sin_sector$firm1),]
  rownames(enodes) <- NULL

  bindnodes <- rbind(fnodes, enodes)
  rownames(bindnodes) <- NULL
  
  outer_prod <- outer(bindnodes$sout, sin_sector$buy_value)
  outer_prod[paired_matrix] <- 0
  outer_prod <- as.vector(outer_prod)
  outer_prod <- outer_prod[outer_prod != 0]
  
  result <- sum(outer_prod/(1+z*outer_prod))

  return(result)
}


z_solution <- function(a, skout, snodes, sin_sector) {

  for (i in 1:300) {
    x <- skout / equation_to_solve(a, snodes, sin_sector)
    a <- x
  }
  return(a)
}

years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	savepath = paste0("zs_sectors_", year, ".csv")
	sin_sec_path = paste0("sin_sectors_", year, ".csv")
	nodepath = paste0("nodes-codes_", year, ".csv")

	# Read the node data
	nodes <- fread(nodepath, sep = ",", header = TRUE)
	
	# Read the in-strenghts by sector computed with code strenghts_by_sector_computation.r
	sin_sectors <- fread(sin_sec_path, sep = ",", header=TRUE)
	
	sectors <- unique(nodes$code)
	
	# Create a csv where for each iteration in the for loop, I write the value of z that was just computed for the given sector
	write.csv(data.frame(z = "z", sector = "sector"), 
	  savepath,
	  row.names = FALSE, col.names = FALSE)
	  
	zs <- numeric(length(sectors))
	i = 1
	for (sector in sectors) {

	  snodes <- nodes[nodes$code == sector, ]
	  skout <- sum(snodes$kout)

	  sin_sector <- sin_sectors[sin_sectors$nace4d_2 == sector, ]

	  z <- z_solution(0.0, skout, snodes, sin_sector)
	  zs[i] <- z
	  i += 1
	}
	
	sector_zs <- data.frame(matrix(ncol = 2, nrow = length(sectors)))
	colnames(sector_zs) <- c("z", "sector")
	sector_zs$z <- zs
	sector_zs$sector <- sectors
	
	fwrite(sector_zs, savepath)
}
