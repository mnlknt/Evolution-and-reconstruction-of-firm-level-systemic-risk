# Code used to compute the Economic Systemic Risk Index, adapted from https://github.com/ch-diem/misestimation_from_aggregation 

rm(list = ls())
gc()

# set paths to zip (Windows) or tar.gz (Linux/Mac) files of GLcascade and fastcascade packages
path <- "/misestimation_from_aggregation-main/" # put your own path here 

# install packages from source
install.packages(paste0(path, "fastcascade_0.9.3.1.tar.gz"), 
                 repos = NULL, type = "source")

install.packages(paste0(path, "GLcascade_0.9.3.1.tar.gz"), 
                 repos = NULL, type = "source")

library(Matrix)
library(igraph)
library(colorspace)
library(parallel)
library(data.table)
library(fastcascade)
library(GLcascade)

# Detect how many cores the computer has so all of them can be used to run ESRI faster
cores <- detectCores()

# Read the essentiality matrix 
ess_mat_n4_ihs <- read.csv('ess_mat_n4_ihs.csv', check.names = FALSE, row.names = 1)
ess_mat_n4_ihs <- as.matrix(ess_mat_n4_ihs, rownames = TRUE, colnames = TRUE)
ess_mat_n4_ihs <- as(ess_mat_n4_ihs, "sparseMatrix")

# how many edgelists in each ensemble?
Ng <- 5
	
years <- c(2001, 2002, 2003, 2004, 2005)

for (year in years){

	nodepath <- paste0("nodes-codes_", year, ".csv")
	nodes <- fread(nodepath)

	for(i in 1:Ng){

	    df <- fread(paste0(year, "/edgelist_", i, '.csv'))

	    n1 <- unique(df[, "node_source"])
	    names(n1) <- "node"
	    n2 <- unique(df[, "node_target"])
	    names(n2) <- "node"

	    ns <- rbind(n1, n2)

	    # Get unique nodes along with their attributes
	    ns <- unique(ns)

	    m <- nodes$node %in% ns$node
	    enodes <- nodes[m]

	    #Create the graph
	    codes <- enodes[, c("node", "code")]
	    G <- graph_from_data_frame(df, directed = TRUE, vertices = codes)

	    # Transpose the graph to give it to GL_cascade
	    subG <- t(simplify(G))

	    #create adjacency matrix from the network
	    adj_matrix <- as_adjacency_matrix(subG, sparse = TRUE)
	    n <- length(enodes$code)

	    # Sectors contained, find all different sectors to which firms belong to
	    sectors <- sort(unique(enodes$code))
	    m <- length(sectors)

	    firm_nace4_affiliation_subset <- as.character(sort(unique(as.numeric(enodes$code))))
	    rownames(ess_mat_n4_ihs) <- as.character(as.numeric(rownames(ess_mat_n4_ihs)))
	    colnames(ess_mat_n4_ihs) <- as.character(as.numeric(colnames(ess_mat_n4_ihs)))

	    # Compute the essentiality matrix for the given sectors
	    ess_mat_sec <- ess_mat_n4_ihs[firm_nace4_affiliation_subset , firm_nace4_affiliation_subset]

	    # Specify the n-scenario shock matrix, in this case each scenario corresponds to the shock
	    # of a single firm, so the matrix is diagonal
	    psi_mat <- Diagonal(n, x = 1)

	    nace4 <- as.character(as.numeric(enodes$code))

	    # Run ESRI
	    ESRI <- GL_cascade(W = adj_matrix,
			    p = nace4,
			    p_market = nace4,
			    ess_mat_sec = ess_mat_sec,
			    psi_mat = psi_mat,
			    use_rcpp = TRUE,
			    track_h = TRUE,
			    ncores = as.numeric(cores))

	    # Write results to csv
	    E <- as.matrix(ESRI$ESRI)
	    de <- as.data.table(E)
	    de$node <- codes$node
	    fwrite(de, paste0(year, "/ESRI_", i, ".csv"))
	}
}
