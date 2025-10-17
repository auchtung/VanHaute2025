library(ggplot2)
library(pheatmap)
library(DESeq2)
library(edgeR)
library(dplyr)
library(dendextend)
library(dendsort)
library(treeio)
library(ggtree)
library(tidyverse)
library(ggtree)
library(ape)
library(phytools)
library(RColorBrewer)

PULs <- read.table("Matrix_PUL_Bado148_Comp16_counts_StrainIDs2.txt", header = T, sep = "\t", row.names = 1)

#need to edit metadata file!!
metadata <- read.table("Bado148_Compar16_Metadata_region_species.txt", sep = "\t", header = TRUE, row.names = 1)
metadata$ID <- rownames(metadata)

########### #Pair phylogeny with CGC ####

#Orthofinder
Orthofinder_tree <- read.tree("SpeciesTree_rooted_node_labels.txt") 

# Load metadata (categorical or numerical)
#rerooting by midpoint method
tree_midpoint <- midpoint.root(Orthofinder_tree)

#tree_rooted <- ggtree(tree_midpoint) +
#  theme_tree2() 
#+geom_tiplab(size = 2)

# Initial plot to identify nodes
#ggtree(Orthofinder_tree) +
geom_tiplab(size = 2) +
  geom_text2(aes(label=node), hjust=-0.3, size=5, color="red")

##load metadata to tree
tree_data <- read.csv("labels.csv")

tree_midpoint$tip.label <- metadata$Strain3[match(tree_midpoint$tip.label, metadata$ID)]

group_colors <- c("Badolescentis" = "#1F77B4",
                  "Bifidobacterium" = "#D62728",
                  "Lactobacillaceae" = "#2CA02C",
                  "Bacillaceae" = "#FF7F0E",
                  "Streptococcaceae" = "#9467BD")


tree_strain <- ggtree(tree_midpoint) +
  theme_tree2() +
  geom_tiplab(aes(color = Species), align = T, linesize = 0.5, size = 2, data = tree_data) + # Display strain names
  scale_color_manual(values = group_colors) 

tree_strain

###Combined phylogeny and CGC heatmap ####
purples_palette <- colorRampPalette(brewer.pal(8,"Purples"))(100)

p2 <- gheatmap(tree_strain, PULs, offset = 0.65, width = 2, 
               colnames_angle = 45, colnames_position = "top", colnames_offset_y = 0,
               color = FALSE, hjust= -0.1, font.size=2) + 
  scale_fill_gradientn(colors = purples_palette) +# Custom heatmap colors
  ylim(NA, 200)


