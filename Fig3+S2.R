cazyme_data <- read.table("Cazyme_Substrate_counts.txt", row.names = 1, header = TRUE)
metadata <- read.table("Bado_Metadata.txt", sep = "\t", header = TRUE, row.names = 1)

all(colnames(cazyme_data) == rownames(metadata))

metadata$Group <- as.factor(metadata$Group)
metadata$dbCANCluster <- as.factor(metadata$dbCANCluster)

summary(rowSums(cazyme_data))
hist(rowSums(cazyme_data), breaks = 20, main = "Distribution of Total CAZyme Counts", xlab = "Total Counts")

# Filter low counts: Keep genes with at least 5 counts across all samples
#filtered_data <- cazyme_data[rowSums(cazyme_data) >= 5, ]

# ---------------------- DESeq2 Analysis ---------------------- #

dds <- DESeqDataSetFromMatrix(countData = cazyme_data, colData = metadata, design = ~ Group)

# normalization
dds <- estimateSizeFactors(dds, type = "poscounts")

dds <- DESeq(dds, fitType = "mean")

# thresholds
res_deseq <- results(dds, alpha = 0.05, lfcThreshold = 0.5) # FDR < 0.05, abs(log2FC) > 1
res_deseq <- na.omit(res_deseq) 

# Select significant CAZymes
sig_deseq <- res_deseq[which(res_deseq$padj < 0.1 & abs(res_deseq$log2FoldChange) > 0.5), ]
sig_deseq <- as.data.frame(sig_deseq)
sig_deseq$Source <- "DESeq2"
sig_deseq$Cazymes <- rownames(sig_deseq)


# ---------------------- edgeR Analysis ---------------------- #
# Create edgeR DGEList
dge <- DGEList(counts = cazyme_data, group = metadata$Group)

# Apply TMM normalization
dge <- calcNormFactors(dge)

# Estimate dispersions
dge <- estimateDisp(dge)

# Perform exact test
et <- exactTest(dge)

# Extract results with consistent thresholds
res_edgeR <- topTags(et, n = Inf)$table # All results
res_edgeR <- res_edgeR[res_edgeR$FDR < 0.05 & abs(res_edgeR$logFC) > 1, ] # FDR < 0.05, abs(logFC) > 1
res_edgeR$Source <- "edgeR"
res_edgeR$Cazymes <- rownames(res_edgeR)

# ---------------------- Combine and Compare Results ---------------------- #
library(dplyr)

# Perform full join on the Cazyme column
combined_results <- full_join(sig_deseq, res_edgeR, by = "Cazymes", suffix = c(".DESeq2", ".edgeR"))

# Identify common significant CAZymes
common_sig <- combined_results %>%
  filter(!is.na(log2FoldChange) & !is.na(Source.edgeR))

# Extract the list of common significant CAZymes
common_cazymes <- common_sig$Cazyme

# ---------------------- Visualizations ---------------------- #

#write significant cazymes matrix 
write.table(heatmap_data, file = "Matrix_cazymes_signf.txt", sep = "\t",
            row.names = TRUE, col.names = NA)


# PCA of normalized data
vsd <- varianceStabilizingTransformation(dds, blind = FALSE)
pca_data <- plotPCA(vsd, intgroup = "Group", returnData = TRUE)
percentVar <- round(100 * attr(pca_data, "percentVar"))

ggplot(pca_data, aes(x = PC1, y = PC2, color = Group)) +
  geom_point(size = 3) +
  xlab(paste0("PC1: ", percentVar[1], "% variance")) +
  ylab(paste0("PC2: ", percentVar[2], "% variance")) +
  theme_minimal() +
  labs(title = "PCA of CAZyme Counts")





# Extract PCA loadings (weights of CAZymes in PCs)
loadings <- as.data.frame(pca_result$rotation)

# Rank CAZymes by absolute contributions to PC1 and PC2
top_PC1 <- loadings[order(abs(loadings$PC1), decreasing = TRUE), ][1:20, ]
top_PC2 <- loadings[order(abs(loadings$PC2), decreasing = TRUE), ][1:20, ]

# Create a combined table
top_PC1$PC <- "PC1"
top_PC2$PC <- "PC2"
top_contributors <- rbind(top_PC1, top_PC2)

# Print results
print("Top CAZymes driving PC1 and PC2:")
print(top_contributors)

# Extract PCA sample scores
pca_scores <- as.data.frame(pca_result$x)

# Ensure row names match sample names
rownames(pca_scores) <- colnames(cazyme_data)

# Compute correlation between CAZyme abundance and PCA scores (PC1 and PC2)
cor_matrix <- cor(t(cazyme_data), pca_scores[, 1:2]) 

# Convert to dataframe
cor_matrix <- as.data.frame(cor_matrix)

# Select top correlated CAZymes for PC1 and PC2
top_corr_PC1 <- cor_matrix[order(abs(cor_matrix$PC1), decreasing = TRUE), ][1:20, ]
top_corr_PC2 <- cor_matrix[order(abs(cor_matrix$PC2), decreasing = TRUE), ][1:20, ]

print("Top CAZymes correlated with PC1 (driving separation):")
print(top_corr_PC1)

print("Top CAZymes correlated with PC2:")
print(top_corr_PC2)

# Identify PCA-contributing CAZymes that are also significant in DESeq2
sig_top_PC1 <- sig_deseq[rownames(sig_deseq) %in% rownames(top_PC1), ]
sig_top_PC2 <- sig_deseq[rownames(sig_deseq) %in% rownames(top_PC2), ]

print("Significant DE CAZymes in PC1:")
print(sig_top_PC1)

print("Significant DE CAZymes in PC2:")
print(sig_top_PC2)

# Extract PCA cluster assignments
pca_cluster_table <- data.frame(
  Sample = rownames(pca_data),
  PCA_Cluster = pca_data$Cluster,
  Group = pca_data$Group
)

pca_cluster_table$Top_CAZymes_PC1 <- paste(rownames(top_PC1), collapse = ", ")
pca_cluster_table$Top_CAZymes_PC2 <- paste(rownames(top_PC2), collapse = ", ")

# Extract top contributing CAZymes
top_cazymes <- unique(c(rownames(top_PC1), rownames(top_PC2)))

# Subset the cazyme_data matrix for the selected CAZymes
subset_cazyme_data <- cazyme_data[top_cazymes, ]


# Convert row names (CAZymes) into a column
subset_cazyme_data$CAZyme <- rownames(subset_cazyme_data)

# Convert to long format using melt()
library(reshape2)
melted_data <- melt(subset_cazyme_data, id.vars = "CAZyme", variable.name = "Sample", value.name = "Count")

# Merge with metadata
melted_data <- merge(melted_data, metadata, by.x = "Sample", by.y = "row.names")

# Check structure
head(melted_data)

pca_data$Sample <- rownames(pca_data)  # Move rownames into a column
pca_data$Cluster <- as.factor(pca_data$Cluster)  # Ensure Cluster is a factor
# Merge PCA cluster assignments into melted_data
melted_data <- merge(melted_data, pca_data[, c("Sample", "Cluster")], by = "Sample")
ggplot(melted_data, aes(x = Cluster, y = Count, fill = Cluster)) +
  geom_boxplot(alpha = 0.7) +
  facet_wrap(~ CAZyme, scales = "free") +
  theme_minimal() +
  labs(title = "Expression of PCA-Contributing CAZymes per PCA Cluster",
       x = "PCA Cluster",
       y = "CAZyme Counts") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


ggplot(melted_data, aes(x = Cluster, y = Count, fill = Cluster)) +
  geom_violin(alpha = 0.7) +
  geom_jitter(width = 0.2, size = 1, alpha = 0.5) +  # Add individual points
  facet_wrap(~ CAZyme, scales = "free") +
  theme_minimal() +
  labs(title = "Violin Plot of PCA-Contributing CAZymes per PCA Cluster",
       x = "PCA Cluster",
       y = "CAZyme Counts") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

color_palette <- c("#E69F00", "#56B4E9","#009E73" ,
                   "#9467bd", "#CC79A7",
                   "#F0E442" ,"#0072B2","#D55E00",
                   "#999999", "#000000")


#############################
#Z-score normalization

# Convert raw counts to Z-scores
zscore_counts <- t(scale(t(cazyme_data)))  

# Subset top CAZymes
subset_cazyme_data <- zscore_counts[top_cazymes, ]
subset_cazyme_data <- as.data.frame(subset_cazyme_data)
# Convert to long format
subset_cazyme_data$CAZyme <- rownames(subset_cazyme_data)
melted_data <- melt(subset_cazyme_data, id.vars = "CAZyme", variable.name = "Sample", value.name = "Zscore")

# Merge with metadata
melted_data <- merge(melted_data, metadata, by.x = "Sample", by.y = "row.names")

#improved violin plot 
ggplot(melted_data, aes(x = Cluster, y = Count, fill = Cluster)) +
  geom_violin(alpha = 0.7) +
  geom_jitter(aes(color = Cluster), width = 0.2, size = 1.5, alpha = 0.7) +  # Jitter points color-matched to clusters
  facet_wrap(~ CAZyme, scales = "free") +
  scale_color_manual(values = color_palette) +  # Ensure consistent colors
  scale_fill_manual(values = color_palette) +
  theme_classic() +
  labs(title = "Violin Plot of PCA-Contributing CAZymes per PCA Cluster",
       x = "PCA Cluster",
       y = "Normalized CAZyme Gene Counts (Z-score)") +
  theme(axis.text.x = element_text(angle = 0, hjust = 1))

