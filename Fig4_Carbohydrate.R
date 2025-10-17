library(ComplexHeatmap)
library(ggplot2)

##Figure 4

data1 <- read.csv("Fig4_CarbohydrateProfiles_OD.csv")

# Split and column names
hm_col_names <- data.frame(matrix_column = rownames(data54)[1:15]) %>%
  separate(matrix_column, into = c("Carbohydrate"), sep = "[.]", remove = FALSE)

S7_hm_col = circlize::colorRamp2(c(0, 0.75, 1.5), c("blue", "#ffffbf", "red"))

row.subsections <- c(8,39)
row_split = data.frame(rep(c("A", "B"), row.subsections))

#Heatmap
gen_hm_Badol_all <- Heatmap(as.matrix(data54[, 1:15]), 
                            name = "OD620", 
                            border = TRUE,
                            clustering_distance_columns = "euclidean",
                            clustering_method_columns = "ward.D",
                            row_dend_reorder = FALSE,
                            row_dend_width = unit(1, "cm"),
                            row_split = data.frame(rep(c("Plating", "Broth"), row.subsections)),
                            row_gap = unit(4, "mm"),
                            col = S7_hm_col,
                            column_names_gp = gpar(fontsize = 24),
                            row_names_gp = gpar(fontsize = 24),
                            column_title = "B. adolescentis Strains", 
                            column_title_side = "bottom",
                            column_title_gp = gpar(fontsize = 24, fontface = "bold"),
                            column_names_rot = 45, 
                            na_col = "black",
                            row_title_gp = gpar(fontsize = 24),
                            cluster_rows = TRUE,
                            cluster_columns = TRUE,
                            heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                        title_gp = gpar(fontsize=20),
                                                        grid_width = unit(.75, "cm"),
                                                        legend_height = unit(4, "cm")),
                            cluster_column_slices = FALSE)
#right_annotation = anno1)
draw(gen_hm_Badol_all)

gen_hm_Badol_plating <- Heatmap(as.matrix(data55[, 1:15]), 
                                name = "OD620", 
                                border = TRUE,
                                clustering_distance_columns = "euclidean",
                                clustering_method_columns = "ward.D",
                                row_dend_reorder = FALSE,
                                col = S7_hm_col,
                                row_names_gp = gpar(fontsize = 12),
                                column_title_gp = gpar(fontsize = 16, fontface = "bold"),
                                column_names_rot = 45, 
                                na_col = "black",
                                cluster_rows = FALSE,
                                cluster_columns = FALSE,
                                heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                            title_gp = gpar(fontsize=20),
                                                            grid_width = unit(.75, "cm"),
                                                            legend_height = unit(4, "cm")),
                                cluster_column_slices = FALSE)
#right_annotation = anno1)
draw(gen_hm_Badol_plating)

gen_hm_Badol_broth <- Heatmap(as.matrix(data56[, 1:15]), 
                              name = "OD620", 
                              border = TRUE,
                              clustering_distance_columns = "euclidean",
                              clustering_method_columns = "ward.D",
                              row_dend_reorder = FALSE,
                              col = S7_hm_col,
                              row_names_gp = gpar(fontsize = 12),
                              column_title = "B. adolescentis Strains", 
                              column_title_side = "bottom",
                              column_title_gp = gpar(fontsize = 16, fontface = "bold"),
                              column_names_rot = 45, 
                              na_col = "black",
                              cluster_rows = FALSE,
                              cluster_columns = FALSE,
                              heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                          title_gp = gpar(fontsize=20),
                                                          grid_width = unit(.75, "cm"),
                                                          legend_height = unit(4, "cm")),
                              cluster_column_slices = FALSE)
draw(gen_hm_Badol_broth)

gen_hm_Comparisons <- Heatmap(as.matrix(data72[, 1:16]), 
                              name = "OD620", 
                              border = TRUE,
                              clustering_distance_columns = "euclidean",
                              clustering_method_columns = "ward.D",
                              row_dend_reorder = FALSE,
                              col = S7_hm_col,
                              row_title_gp = gpar(fontsize = 24),
                              row_split = data.frame(rep(c("Plating", "Broth"), row.subsections)),
                              row_gap = unit(4, "mm"),
                              column_names_gp = gpar(fontsize = 24),
                              row_names_gp = gpar(fontsize = 24),
                              #column_title = levels(hm_col_names$Category),
                              column_title = "Comparator Strains", 
                              column_title_side = "bottom",
                              column_title_gp = gpar(fontsize = 24, fontface = "bold"),
                              column_names_rot = 45, 
                              na_col = "black",
                              cluster_rows = TRUE,
                              cluster_columns = TRUE,
                              heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                          title_gp = gpar(fontsize=20),
                                                          grid_width = unit(.75, "cm"),
                                                          legend_height = unit(4, "cm")),
                              cluster_column_slices = FALSE)
draw(gen_hm_Comparisons)

gen_hm_Comparisons_plating <- Heatmap(as.matrix(data73[, 1:16]), 
                                      name = "OD620", 
                                      border = TRUE,
                                      clustering_distance_columns = "euclidean",
                                      clustering_method_columns = "ward.D",
                                      row_dend_reorder = FALSE,
                                      col = S7_hm_col,
                                      row_names_gp = gpar(fontsize = 12),
                                      column_title_gp = gpar(fontsize = 16, fontface = "bold"),
                                      column_names_rot = 45, 
                                      na_col = "black",
                                      cluster_rows = FALSE,
                                      cluster_columns = FALSE,
                                      heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                                  title_gp = gpar(fontsize=20),
                                                                  grid_width = unit(.75, "cm"),
                                                                  legend_height = unit(4, "cm")),
                                      cluster_column_slices = FALSE)
draw(gen_hm_Comparisons_plating)

gen_hm_Comparisons_broth <- Heatmap(as.matrix(data74[, 1:16]), 
                                    name = "OD620", 
                                    border = TRUE,
                                    clustering_distance_columns = "euclidean",
                                    clustering_method_columns = "ward.D",
                                    row_dend_reorder = FALSE,
                                    col = S7_hm_col,
                                    row_names_gp = gpar(fontsize = 12),
                                    column_title = "Comparator Strains", 
                                    column_title_side = "bottom",
                                    column_title_gp = gpar(fontsize = 16, fontface = "bold"),
                                    column_names_rot = 45, 
                                    na_col = "black",
                                    row_names_max_width = unit(20, "cm"),
                                    cluster_rows = FALSE,
                                    cluster_columns = FALSE,
                                    heatmap_legend_param = list(labels_gp = gpar(fontsize = 20),
                                                                title_gp = gpar(fontsize=20),
                                                                grid_width = unit(.75, "cm"),
                                                                legend_height = unit(4, "cm")),
                                    cluster_column_slices = FALSE)
gen_hm_Comparisons_broth
draw(gen_hm_Comparisons_broth)


Final_Grid <- gen_hm_Badol_all + gen_hm_Comparisons
Final_Grid
draw(Final_Grid, ht_gap = unit(0.66, "cm"))



