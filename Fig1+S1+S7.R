library("ggplot2"); packageVersion("ggplot2")

#################### Figure 1 (Bifidobacterium Abundance in Healthy) ###########################
Bifs <- read.table(file="/Users/tommyauchtung/Desktop/Fig1_TopFiveHealthyBifs.txt", header = TRUE, sep = "\t")
Bifs$species <- factor(Bifs$species, levels=c("B. adolescentis","B. longum","B. bifidum","B. pseudocatenulatum","B. breve"))
#Abundance
ggplot(Bifs) +
  geom_smooth(aes(x=age, y=abundance, colour = species), method="loess", size = 4) +
  theme_bw() +
  theme(axis.text.x = element_text(size=30, color='black'),
        axis.text.y = element_text(size=30, color='black'),
        axis.title.x = element_text(size=30, color='black',margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(size=30, color='black',margin = margin(t = 0, r = 20, b = 0, l = 0)),
        legend.title = element_blank(),
        legend.position = c(0.9, 0.85),
        #legend.position = "top",
        legend.key.size = unit(1.5, 'cm'),
        legend.text = element_text(size=25, face ="italic"),
        #unit(4, "cm"),
        panel.border = element_blank(),
        axis.line    = element_line(color='black'),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin=margin(l=20,b=20,t=20,r=20,unit = "pt")) +
  coord_cartesian(xlim = c(0, 80), ylim = c(0,9), expand = FALSE) +
  scale_colour_manual(values=c("#002f6c","green3",  "#FF0000","#FFCD00","purple")) +
  labs(x = "Age (Years)", y = "Percent Abundance") +
  scale_x_continuous(breaks=c(0,10,20,30,40,50,60,70,80)) +
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9))

#Export 2000 x 1000 tiff

#################### Figure S1 (Bifidobacterium Abundance in Unhealthy) ###########################
Bifs <- read.table(file="/Users/tommyauchtung/Desktop/FigS1_UnhealthyBifsTop5.txt", header = TRUE, sep = "\t")
Bifs$Species <- factor(Bifs$Species, levels=c("B. adolescentis","B. longum","B. bifidum","B. pseudocat","B. breve"))
ggplot(Bifs) +
  geom_smooth(aes(x=Age, y=Abundance, colour = Species), method="loess", size = 4) +
  theme_bw() +
  theme(axis.text.x = element_text(size=30, color='black'),
        axis.text.y = element_text(size=30, color='black'),
        axis.title.x = element_text(size=30, color='black',margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(size=30, color='black',margin = margin(t = 0, r = 20, b = 0, l = 0)),
        legend.title = element_blank(),
        legend.position = c(0.9, 0.8),
        legend.key.size = unit(1.5, 'cm'),
        legend.text = element_text(size=25, face ="italic"),
        panel.border = element_blank(),
        axis.line    = element_line(color='black'),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin=margin(l=20,b=20,t=20,r=20,unit = "pt")) +
  coord_cartesian(xlim = c(0, 80), ylim = c(0,9), expand = FALSE) +
  scale_colour_manual(values=c("#002f6c","green3",  "#FF0000","#FFCD00","purple")) +
  labs(x = "Age (Years)", y = "Percent Abundance") +
  scale_x_continuous(breaks=c(0,10,20,30,40,50,60,70,80)) +
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9))

#Export 2000 x 1000 tiff

#################### Figure S7 (B. adolescentis Abundance by Continent) ###########################
BifSpecies <- read.table(file="/Users/tommyauchtung/Desktop/FigS7_HealthyBadolescentisByContinentSelect.txt", header = TRUE, sep = "\t")
ggplot(BifSpecies) +
  geom_smooth(aes(x=age, y=abundance, colour = continent), method="loess", size = 4) +
  theme_bw() +
  theme(axis.text.x = element_text(size=30, color='black'),
        axis.text.y = element_text(size=30, color='black'),
        axis.title.x = element_text(size=30, color='black',margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(size=30, color='black',margin = margin(t = 0, r = 20, b = 0, l = 0)),
        legend.title = element_blank(),
        legend.position = "top",
        legend.key.size = unit(1.0, 'cm'),
        legend.text = element_text(size=25, face ="italic"),
        panel.border = element_blank(),
        axis.line    = element_line(color='black'),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin=margin(l=20,b=20,t=20,r=20,unit = "pt")) +
  coord_cartesian(xlim = c(0, 80), ylim = c(0,7), expand = FALSE) +
  labs(x = "Age (Years)", y = "Percent Abundance") +
  scale_x_continuous(breaks=c(0,10,20,30,40,50,60,70,80)) +
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7))

#Export 2000 x 1200 tiff
