library(ggplot2)

#Read data
data1 <- read.csv("Fig8_Folate_Data.csv")

posn.d <- position_dodge(width=0.95)

#Plot
Folate <-ggplot(data1, aes(x=reorder(Strain, -Normalized), y=Normalized)) +
  stat_summary(fun.data=mean_sdl, geom="bar", position=posn.d) + 
  stat_summary(fun.data=mean_cl_boot, geom="errorbar", position=posn.d, width=0.3) +
  labs(y = "Extracellular Folate (ng/mL)") +
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_text(size=10, angle=45, vjust = 1, hjust = 1, color = "black")) +
  theme(axis.title.x=element_text(size=14, color = "black")) +
  theme(axis.title.y=element_text(size=14, color = "black")) +
  theme(axis.text.y=element_text(size=14, angle=0, color = "black")) +
  theme(legend.text=element_text(size=14),legend.title=element_text(size=14)) +
  theme(strip.text.x = element_text(size = 14, colour = "black")) +
  facet_wrap(. ~ Category, scales = "free") +
  scale_fill_manual(values=mycols) +
  scale_color_manual(values=mycols) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 400), breaks = seq(0, 400, by = 50))
#theme(panel.spacing = unit(1, "cm", data = NULL))
Folate


#####

data2 <- read.csv("Fig8_Folate_Genes.csv")

data3 <- subset(data2, Category == "B. adolescentis")

#pathway order
data3$Completeness2 <- factor(data3$Completeness2,levels = c("Absent",
                                               "Partial",
                                               "Complete"))

data3$Deidentified <- factor(data3$Deidentified,levels = c("B. adolescentis iVS-1",
                                               "B. adolescentis SH36",
                                               "B. adolescentis SH41",
                                               "B. adolescentis SH38",
                                               "B. adolescentis SH60",
                                               "B. adolescentis L2-32",
                                               "B. adolescentis SH39",
                                               "B. adolescentis SH18",
                                               "B. adolescentis ATCC 15703",
                                               "B. adolescentis SH170",
                                               "B. adolescentis SH171",
                                               "B. adolescentis PRL2019",
                                               "B. adolescentis SH172",
                                               "B. adolescentis SH169",
                                               "B. adolescentis SH240"))

Genes1 <- ggplot(data3, aes(x=Deidentified, y=Line1, fill = as.factor(Completeness2))) +
  geom_point(alpha=1, size = 5, colour="black", pch=21) +
  geom_text(aes(label=Count, colour = "black", size =1)) +
  theme_classic() +
  ylim(1, 2) +
  labs(x ="", y = "") +
  scale_fill_manual(values=c("lightgreen", "darkgreen", "white")) +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.title.y=element_text(size=14)) +
  scale_size(range = c(5, 10), name="Population (M)") +
  theme(axis.line=element_blank(),axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.position="none",
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes1



#####
data4 <- subset(data2, Category == "Comparator")

#pathway order
data4$Completeness2 <- factor(data4$Completeness2,levels = c("Absent",
                                               "Partial",
                                               "Complete"))
#strain order
data4$Strain <- factor(data4$Strain,levels = c("B. longum BB536",
                                               "S. thermophilus ATCC 19258",
                                               "L. lactis ATCC 11454",
                                               "L. plantarum 299v",
                                               "B. longum 35624",
                                               "B. lactis BB-12",
                                               "B. lactis Bl-04",
                                               "B. lactis HN019",
                                               "H. coagulans BC30",
                                               "L. acidophilus NCFM",
                                               "L. bulgaricus ATCC 11842",
                                               "L. paracasei Shirota",
                                               "L. reuteri ATCC PTA 6475",
                                               "L. rhamnosus HN001",
                                               "L. rhamnosus GG",
                                               "P. acidilactici ATCC 8042"
))

Genes2 <- ggplot(data4, aes(x=Strain, y=Line1, fill = as.factor(Completeness2))) +
  geom_point(alpha=1, size = 5, colour="black", pch=21) +
  theme_classic() +
  ylim(1, 2) +
  labs(x ="", y = "") +
  scale_fill_manual(values=c("white", "lightgreen","darkgreen")) +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.title.y=element_text(size=14)) +
  scale_size(range = c(3, 6)) +
  labs(fill = "Folate Production Pathway") +
  theme(panel.grid.minor = element_line(colour="grey", size=0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position="top",
        legend.box="horizontal") +
  guides(colour = guide_colourbar(title.position="top", title.hjust = 0.5),
         fill = guide_legend(title.position="top", title.hjust = 0.5, override.aes = list(shape = 21))) +
  theme(legend.text=element_text(size=14)) +
  theme(legend.title=element_text(size=14)) +
  theme(axis.line=element_blank(),axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes2

