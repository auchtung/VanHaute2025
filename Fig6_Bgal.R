library(ggplot2)

data1 <- read.csv("Bgal_data2.csv")
data2 <- subset(data1, Phase == "Midlog" & CellType == "Intact Cells" & Substrate == "Lactose")
posn.d <- position_dodge(width=0.95)

#Plot 
Bgal <-ggplot(data2, aes(x=reorder(Strain, -Activity), y=Activity)) +
  stat_summary(fun.data=mean_sdl, geom="bar", position=posn.d) + 
  stat_summary(fun.data=mean_cl_boot, geom="errorbar", position=posn.d, width=0.3) +
  labs(y = "β-galactosidase activity (Miller units)") +
  labs(x = "") +
  theme_classic() +
  theme(axis.text.x=element_text(size=10, angle=45, vjust = 1, hjust = 1, color = "black")) +
  theme(axis.title.x=element_text(size=14, color = "black")) +
  theme(axis.title.y=element_text(size=14, color = "black")) +
  theme(axis.text.y=element_text(size=14, angle=0, color = "black")) +
  theme(legend.text=element_text(size=14),legend.title=element_text(size=14)) +
  theme(strip.text.x = element_text(size = 14, colour = "black")) +
  facet_wrap(. ~ Category, scales = "free") +
  theme(legend.position="none") +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 250), breaks = seq(0, 250, by = 50))
Bgal

data3 <- read.csv("Bgal_Gene_Data_Stacked.csv")

data4 <- subset(data3, Category == "B.adolescentis")

#strain order
data4$Strain <- factor(data4$Strain,levels = c("B. adolescentis SH39",
                                                           "B. adolescentis SH36",
                                                           "B. adolescentis SH171",
                                                           "B. adolescentis SH170",
                                                           "B. adolescentis iVS-1",
                                                           "B. adolescentis SH18",
                                                           "B. adolescentis L2-32",
                                                           "B. adolescentis SH41",
                                                           "B. adolescentis SH172",
                                                           "B. adolescentis PRL 2019",
                                                           "B. adolescentis SH240",
                                                           "B. adolescentis SH169",
                                                           "B. adolescentis ATCC 15703",
                                                           "B. adolescentis SH38",
                                                           "B. adolescentis SH60"))

Genes1 <- ggplot(data4, aes(x=Strain, y=Count, fill = GHFamily)) +
  geom_bar(position="stack", stat="identity", width = .75) +
  theme_classic() +
  scale_y_continuous(breaks = seq(0, 9, by=3), limits=c(0,9)) +
  labs(x ="", y = "") +
  ylab("Copy number") +
  scale_fill_manual(values=c("#0700C4", "#c6dbef", "#00A3FF", "#6baed6", "#3182bd", "#007AFF")) +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.text.y=element_text(size=14, color = 'black', hjust = 1, vjust = 0.5),
        axis.title.y=element_text(size=14)) +
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        legend.position="none",
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes1



#####
data5 <- subset(data3, Category == "Comparator")

data5$Strain <- factor(data5$Strain,levels = c("L. acidophilus NCFM",
                                               "L. bulgaricus ATCC 11842",
                                               "S. thermophilus ATCC 19258",
                                               "B. longum BB536",
                                               "B. lactis HN019",
                                               "B. lactis BB-12",
                                               "B. lactis Bl-04",
                                               "B. longum 35624",
                                               "H. coagulans BC30",
                                               "L. lactis ATCC 11454",
                                               "L. paracasei Shirota",
                                               "L. plantarum 299v",
                                               "L. reuteri ATCC PTA 6475",
                                               "L. rhamnosus GG",
                                               "L. rhamnosus HN001",
                                               "P. acidilactici ATCC 8042"
                                               ))

Genes2 <- ggplot(data5, aes(x=Strain, y=Count, fill = GHFamily)) +
  geom_bar(position="stack", stat="identity", width = .75) +
  theme_classic() +
  scale_y_continuous(breaks = seq(0, 9, by=3), limits=c(0,9)) +
  labs(x ="", y = "") +
  scale_fill_manual(values=c("#0700C4", "#c6dbef", "#00A3FF", "#6baed6", "#3182bd", "#007AFF")) +
  theme(axis.text.x=element_text(size=14, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.text.y=element_text(size=14, color = 'black', hjust = 1, vjust = 0.5),
        axis.title.y=element_text(size=14)) +
  labs(fill = "") +
  theme(panel.grid.minor = element_line(colour="grey", size=0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position="top",
        legend.box="horizontal") +
  theme(legend.text=element_text(size=14), legend.title=element_text(size=14)) +
  guides(fill = guide_legend(title.position="top", nrow =1, title.hjust = 0.5)) +
  labs(fill = "β-galactosidase Gene Families") +
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        #axis.text.y=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes2
