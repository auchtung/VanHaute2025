library(ggplot2)

data1 <- read.csv("Fig7_GABA_data.csv")

GABA <- ggplot(data=data1, aes(x=reorder(Strain, -mM.GABA), y=mM.GABA)) +
  geom_bar(position = "dodge", stat = "identity") +
  theme_classic() +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 55, hjust = 1, vjust = 1),
        axis.title.y=element_text(size=14)) +
  theme(axis.text.y=element_text(size=14, color = 'black'),axis.title=element_text(size=14)) +
  theme(legend.position = "right") +
  theme(legend.text=element_text(size=14)) +
  theme(legend.title=element_text(size=14)) +
  labs(x ="", y = "mM GABA") +
  theme(strip.text.x = element_text(size = 14, colour = "black")) +
  theme(legend.title=element_blank()) +
  theme(legend.position="none") +
  scale_y_continuous(expand = c(0, 0), limits = c(0,15)) +
  facet_wrap(.~Category, scales = "free")
#ylim(0, 100) +
GABA


data2 <- read.csv("Fig7_GABA_genes.csv")

data3 <- subset(data2, Category == "Badolescentis")

data3$is_bold <- ifelse(data3$Symb == "Disrupted", "Yes", "No")

data3$Strain <- factor(data3$Strain,levels = c("B. adolescentis PRL2019",
                                               "B. adolescentis SH18",
                                               "B. adolescentis SH39",
                                               "B. adolescentis SH172",
                                               "B. adolescentis SH38",
                                               "B. adolescentis SH170",
                                               "B. adolescentis iVS-1",
                                               "B. adolescentis L2-32",
                                               "B. adolescentis SH36",
                                               "B. adolescentis SH171",
                                               "B. adolescentis SH60",
                                               "B. adolescentis SH240",
                                               "B. adolescentis ATCC 15703",
                                               "B. adolescentis SH169",
                                               "B. adolescentis SH41"))

Genes1 <- ggplot(data3, aes(x=Strain, y=Line, size = Count, color = Gene2, shape = Symb)) +
  geom_point(alpha=0.7) +
  theme_classic() +
  ylim(1, 2) +
  labs(x ="", y = "") +
  geom_col(just = 0.75) +
  scale_color_manual(values=c("orange", "darkorange3")) +
  scale_shape_manual(values=c(4, 19)) +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.title.y=element_text(size=14)) +
  scale_size(range = c(15, 6), name="") +
  theme(axis.line=element_blank(),axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.position="none",
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes1


data4 <- subset(data2, Category == "Comparator")

data4$Strain <- factor(data4$Strain,levels = c("L. plantarum 299v",
                                               "L. lactis ATCC 11454",
                                               "B. lactis Bl-04",
                                               "B. lactis BB-12",
                                               "B. lactis HN019",
                                               "B. longum 35624",
                                               "B. longum BB536",
                                               "H. coagulans BC30",
                                               "L. acidophilus NCFM",
                                               "L. bulgaricus ATCC 11842",
                                               "L. paracasei Shirota",
                                               "L. reuteri ATCC PTA 6475",
                                               "L. rhamnosus GG",
                                               "L. rhamnosus HN001",
                                               "P. acidilactici ATCC 8042",
                                               "S. thermophilus ATCC 19258"))


Genes2 <- ggplot(data4, aes(x=Strain, y=Line, size = Count, color = Gene, shape = Symb)) +
  geom_point(alpha=0.7) +
  theme_classic() +
  ylim(1, 2) +
  labs(x ="", y = "") +
  geom_col(just = 1) +
  guides(shape = guide_legend(override.aes = list(size = 6),title = "GABA Production Genes", title.position="top",  title.hjust = 0.5)) +
  theme(panel.grid.minor = element_line(colour="grey", size=0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position="top",
        legend.box="horizontal") +
  theme(legend.text=element_text(size=14), legend.title=element_text(size=14)) +
  scale_color_manual(values=c("orange", "darkorange3", "white")) +
  scale_shape_manual(values=c(4, 19)) +
  theme(axis.text.x=element_text(size=10, color = 'black', angle = 30, hjust = 1, vjust = 1),
        axis.title.y=element_text(size=14)) +
  scale_size(range = c(15, 6)) +
  guides(size = "none") +
  guides(color = "none") +
  theme(
    legend.position = c(0.5, 0.85), # Adjust these coordinates to move it closer
    legend.direction = "horizontal",
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt") # Reduce/remove margin
  ) +
  theme(axis.line=element_blank(),axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        panel.background=element_blank(),panel.border=element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),plot.background=element_blank())
Genes2


