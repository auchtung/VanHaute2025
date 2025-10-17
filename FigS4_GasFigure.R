library(ggplot2)

data333 <- read.csv("FigS4_GasReduction")

data333$Strain <- factor(data333$Strain,levels = c("B. adolescentis SH39",
                                                   "B. adolescentis SH36",
                                                   "B. adolescentis SH171",
                                                   "B. adolescentis SH170",
                                                   "B. adolescentis iVS-1",
                                                   "B. adolescentis SH18",
                                                   "B. adolescentis L2-32",
                                                   "B. adolescentis SH41",
                                                   "B. adolescentis SH172",
                                                   "B. adolescentis PRL2019",
                                                   "B. adolescentis SH240",
                                                   "B. adolescentis SH169",
                                                   "B. adolescentis ATCC 15703",
                                                   "B. adolescentis SH38",
                                                   "B. adolescentis SH60"))


GasReduc <- 
  ggplot(data333, aes(x=Strain, y = NegGasReduction, fill=Carbohydrate)) +
  geom_boxplot(outlier.shape=NA) +
  geom_point(aes(y=NegGasReduction, group=Carbohydrate, color = Carbohydrate, shape = Donor), 
             stat="identity", 
             size=2.5, 
             position = position_jitterdodge(0.3, dodge.width = .9)) +
  theme_classic() +
  scale_fill_manual(values=c("#1b9e77", "#d95f02")) +
  scale_color_manual(values=c("black","#1b9e77", "#d95f02")) +
  xlab("") +
  scale_y_continuous(expand = c(0, 0), limits = c(-100,0)) +
  ylab("% Change in Gas") +
  theme(axis.text.x=element_text(size=12, colour = 'black', angle= 30, vjust = 1, hjust=1),
        axis.title.y=element_text(size=16)) +
  theme(axis.text.y=element_text(size=16, colour = 'black'),axis.title=element_text(size=24)) +
  theme(legend.position = "none") +
  theme(legend.text=element_text(size=16)) +
  theme(legend.title=element_text(size=16)) +
  theme(plot.title = element_text(color="black", size=16, face="bold", hjust = 0.5)) +
  geom_hline(yintercept=0, linetype="dashed", color = "black") +
  theme(panel.background = element_rect(fill = "transparent",colour = NA), # or theme_blank()
        panel.grid.minor = element_blank(), 
        panel.grid.major = element_blank(),
        plot.background = element_rect(fill = "transparent",colour = NA)) +
  theme(strip.background = element_blank())
GasReduc


