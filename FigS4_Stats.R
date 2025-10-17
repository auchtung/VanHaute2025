GasReduction <- read.table(file="/Users/tommyauchtung/Desktop/FigS4_TableS16.txt", header = TRUE, sep = "\t")

#Subset and test by strain
SH36 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH36")
wilcox.test(Gas ~ Strain, data=SH36)

ATCC15703 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis ATCC 15703")
wilcox.test(Gas ~ Strain, data=ATCC15703)

iVS1 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis iVS-1")
wilcox.test(Gas ~ Strain, data=iVS1)

L232 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis L2-32")
wilcox.test(Gas ~ Strain, data=L232)

PRL2019 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis PRL2019")
wilcox.test(Gas ~ Strain, data=PRL2019)

SH169 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH169")
wilcox.test(Gas ~ Strain, data=SH169)

SH170 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH170")
wilcox.test(Gas ~ Strain, data=SH170)

SH171 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH171")
wilcox.test(Gas ~ Strain, data=SH171)

SH172 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH172")
wilcox.test(Gas ~ Strain, data=SH172)

SH18 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH18")
wilcox.test(Gas ~ Strain, data=SH18)

SH38 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH38")
wilcox.test(Gas ~ Strain, data=SH38)

SH39 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH39")
wilcox.test(Gas ~ Strain, data=SH39)

SH41 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH41")
wilcox.test(Gas ~ Strain, data=SH41)

SH60 <- subset(GasReduction, Strain == "No B. adolescentis added" | Strain == "B. adolescentis SH60")
wilcox.test(Gas ~ Strain, data=SH60)