library(ggplot2)

Samples <- read.csv("NumberSamplesByAge.csv")

NumberSamples <- ggplot(data=Samples) +
  geom_line(aes(x = age, y=samples), linewidth = 4) +
  theme_classic() +
  theme(axis.text.x = element_text(size=30, color='black'),
        axis.text.y = element_text(size=30, color='black'),
        axis.title.x = element_text(size=30, color='black',margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(size=30, color='black',margin = margin(t = 0, r = 20, b = 0, l = 0)),
        legend.title = element_blank(),
        legend.position = c(0.9, 0.85),
        legend.key.size = unit(1.5, 'cm'),
        legend.text = element_text(size=25, face ="italic"),
        panel.border = element_blank(),
        axis.line    = element_line(color='black'),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin=margin(l=20,b=20,t=20,r=20,unit = "pt")) +
  theme(legend.position = "none") +
  labs(x ="", y = "") +
  coord_cartesian(xlim = c(0, 80), ylim = c(0,600), expand = FALSE) +
  theme(axis.ticks.y = element_blank()) +
  labs(x = "Age (Years)", y = "# of Samples") +
  scale_x_continuous(breaks=c(0,10,20,30,40,50,60,70,80)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0,600), breaks = seq(from = 0, to = 600, by = 100))
NumberSamples

  