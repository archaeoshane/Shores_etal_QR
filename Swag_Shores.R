rm(list = ls())
options(scipen=999)

library(tidyverse)


mass<- read.csv(file.choose())
pplots<- read.csv(file.choose())
spatial<-read.csv(file.choose())
refits<-read.csv(file.choose())


##################Total Weight and County by Unit_Level########################

mass<-mass %>%
  mutate(mass_ct = Ct_1in +
           Ct_.75in +
           Ct_.5in +
           Ct_.25in) %>%
  mutate(mass_wt = Wt_1in +
           Wt_.75in +
           Wt_.5in +
           Wt_.25in)

pplots$Weight<-as.numeric(pplots$Weight)

pplots.weight<-pplots %>%
  select(Unit_Level, Weight) %>%
  remove_missing(.) %>%
  group_by(Unit_Level) %>%
  summarise(plot_wt = sum(Weight))

pplots.count<-pplots %>%
  select(Unit_Level, Weight) %>%
  remove_missing(.) %>%
  group_by(Unit_Level) %>%
  summarise(plot_ct = n()) 

weight.level<- mass %>%
  select(Unit_Level, mass_wt) %>%
  full_join(pplots.weight) %>%
  mutate(mass_wt = replace_na(mass_wt, 0))%>%
  mutate(plot_wt = replace_na(plot_wt, 0))%>%
  mutate(total_wt = plot_wt + mass_wt)%>%
  separate(Unit_Level, into = c("Unit", "Level"), sep = "-")

count.level<- mass %>%
  select(Unit_Level, mass_ct) %>%
  full_join(pplots.count) %>%
  mutate(mass_ct = replace_na(mass_ct, 0))%>%
  mutate(plot_ct = replace_na(plot_ct, 0))%>%
  mutate(total_ct = plot_ct + mass_ct) %>%
  separate(Unit_Level, into = c("Unit", "Level"), sep = "-")


weight.level %>%
  filter(Unit == "N500E399") %>%
ggplot(., aes(x = Level, y = total_wt)) +
  geom_bar(stat = "identity") +
  labs(title = "N500E399 - Total Weight by Level",
       x = "Level",
       y = "Total Weight (g)") +
  scale_x_discrete(limits=rev) +
  coord_flip()


weight.level %>%
  filter(Unit == "N501E399") %>%
  ggplot(., aes(x = Level, y = total_wt)) +
  geom_bar(stat = "identity") +
  labs(title = "N501E399 - Total Weight by Level",
       x = "Level",
       y = "Total Weight (g)") +
  scale_x_discrete(limits=rev) +
  coord_flip()


##################Plot Accuracy################################

plot_test_mass<-mass %>%
  select(Unit_Level, Ct_1in, Ct_.75in) %>%
  mutate(screen_ct = Ct_1in + Ct_.75in)

plot_test_pplots<-pplots %>% 
  select(Unit_Level, Grade_1in, Grade_.75in) %>%
  filter(Grade_1in == TRUE | Grade_.75in == TRUE) %>%
  group_by(Unit_Level)%>%
  summarise(plot_ct = n())

plot_test<- plot_test_mass %>%
  full_join(plot_test_pplots) %>%
  mutate(screen_ct = replace_na(screen_ct, 0))%>%
  mutate(plot_ct = replace_na(plot_ct, 0)) %>%
  mutate(plot_pct = (plot_ct/(screen_ct +plot_ct)*100))%>%
  separate(Unit_Level, into = c("Unit", "Level"), sep = "-")

write.csv(plot_test, "export_plot_test.csv")

#overall plot percent for artifact >.75"
(sum(plot_test$plot_ct)/(sum(plot_test$plot_ct)+sum(plot_test$screen_ct)))*100


##################PlanView################################

spatial$num <- as.character(spatial$num)

spatial.join<-pplots%>%
  left_join(spatial) %>%
  filter(Grade_1in == TRUE | Grade_.75in == TRUE)

fig.planview<-ggplot(spatial.join, aes(x = x, y = y)) +
  geom_point()+
  labs(title = "Planview",
       x = "Easting",
       y = "Northing") +
  theme_minimal()

fig.profile<-ggplot(spatial.join, aes(x = y, y = z)) +
  geom_point()+
  labs(title = "Profile View",
       x = "Northing",
       y = "Elevation")+
  theme_minimal()


#########################Barplot by CM##########################################


spatial.join.cm<-spatial.join %>%
  select(Unit_Level, num, z) %>%
  remove_missing()%>%
  mutate(Category = cut(z, 
                        breaks = seq(0, max(z) + .01, by = .01),
                        labels = FALSE, include.lowest = TRUE))%>%
  separate(Unit_Level, into = c("Unit", "Level"), sep = "-") 



spatial.join.cm%>%
  filter(Unit == "N500E399") %>%
  group_by(Category) %>%
  summarise(n = n()) %>%
  ggplot(., aes(x = Category, y = n)) +
  geom_bar(stat = "identity") +
  labs(title = "N500E399 - Total Count by Depth",
       x = "Elevation (cm)",
       y = "n") +
  coord_flip() +
  ylim(0, 175)+
  xlim(9930, 9990)



spatial.join.cm%>%
  filter(Unit == "N501E399") %>%
  group_by(Category) %>%
  summarise(n = n()) %>%
  ggplot(., aes(x = Category, y = n)) +
  geom_bar(stat = "identity") +
  labs(title = "N501E399 - Total Count by Depth",
       x = "Elevation (cm)",
       y = "n") +
  coord_flip()+
  ylim(0, 75)+
  xlim(9930, 9990)


  




##################Dip and Strike####################################


dip_breaks <- c(0,15,30,45,60,75,90)
dip_labels <- c("0-15","16-30", "31-45", "46-60", "61-75", "76-90")

strike_breaks <- c(0,29,59,89,119,149,179,209,239,269,299,329,360)
strike_labels <- c("000-029",
                   "030-059", 
                   "060-089", 
                   "090-119", 
                   "120-149", 
                   "150-179",
                   "000-029",
                   "030-059", 
                   "060-089", 
                   "090-119", 
                   "120-149", 
                   "150-179")

spatial.join.ds<-spatial.join %>%
  mutate(dip_category = cut(dip, breaks = dip_breaks, 
                            labels = dip_labels, include.lowest = TRUE))%>%
  mutate(strike_category = cut(strike, breaks = strike_breaks, 
                            labels = strike_labels, include.lowest = TRUE))


spatial.join.strike<- spatial.join.ds %>%
  group_by(strike_category) %>%
  summarise(n = n()) %>%
  remove_missing()

write.csv(spatial.join.strike, "export_strike.csv")

ggplot(spatial.join.strike, aes(x=strike_category, y=n)) +
  geom_bar(stat="identity")+
  labs(title = "Strike",
       x = "Strike",
       y = "n")

categories <- 6
expected_probabilities <- rep(1/categories, categories)

chisq.test(spatial.join.strike$n, p = expected_probabilities)


# Convert strike categories to numeric midpoints for plotting
strike_midpoints <- c(15, 45, 75, 105, 135, 165)

spatial.join.strike.rose <- spatial.join.strike %>%
  mutate(midpoint = strike_midpoints,
         # Mirror the bins to create the full 360° rose
         midpoint_mirror = midpoint + 180)

# Combine original and mirrored data
rose_data <- bind_rows(
  spatial.join.strike %>% mutate(midpoint = strike_midpoints),
  spatial.join.strike %>% mutate(midpoint = strike_midpoints + 180)
)

ggplot(rose_data, aes(x = midpoint, y = n)) +
  geom_bar(stat = "identity", 
           width = 29,
           fill = "gray40", 
           color = "white",
           linewidth = 0.3) +
  coord_polar(theta = "x", start = 0, direction = 1) +
  scale_x_continuous(
    limits = c(0, 360),
    breaks = c(0, 45, 90, 135, 180, 225, 270, 315),
    labels = c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  ) +
  labs(title = "Artifact Strike",
       x = NULL,
       y = NULL) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

spatial.join.dip<- spatial.join.ds %>%
  group_by(dip_category) %>%
  summarise(n = n()) %>%
  remove_missing()

write.csv(spatial.join.dip, "export_dip.csv")

ggplot(spatial.join.dip, aes(x=dip_category, y=n)) +
  geom_bar(stat="identity")+
  labs(title = "Dip",
       x = "Dip",
       y = "n")


chisq.test(spatial.join.dip$n, p = expected_probabilities)


##############refits############################################################

refits$num<-as.character(refits$num)

refit.join<-refits %>%
  left_join(spatial) %>%
  select(RefitID, Unit_Level, num, x, y, z)

refit.vertical<-refit.join %>%
  group_by(RefitID) %>%
  summarise(Difference_Cm = (abs(diff(z))*100), .groups = "drop") %>%
  remove_missing() 

mean(refit.vertical$Difference_Cm)
median(refit.vertical$Difference_Cm)

ggplot(refit.vertical, aes(x = Difference_Cm)) +
  geom_histogram(binwidth = 1) +
  labs(title = "Vertical Refit Distance", x = "Cm", y = "Density") +
  theme_minimal()
  

refit.horizontal<-refit.join %>%
  group_by(RefitID) %>%
  summarise(Difference_Cm = 100*(sqrt(diff(x)^2 + diff(y)^2)), .groups = "drop") %>%
  remove_missing() 

mean(refit.horizontal$Difference_Cm)
median(refit.horizontal$Difference_Cm)


ggplot(refit.horizontal, aes(x = Difference_Cm)) +
  geom_histogram(binwidth = 5) +
  labs(title = "Horizontal Refit Distance", x = "Cm", y = "Density") +
  theme_minimal()


refit.spatial<- refit.join %>%
  left_join(spatial.join)


fig.planview +
  geom_point(data = spatial.join, aes(x = x, y = y), color = "lightgray") +
  geom_line(data = refit.spatial, aes(x = x, y = y, group = RefitID), 
            color = "black", size = 1) +
  coord_fixed()

fig.profile+
  geom_point(data = spatial.join, aes(x = y, y = z), color = "lightgray") +
  geom_line(data = refit.spatial, aes(group=RefitID), colour="black", size = 1) +
  coord_fixed(ratio=2)



pplots %>%
  filter(Grade_1in == TRUE | Grade_.75in == TRUE) %>%
  group_by(Chert., Cortex) %>% 
  tally()



