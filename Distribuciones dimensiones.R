# Libraries
library(ggplot2)
library(hrbrthemes)
library(dplyr)
library(tidyr)
library(viridis)


load("~/Self_Regulated_Proj/results2.RData")

datos1 <- datos1[, c("RegulacionExterna", "RegulacionIntroyectada", 
                    "RegulacionIdentificada", "RegulacionIntrinseca", "Self_Regulation" )]


data <- datos1 %>%
  gather(key="text", value="value") %>%
  mutate(text = gsub("\\.", " ",text)) %>%
  mutate(value = round(as.numeric(value),0))

# A dataframe for annotations
annot <- data.frame(
  text = c("RegulacionExterna", "RegulacionIntroyectada", "RegulacionIdentificada", "RegulacionIntrinseca"),
  x = c(15.74, 16.26, 12.43, 10.47),
  y = c(4.11, 4.83, 2.13, 2.32)
)

# Plot
data %>%
  filter(text %in% c("RegulacionExterna", "RegulacionIntroyectada", "RegulacionIdentificada", "RegulacionIntrinseca")) %>%
  ggplot( aes(x=value, color=text, fill=text)) +
  geom_density(alpha=0.6) +
  scale_fill_viridis(discrete=TRUE) +
  scale_color_viridis(discrete=TRUE) +
  geom_text( data=annot, aes(x=x, y=y, label=text, color=text), hjust=0, size=4.5) +
  theme_ipsum() +
  theme(
    legend.position="none"
  ) +
  ylab("") +
  xlab("Assigned Probability (%)")
