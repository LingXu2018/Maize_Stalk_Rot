### 01_Figure1.R ----
##

## Imports ----
rm(list = ls())
library(tidyverse)
library(ggplot2)
library(ggpubr)
library(dplyr)


##Figure1B
# disease index of maize stalk rot
df<-read.csv("data/A5302_83B28_field_phenotype.csv")
df$Treatment <- factor(df$Treatment,levels = c("Mock", "Pathogen" ))
head(df, 3)
df.summary2 <- df %>%
  group_by(Treatment, Genotype) %>%
  summarise(
    sd = sd(Disease_Index),
    Disease_Index = mean(Disease_Index)
  )
df.summary2
p<-ggplot(df, aes(Treatment, Disease_Index,color =Genotype)) +
  geom_jitter(alpha=0.2,size = 4) +
  geom_pointrange(aes(ymin = Disease_Index-sd, ymax = Disease_Index+sd,color =Genotype),data = df.summary2,size=2,position = position_dodge(0.3))+
  scale_color_manual(values = c("#ea5456","#1b9cc3"))+
  stat_compare_means(aes(group = Genotype), label = "p.signif",method = "anova",label.y = c(),size=8)+
  labs(y = "Disease Index")+
  theme_classic()+theme(legend.position = "right")
p
ggsave("output/Figure1B-A5302_83B28_disease_index.pdf",p,width =5, height=4.5)

## Figure1C
# fg content
df<-read.csv("data/field-fg content.csv")
df$Treatment <- factor(df$Treatment,levels = c("Mock", "Pathogen" ))

df.summary2 <- df %>%
  group_by(Treatment, Genotype) %>%
  summarise(
    sd = sd(Fg_relative_gene_expression),
    Fg_relative_gene_expression = mean(Fg_relative_gene_expression)
  )
df.summary2
p<-ggplot(df, aes(Treatment, Fg_relative_gene_expression, color =Genotype)) +
  geom_jitter(alpha=0.2,size = 4) +
  geom_pointrange(aes(ymin = Fg_relative_gene_expression-sd, ymax = Fg_relative_gene_expression+sd,color =Genotype),data = df.summary2,size=2,position = position_dodge(0.3))+
  scale_color_manual(values = c("#ea5456","#1b9cc3"))+
  stat_compare_means(aes(group = Genotype), label = "p.signif",method = "anova",label.y = c(),size=8)+
  labs(y = "Fg content")+
  theme_classic()+theme(legend.position = "right")+
  ylim(0,1.5)
p
ggsave("output/Figure1C-fg content.pdf",p,width =5, height=4.5)

## microbiome confer maize resistance

#data
df <- read.csv('data/shoot-disease-index.csv')
df[, 7:8] <- sapply(df[, 7:8], as.numeric)
df$Treatment_soil <- factor(df$Treatment_soil,levels = c("Mock_Natural soil", "Mock_Sterilized soil","Pathogen_Natural soil","Pathogen_Sterilized soil"))
df$Genotype <- factor(df$Genotype,levels = c("R", "S" ))

## Figure1E
# Disease index 
df.summary3 <- df %>%
  group_by(Treatment_soil,Genotype) %>%
  summarise(
    sd = sd(Diseaseindex),
    Diseaseindex= mean(Diseaseindex)
  )
df.summary3
p<-ggplot(df, aes(Treatment_soil, Diseaseindex,color =Genotype)) +
  geom_jitter(alpha=0.2,size = 4) +
  geom_pointrange(aes(ymin = Diseaseindex-sd, ymax = Diseaseindex+sd,color =Genotype),data = df.summary3,size=2.5,position = position_dodge(0.3))+
  scale_color_manual(values = c("#ea5456","#1b9cc3"))+
  stat_compare_means(aes(group = Genotype), label = "p.signif",method = "anova",label.y = c(),size=8)+
  labs(y = "Disease index")+
  theme_classic()+theme(legend.position = "right")
p
ggsave("output/Figure1E-Disease index-anova.pdf",p,width =8,height=4.5)

## Figure1F
# Height
df.summary4 <- df %>%
  group_by(Treatment_soil,Genotype) %>%
  summarise(
    sd = sd(Height),
    Height= mean(Height)
  )
df.summary4
p<-ggplot(df, aes(Treatment_soil, Height,color =Genotype)) +
  geom_jitter(alpha=0.2,size = 4) +
  geom_pointrange(aes(ymin = Height-sd, ymax = Height+sd,color =Genotype),data = df.summary4,size=2.5,position = position_dodge(0.3))+
  scale_color_manual(values = c("#ea5456","#1b9cc3"))+
  stat_compare_means(aes(group = Genotype), label = "p.signif",method = "anova",label.y = c(),size=8)+
  labs(y = "Height (cm)")+
  theme_classic()+theme(legend.position = "right")
p
ggsave("output/Figure1F-height-anova.pdf",p,width =8,height=4.5)







