---
title: "Business, Management and Financial Data Analytics – Assignment 1 (Q6, R)"
output:
  html_document: {toc: true, toc_float: true}
  word_document: default
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo=TRUE, warning=FALSE, message=FALSE,
                      fig.width=7, fig.height=4, dpi=120)
set.seed(123)
library(readxl); library(dplyr); library(tidyr)
library(ggplot2); library(naniar); library(mice); library(e1071)
DATA_FILE <- "Business_Management_Assignment 1.xlsx"
```

## (a) Load data
```{r}
raw <- read_excel(DATA_FILE)
names(raw) <- c("Customer","Age","Income","Expenditure","Loan")
df <- raw %>% mutate(across(c(Income,Expenditure,Loan), ~ .x/1000)) %>%
  as.data.frame()
rownames(df) <- df$Customer; df$Customer <- NULL
df
missing_table <- data.frame(
  Observed=colSums(!is.na(df)), Missing=colSums(is.na(df)),
  `Missing (%)`=round(colMeans(is.na(df))*100,2), check.names=FALSE)
missing_table
```

## (b) Pattern
```{r fig.height=4}
vis_miss(df) + labs(title="Missing-value map")
gg_miss_var(df, show_pct=TRUE) + labs(title="% missing by variable")
miss <- is.na(df)
miss %>% as.data.frame() %>% mutate(across(everything(),as.integer)) %>%
  group_by(across(everything())) %>%
  summarise(n=n(), .groups="drop")
```

## (c) Income stats
```{r}
inc <- df$Income
c(Mean=mean(inc,na.rm=TRUE), Median=median(inc,na.rm=TRUE),
  SD=sd(inc,na.rm=TRUE), Skewness=e1071::skewness(inc,na.rm=TRUE,type=2))
ggplot(data.frame(Income=inc),aes(x=Income)) +
  geom_histogram(bins=8,fill="steelblue",colour="white") +
  geom_vline(xintercept=mean(inc,na.rm=TRUE),linetype="dashed") +
  geom_vline(xintercept=median(inc,na.rm=TRUE),linetype="dotted")
```

## (d) Mean / median imputation
```{r}
df_imp <- df %>% mutate(
  Income_mean   = ifelse(is.na(Income), mean(Income,na.rm=TRUE),   Income),
  Income_median = ifelse(is.na(Income), median(Income,na.rm=TRUE), Income))
df_imp[,c("Income","Income_mean","Income_median")]
```

## (e) Compare histograms
```{r fig.height=7}
df_imp %>% select(Income,Income_mean,Income_median) %>%
  pivot_longer(everything(),names_to="Method",values_to="Value") %>%
  ggplot(aes(x=Value,fill=Method)) +
  geom_histogram(bins=8,colour="white",alpha=.85) +
  facet_wrap(~Method,ncol=1) + theme_minimal()
```

## (f) MICE multiple imputation
```{r}
imp <- mice(df, m=20, method="pmm", seed=123, printFlag=FALSE)
with(imp, mean(Income)) %>% pool() %>% summary()
completed <- complete(imp,action="long",include=TRUE)
completed %>% filter(.imp>0) %>% group_by(.id) %>%
  summarise(across(everything(),mean),.groups="drop") %>%
  filter(.id %in% c(5,12,19))
```