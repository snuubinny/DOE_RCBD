rm(list=ls())
library(readxl)
library(dplyr)
library(ggplot2)
library(gridExtra) 
install.packages("pwr")
library(pwr)

setwd("")

#ANOVA 
data<-read.csv("C:\\Users\\user\\OneDrive\\문서\\바탕 화면\\rcbd_analysis_data_20250525_050757.csv",fileEncoding = "UTF-8")
data

data$category<-as.factor(data$category)
data$framing_level<-as.factor(data$framing_level)



data$category <- as.factor(data$category)         
data$framing_level <- as.factor(data$framing_level) 


model <- aov(bert_multilingual_similarity ~ framing_level + category, data = data)
model


summary(model)

#Model 적합도 검증
data$residuals <- residuals(model)
data$fitted <- fitted(model)


pretty_theme <- theme_bw(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16, color = "#2c3e50"),
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(color = "#34495e"),
    panel.grid.major = element_line(color = "#ecf0f1"),
    panel.grid.minor = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "#bdc3c7"),
    strip.background = element_rect(fill = "#ecf0f1", color = NA)
  )

#정규성 검정 (Q-Q plot, histogram)
p_qq <- ggplot(data, aes(sample = residuals)) +
  stat_qq(color = "#85CBCC", size = 2) +
  stat_qq_line(color = "#A7D676", size = 1,) +
  ggtitle("Q-Q Plot of Residuals") +
  pretty_theme+xlab("Residual")+ylab("Residuals")
p_qq

p_hist <- ggplot(data, aes(x = residuals)) +
  geom_histogram(aes(y = ..density..), bins = 20, fill = "#85CBCC", color = "white", alpha = 0.85) +
  geom_density(color = "#A7D676", size = 1.2) +
  ggtitle("Histogram of Residuals") +
  xlab("Residuals") + ylab("Density") +
  pretty_theme
p_hist

#선형성,등분산성 검정
p_vs <- ggplot(data, aes(x = fitted, y = residuals)) +
  geom_point(color = "#85CBCC", size = 2.5, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "#A7D676", linetype = "solid", size = 1) +
  geom_hline(yintercept = 0, color = "#95a5a6", linetype = "dashed") +
  ggtitle("Fitted Values vs Residuals") +
  xlab("Fitted Values") + ylab("Residuals") +
  pretty_theme
p_vs

#trt-잔차 간 등분산성
p_t <- ggplot(data, aes(x = framing_level, y = residuals, color = framing_level)) +
  geom_point(position = position_nudge(x = 0), size = 2.5, alpha = 0.6) +
  scale_color_manual(values = c("자극적" = "#85CBCC", "정서적" = "#A7D676", "중립적" = "#FBC78D")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#95a5a6") +
  ggtitle("Residuals by Treatment") +
  xlab("Framing Level") + ylab("Residuals") +
  pretty_theme + theme(legend.position = "none")

p_t

#block-잔차 간 등분산성성
p_b <- ggplot(data, aes(x = category, y = residuals, color = category)) +
  geom_point(size = 2.5, alpha = 0.7) +
  scale_color_manual(values = c("논리적추론" = "#85CBCC", "인성" = "#A7D676", "창의성" = "#FBC78D")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#95a5a6") +
  ggtitle("Residuals by Block") +
  xlab("Category ") + ylab("Residuals") +
  pretty_theme + theme(legend.position = "none")

p_b


#TukeyHSD (귀무가설이 기각되었기 때문에 사후 분석 하깅)
TukeyHSD(model, "framing_level")

#Boxplot
ggplot(data, aes(x = framing_level, y = bert_multilingual_similarity, fill = framing_level)) +
  geom_boxplot() +
  scale_fill_manual(values = c("자극적" = "#85CBCC", "정서적" = "#A7D676", "중립적" = "#FBC78D"))+
  labs(title = "Framing Level에 따른 응답 일관성 비교",
       x = "Framing Level",
       y = "BERT Multilingual Similarity") +
  theme_minimal()


#effect size
alpha <- 0.01   
power_target <- 0.99 # 목표 검정력
k <- 3               #treatment
b <- 3               #block

es <- 0.1          # effect_size
#초기값
power <- 0
#각 셀의 초기값
#여기서 셀은 인성-중립적 이런거 ㅇㅇ
n <- 2
while (power < power_target) {
  # 자유도 계산
  df1 <- k - 1
  df2 <- (k * b) * n - k - b + 1
  
  # F 임계값
  f_crit <- qf(1 - 0.01, df1, df2)
  
  # F 비율로부터 power 계산
  # 비중심성 모수 람다 계산하는거(안배움)
  lambda <- f_sq * df2
  
  #여기서부터는 우리가 배운 것 처럼 target power를 만족할 때 까지 n을 늘려가면서~
  #실제 F분포에 따라 귀무가설을 기각할 수 있는지?
  power <- 1 - pf(f_crit, df1, df2, lambda)
  
  cat(sprintf("n = %d → power = %.4f\n", n, power))
  
  
  if (power >= power_target) break
  
  n <- n + 1
}
#여기서 n은 각 셀에 필요한 반복수
#전체 반복수 N=3x3x32=288

#우리 데이터 size는 ~?
cat(sprintf("우리 데이터 전체 샘플 수: N = %d\n", nrow(data)))
