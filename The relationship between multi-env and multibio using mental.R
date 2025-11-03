##### metal 

library(vegan)

# 
df <- read.csv("otu.csv", row.names = 1, header = T)
df <- data.frame(t(df))
## 
dist.abund <- vegdist(df, method = "bray")

env <- read.csv("环境因子.csv", row.names = 1, header = T)

TN <- data.frame(env$TN)
dist.TN <- dist(TN, method = "euclidean")

env.focus <- df[, 2:5]
scale.env <- scale(env.focus, center = TRUE, scale = TRUE)
dist.env <- dist(scale.env, method = "euclidean")

##  Mantel tests，详情 ?mantel，
# 物种丰度和TN的相关性，以 spearman 相关系数为例，9999 次置换检验显著性（Mantel tests 基于随机置换的方法获取 p 值）
abund_temp <- mantel(dist.abund, dist.TN, method = "spearman", permutations = 9999, na.rm = TRUE)
abund_temp

# 物种丰度和 4 种环境组合的相关性，以 spearman 相关系数为例，9999 次置换检验显著性
abund_env <- mantel(dist.abund, dist.env, method = "spearman", permutations = 9999, na.rm = TRUE)
abund_env

library(ggplot2)

aa <- as.vector(dist.abund)
tt <- as.vector(dist.TN)

mat <- data.frame(aa, tt)

mm <- ggplot(mat, aes(y = aa, x = tt)) +
  geom_point(size = 4, alpha = 0.75, colour = "blue", shape = 21) +
  geom_smooth(method = "lm", colour = "red", alpha = 0.2) +
  labs(x = "Difference in TN", y = "Bray-Curtis Dissimilarity") +
  annotate("text", label = paste("P = 0.968"), x = 1, y = 0.4, size = 6, colour = "black") +
  theme(
    axis.text.x = element_text(face = "bold", colour = "black", size = 12),
    axis.text.y = element_text(face = "bold", size = 11, colour = "black"),
    axis.title = element_text(face = "bold", size = 14, colour = "black"),
    panel.background = element_blank(),
    panel.border = element_rect(fill = NA, colour = "black")
  )
mm