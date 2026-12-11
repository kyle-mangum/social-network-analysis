install.packages("igraph")
library(igraph)

facebook_network <- graph_from_data_frame(
  facebook_edges,
  directed = FALSE
)



list.files("twitter", pattern = "\\.edges$")
list.files("gplus", pattern = "\\.edges$")
length(list.files("twitter", pattern = "\\.edges$"))
length(list.files("gplus", pattern = "\\.edges$"))

length(list.files("facebook", pattern = "\\.circles$"))
length(list.files("twitter", pattern = "\\.circles$"))
length(list.files("gplus", pattern = "\\.circles$"))


twitter_circles <- readLines("twitter/100318079.circles")

head(twitter_circles)

gplus_circles <- readLines("gplus/100129275726588145876.circles")

head(gplus_circles)


length(facebook_circles)
length(twitter_circles)
length(gplus_circles)

facebook_circle_files <- list.files("facebook", pattern = "\\.circles$", full.names = TRUE)
twitter_circle_files <- list.files("twitter", pattern = "\\.circles$", full.names = TRUE)
gplus_circle_files <- list.files("gplus", pattern = "\\.circles$", full.names = TRUE)

facebook_circle_counts <- sapply(facebook_circle_files, function(file) length(readLines(file)))
twitter_circle_counts <- sapply(twitter_circle_files, function(file) length(readLines(file)))
gplus_circle_counts <- sapply(gplus_circle_files, function(file) length(readLines(file)))

summary(facebook_circle_counts)
summary(twitter_circle_counts)
summary(gplus_circle_counts)


facebook_node_counts <- sapply(facebook_files, function(file) {
  edges <- read.table(file)
  length(unique(c(edges[[1]], edges[[2]])))
})

twitter_files <- list.files("twitter", pattern = "\\.edges$", full.names = TRUE)
gplus_files <- list.files("gplus", pattern = "\\.edges$", full.names = TRUE)

twitter_node_counts <- sapply(twitter_files, function(file) {
  edges <- read.table(file)
  length(unique(c(edges[[1]], edges[[2]])))
})

gplus_node_counts <- sapply(gplus_files, function(file) {
  edges <- read.table(file)
  length(unique(c(edges[[1]], edges[[2]])))
})


summary(facebook_node_counts)
summary(twitter_node_counts)
summary(gplus_node_counts)

gplus_file_sizes <- file.info(gplus_files)$size

sum(gplus_file_sizes == 0)
gplus_files[gplus_file_sizes == 0]


gplus_node_counts <- sapply(gplus_files[gplus_file_sizes > 0], function(file) {
  edges <- read.table(file)
  length(unique(c(edges[[1]], edges[[2]])))
})

summary(gplus_node_counts)


node_counts <- data.frame(
  Platform = c(
    rep("Facebook", length(facebook_node_counts)),
    rep("Twitter", length(twitter_node_counts)),
    rep("Google+", length(gplus_node_counts))
  ),
  Nodes = c(
    facebook_node_counts,
    twitter_node_counts,
    gplus_node_counts
  )
)

boxplot(
  Nodes ~ Platform,
  data = node_counts,
  main = "Ego Network Size by Platform",
  xlab = "Platform",
  ylab = "Number of Nodes",
  col = c("steelblue", "tomato", "gold")
)

summary(facebook_node_counts)
summary(twitter_node_counts)
summary(gplus_node_counts)


platform_means <- c(
  Facebook = mean(facebook_node_counts),
  Twitter = mean(twitter_node_counts),
  GooglePlus = mean(gplus_node_counts)
)

barplot(
  platform_means,
  main = "Average Ego Network Size by Platform",
  xlab = "Platform",
  ylab = "Average Number of Nodes",
  col = c("steelblue", "tomato", "gold")
)


platform_sd <- c(
  Facebook = sd(facebook_node_counts),
  Twitter = sd(twitter_node_counts),
  GooglePlus = sd(gplus_node_counts)
)

platform_sd

platform_cv <- platform_sd / platform_means

platform_cv


par(mfrow = c(1, 3))

plot(
  density(facebook_node_counts),
  main = "Facebook",
  xlab = "Number of Nodes",
  col = "steelblue",
  lwd = 2
)

plot(
  density(twitter_node_counts),
  main = "Twitter",
  xlab = "Number of Nodes",
  col = "tomato",
  lwd = 2
)

plot(
  density(gplus_node_counts),
  main = "Google+",
  xlab = "Number of Nodes",
  col = "gold",
  lwd = 2
)

par(mfrow = c(1, 1))

dev.off()

plot(
  density(facebook_node_counts),
  main = "Facebook Ego Network Sizes",
  xlab = "Number of Nodes",
  col = "steelblue",
  lwd = 2
)

plot(
  density(twitter_node_counts),
  main = "Twitter Ego Network Sizes",
  xlab = "Number of Nodes",
  col = "tomato",
  lwd = 2
)

plot(
  density(gplus_node_counts),
  main = "Google+ Ego Network Sizes",
  xlab = "Number of Nodes",
  col = "gold",
  lwd = 2
)


install.packages("moments")
library(moments)

platform_skewness <- c(
  Facebook = skewness(facebook_node_counts),
  Twitter = skewness(twitter_node_counts),
  GooglePlus = skewness(gplus_node_counts)
)

platform_skewness


kruskal.test(
  list(
    facebook_node_counts,
    twitter_node_counts,
    gplus_node_counts
  )
)

install.packages("PMCMRplus")
library(PMCMRplus)

kwAllPairsDunnTest(
  Nodes ~ Platform,
  data = node_counts,
  p.adjust.method = "bonferroni"
)


table(node_counts$Platform)

str(node_counts)

node_counts$Platform <- as.factor(node_counts$Platform)
kwAllPairsDunnTest(
  Nodes ~ Platform,
  data = node_counts,
  p.adjust.method = "bonferroni"
)

ls()

class(facebook_circles)
class(twitter_circles)
class(gplus_circles)
length(facebook_circles)
length(twitter_circles)
length(gplus_circles)


class(facebook_network)
print(facebook_network)


vcount(facebook_network)
ecount(facebook_network)
edge_density(facebook_network)


head(facebook_files)

head(read.table(facebook_files[1]))


facebook_densities <- sapply(facebook_files, function(file) {
  edges <- read.table(file)
  network <- graph_from_data_frame(edges, directed = FALSE)
  edge_density(network)
})


summary(facebook_densities)

head(twitter_files)

twitter_densities <- sapply(twitter_files, function(file) {
  edges <- read.table(file)
  network <- graph_from_data_frame(edges, directed = FALSE)
  edge_density(network)
})

summary(twitter_densities)

twitter_files[which.max(twitter_densities)]

max(twitter_densities)

problem_edges <- read.table("twitter/734493.edges")

nrow(problem_edges)
sum(problem_edges$V1 == problem_edges$V2)
sum(duplicated(problem_edges))


length(unique(apply(problem_edges, 1, function(x) {
  paste(sort(x), collapse = "_")
})))

twitter_densities <- sapply(twitter_files, function(file) {
  edges <- read.table(file)
  
  edges <- as.data.frame(t(apply(edges, 1, sort)))
  edges <- unique(edges)
  
  network <- graph_from_data_frame(edges, directed = FALSE)
  edge_density(network)
})

summary(twitter_densities)

head(gplus_files)

gplus_densities <- sapply(gplus_files, function(file) {
  edges <- read.table(file)
  
  edges <- as.data.frame(t(apply(edges, 1, sort)))
  edges <- unique(edges)
  
  network <- graph_from_data_frame(edges, directed = FALSE)
  edge_density(network)
})


summary(gplus_densities)

gplus_densities <- sapply(gplus_files, function(file) {
  edges <- read.table(file)
  network <- graph_from_data_frame(edges, directed = FALSE)
  network <- simplify(network)
  edge_density(network)
})

summary(gplus_densities)

gplus_files[file.info(gplus_files)$size == 0]


gplus_files_valid <- gplus_files[file.info(gplus_files)$size > 0]

gplus_densities <- sapply(gplus_files_valid, function(file) {
  edges <- read.table(file)
  network <- graph_from_data_frame(edges, directed = FALSE)
  network <- simplify(network)
  edge_density(network)
})
summary(gplus_densities)

facebook_densities <- sapply(facebook_files, function(file) {
  edges <- read.table(file)
  network <- graph_from_data_frame(edges, directed = FALSE)
  network <- simplify(network)
  edge_density(network)
})

summary(facebook_densities)


density_data <- data.frame(
  Platform = c(
    rep("Facebook", length(facebook_densities)),
    rep("Twitter", length(twitter_densities)),
    rep("Google+", length(gplus_densities))
  ),
  Density = c(
    facebook_densities,
    twitter_densities,
    gplus_densities
  )
)


boxplot(
  Density ~ Platform,
  data = density_data,
  main = "Ego Network Density by Platform",
  xlab = "Platform",
  ylab = "Network Density",
  col = c("steelblue", "tomato", "gold")
)






test_file <- facebook_files[1]

edges <- read.table(test_file)
ego_id <- sub("\\.edges$", "", basename(test_file))

alters <- unique(c(
  as.character(edges[[1]]),
  as.character(edges[[2]])
))

ego_edges <- data.frame(
  from = ego_id,
  to = alters
)

all_edges <- rbind(
  data.frame(
    from = as.character(edges[[1]]),
    to = as.character(edges[[2]])
  ),
  ego_edges
)

network_test <- graph_from_data_frame(
  all_edges,
  directed = FALSE
)

network_test <- simplify(network_test)

vcount(network_test)
ecount(network_test)
edge_density(network_test)


degree(network_test, v = ego_id)



calculate_density <- function(file) {
  edges <- read.table(file)
  
  ego_id <- sub("\\.edges$", "", basename(file))
  
  alters <- unique(c(
    as.character(edges[[1]]),
    as.character(edges[[2]])
  ))
  
  ego_edges <- data.frame(
    from = ego_id,
    to = alters
  )
  
  all_edges <- rbind(
    data.frame(
      from = as.character(edges[[1]]),
      to = as.character(edges[[2]])
    ),
    ego_edges
  )
  
  network <- graph_from_data_frame(
    all_edges,
    directed = FALSE
  )
  
  network <- simplify(network)
  
  edge_density(network)
}



facebook_densities <- sapply(
  facebook_files,
  calculate_density
)
summary(facebook_densities)

twitter_densities <- sapply(
  twitter_files,
  calculate_density
)


summary(twitter_densities)

gplus_densities <- sapply(
  gplus_files_valid,
  calculate_density
)

summary(gplus_densities)


density_data <- data.frame(
  Platform = c(
    rep("Facebook", length(facebook_densities)),
    rep("Twitter", length(twitter_densities)),
    rep("Google+", length(gplus_densities))
  ),
  Density = c(
    facebook_densities,
    twitter_densities,
    gplus_densities
  )
)

head(density_data)

boxplot(
  Density ~ Platform,
  data = density_data,
  main = "Ego Network Density Across Social Platforms",
  xlab = "Social Platform",
  ylab = "Network Density",
  col = c("tomato", "steelblue", "goldenrod")
)


kruskal.test(Density ~ Platform, data = density_data)

library(PMCMRplus)

kwAllPairsDunnTest(
  Density ~ Platform,
  data = density_data,
  p.adjust.method = "bonferroni"
)


density_data$Platform <- as.factor(density_data$Platform)

kwAllPairsDunnTest(
  Density ~ Platform,
  data = density_data,
  p.adjust.method = "bonferroni"
)

summary(facebook_node_counts)

facebook_node_counts[1]

facebook_node_counts_corrected <- facebook_node_counts + 1


summary(facebook_node_counts_corrected)

twitter_node_counts[1]


twitter_node_counts_corrected <- twitter_node_counts + 1



summary(twitter_node_counts_corrected)


gplus_node_counts[1]

edges <- read.table(gplus_files_valid[1])

length(unique(c(edges[[1]], edges[[2]])))

gplus_node_counts_corrected <- gplus_node_counts + 1

summary(gplus_node_counts_corrected)


network_data <- data.frame(
  Platform = c(
    rep("Facebook", length(facebook_densities)),
    rep("Twitter", length(twitter_densities)),
    rep("Google+", length(gplus_densities))
  ),
  Nodes = c(
    facebook_node_counts_corrected,
    twitter_node_counts_corrected,
    gplus_node_counts_corrected
  ),
  Density = c(
    facebook_densities,
    twitter_densities,
    gplus_densities
  )
)
head(network_data)


plot(
  Density ~ Nodes,
  data = network_data,
  main = "Network Size vs. Density",
  xlab = "Network Size (Nodes)",
  ylab = "Network Density",
  col = as.factor(network_data$Platform),
  pch = 19
)

legend(
  "topright",
  legend = levels(as.factor(network_data$Platform)),
  col = 1:3,
  pch = 19
)



cor(
  network_data$Nodes[network_data$Platform == "Facebook"],
  network_data$Density[network_data$Platform == "Facebook"],
  method = "spearman"
)


cor(
  network_data$Nodes[network_data$Platform == "Twitter"],
  network_data$Density[network_data$Platform == "Twitter"],
  method = "spearman"
)


cor(
  network_data$Nodes[network_data$Platform == "Google+"],
  network_data$Density[network_data$Platform == "Google+"],
  method = "spearman"
)


cor.test(
  network_data$Nodes[network_data$Platform == "Facebook"],
  network_data$Density[network_data$Platform == "Facebook"],
  method = "spearman",
  exact = FALSE
)

cor.test(
  network_data$Nodes[network_data$Platform == "Twitter"],
  network_data$Density[network_data$Platform == "Twitter"],
  method = "spearman",
  exact = FALSE
)


cor.test(
  network_data$Nodes[network_data$Platform == "Google+"],
  network_data$Density[network_data$Platform == "Google+"],
  method = "spearman",
  exact = FALSE
)


platform_summary <- data.frame(
  Platform = c("Facebook", "Twitter", "Google+"),
  Mean_Nodes = c(
    mean(facebook_node_counts_corrected),
    mean(twitter_node_counts_corrected),
    mean(gplus_node_counts_corrected)
  ),
  Mean_Density = c(
    mean(facebook_densities),
    mean(twitter_densities),
    mean(gplus_densities)
  ),
  Spearman_Rho = c(
    -0.7939394,
    -0.4786753,
    -0.6318244
  )
)

platform_summary


platform_summary$Network_Count <- c(
  length(facebook_densities),
  length(twitter_densities),
  length(gplus_densities)
)

platform_summary

median(facebook_node_counts_corrected)


facebook_median_index <- which.min(
  abs(facebook_node_counts_corrected - 279.5)
)

facebook_files[facebook_median_index]


edges <- read.table(facebook_files[facebook_median_index])

ego_id <- sub(
  "\\.edges$",
  "",
  basename(facebook_files[facebook_median_index])
)

alters <- unique(c(
  as.character(edges[[1]]),
  as.character(edges[[2]])
))

ego_edges <- data.frame(
  from = ego_id,
  to = alters
)

all_edges <- rbind(
  data.frame(
    from = as.character(edges[[1]]),
    to = as.character(edges[[2]])
  ),
  ego_edges
)

facebook_graph <- graph_from_data_frame(
  all_edges,
  directed = FALSE
)

facebook_graph <- simplify(facebook_graph)

vcount(facebook_graph)
ecount(facebook_graph)











set.seed(123)

facebook_layout <- layout_with_fr(facebook_graph)

ego_node <- V(facebook_graph)$name == ego_id

plot(
  facebook_graph,
  layout = facebook_layout,
  vertex.size = ifelse(ego_node, 9, 3),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.4,
  main = "Facebook Ego Network (Representative Network)"
)



png(
  "facebook_network.png",
  width = 1800,
  height = 1800,
  res = 200
)

plot(
  facebook_graph,
  layout = facebook_layout,
  vertex.size = ifelse(ego_node, 9, 3),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.4,
  main = "Facebook Ego Network (Representative Network)"
)

dev.off()



twitter_median_index <- which.min(
  abs(twitter_node_counts_corrected - 134)
)

twitter_files[twitter_median_index]








edges <- read.table(twitter_files[twitter_median_index])

ego_id <- sub(
  "\\.edges$",
  "",
  basename(twitter_files[twitter_median_index])
)

alters <- unique(c(
  as.character(edges[[1]]),
  as.character(edges[[2]])
))

ego_edges <- data.frame(
  from = ego_id,
  to = alters
)

all_edges <- rbind(
  data.frame(
    from = as.character(edges[[1]]),
    to = as.character(edges[[2]])
  ),
  ego_edges
)

twitter_graph <- graph_from_data_frame(
  all_edges,
  directed = FALSE
)

twitter_graph <- simplify(twitter_graph)




vcount(twitter_graph)
ecount(twitter_graph)



set.seed(123)

twitter_layout <- layout_with_fr(twitter_graph)

ego_node <- V(twitter_graph)$name == ego_id

plot(
  twitter_graph,
  layout = twitter_layout,
  vertex.size = ifelse(ego_node, 9, 3),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.4,
  main = "Twitter Ego Network (Representative Network)"
)



png(
  "twitter_network.png",
  width = 1800,
  height = 1800,
  res = 200
)

plot(
  twitter_graph,
  layout = twitter_layout,
  vertex.size = ifelse(ego_node, 9, 3),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.4,
  main = "Twitter Ego Network (Representative Network)"
)

dev.off()




gplus_median_index <- which.min(
  abs(gplus_node_counts_corrected - 1375)
)

gplus_files_valid[gplus_median_index]







edges <- read.table(gplus_files_valid[gplus_median_index])

ego_id <- sub(
  "\\.edges$",
  "",
  basename(gplus_files_valid[gplus_median_index])
)

alters <- unique(c(
  as.character(edges[[1]]),
  as.character(edges[[2]])
))

ego_edges <- data.frame(
  from = ego_id,
  to = alters
)

all_edges <- rbind(
  data.frame(
    from = as.character(edges[[1]]),
    to = as.character(edges[[2]])
  ),
  ego_edges
)

gplus_graph <- graph_from_data_frame(
  all_edges,
  directed = FALSE
)

gplus_graph <- simplify(gplus_graph)



vcount(gplus_graph)
ecount(gplus_graph)




set.seed(123)

gplus_layout <- layout_with_drl(gplus_graph)

ego_node <- V(gplus_graph)$name == ego_id

plot(
  gplus_graph,
  layout = gplus_layout,
  vertex.size = ifelse(ego_node, 7, 1.5),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.15,
  main = "Google+ Ego Network (Representative Network)"
)



png(
  "gplus_network.png",
  width = 1800,
  height = 1800,
  res = 200
)

plot(
  gplus_graph,
  layout = gplus_layout,
  vertex.size = ifelse(ego_node, 7, 1.5),
  vertex.color = ifelse(ego_node, "tomato", "steelblue"),
  vertex.label = NA,
  edge.color = "gray80",
  edge.width = 0.15,
  main = "Google+ Ego Network (Representative Network)"
)

dev.off()


list.files(pattern = "_network\\.png$")



cor.test(
  network_data$Nodes[network_data$Platform == "Facebook"],
  network_data$Density[network_data$Platform == "Facebook"],
  method = "spearman",
  exact = FALSE
)

cor.test(
  network_data$Nodes[network_data$Platform == "Twitter"],
  network_data$Density[network_data$Platform == "Twitter"],
  method = "spearman",
  exact = FALSE
)

cor.test(
  network_data$Nodes[network_data$Platform == "Google+"],
  network_data$Density[network_data$Platform == "Google+"],
  method = "spearman",
  exact = FALSE
)
