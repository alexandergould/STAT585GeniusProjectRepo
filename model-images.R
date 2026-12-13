library(igraph)
dir.create("figures", showWarnings = FALSE)
load("graphs.Rdata")   # should provide g
c(vcount(g), ecount(g), sum(degree(g) == 0))  # expect 3319, 17231, 0

set.seed(585)
im <- cluster_infomap(g, nb.trials = 10)

library(igraph)

# genre colors: top 5 tags + Other
top_tags <- names(sort(table(V(g)$tag), decreasing = TRUE))[1:5]
pal <- setNames(c("#1b9e77","#d95f02","#7570b3","#e7298a","#66a61e","#999999"),
                c(top_tags, "Other"))
V(g)$tag_f <- ifelse(V(g)$tag %in% top_tags, V(g)$tag, "Other")

plot_sub <- function(h, layout_fun = layout_with_fr, label_n = 3, main = "") {
  ep   <- ends(h, E(h), names = FALSE)
  same <- V(h)$tag[ep[, 1]] == V(h)$tag[ep[, 2]]
  indeg <- degree(h, mode = "in")
  lab <- ifelse(rank(-indeg, ties.method = "first") <= label_n, V(h)$name, NA)
  set.seed(585)
  plot(h, layout = layout_fun(h),
       vertex.color = pal[V(h)$tag_f], vertex.frame.color = NA,
       vertex.size = 3 + 2 * sqrt(indeg),
       vertex.label = lab, vertex.label.cex = 0.9,
       vertex.label.color = "black", vertex.label.dist = 0.6,
       edge.arrow.size = 0.3,
       edge.color = ifelse(same, adjustcolor("black", 0.6),
                           adjustcolor("grey70", 0.3)),
       main = main)
  legend("bottomleft", legend = names(pal), pt.bg = pal, pch = 21,
         bty = "n", cex = 0.8, title = "Dominant genre")
}

# 1. hub ego network
pal2 <- setNames(c("#a6bddb","#e6550d","#756bb1","#e7298a","#31a354","#d9d9d9"),
                 c(top_tags, "Other"))

hub <- which.max(degree(g, mode = "in"))
h   <- induced_subgraph(g, c(hub, neighbors(g, hub, mode = "all")))
hub_h  <- which(V(h)$name == V(g)$name[hub])
others <- setdiff(seq_len(vcount(h)), hub_h)

# neighbors on a circle, grouped by genre; hub in the center
ord <- others[order(factor(V(h)$tag_f[others], levels = names(pal2)))]
ang <- seq(0, 2*pi, length.out = length(ord) + 1)[-(length(ord) + 1)]
lay <- matrix(0, vcount(h), 2)
lay[ord, ] <- cbind(cos(ang), sin(ang))

# drop the hub's edges; dark = same original tag, light = different tag
h    <- delete_edges(h, incident(h, hub_h, mode = "all"))
ep   <- ends(h, E(h), names = FALSE)
same <- V(h)$tag[ep[, 1]] == V(h)$tag[ep[, 2]]
ecol <- ifelse(same, adjustcolor("black", 0.25), adjustcolor("grey70", 0.12))

# legend: only genres that appear in this figure
present <- names(pal2) %in% V(h)$tag_f[others]

png("figures/fig_ego.png", width = 2400, height = 2400, res = 300)
plot(h, layout = lay,
     vertex.color = pal2[V(h)$tag_f], vertex.frame.color = NA,
     vertex.size = ifelse(seq_len(vcount(h)) == hub_h, 12, 3),
     vertex.label = ifelse(seq_len(vcount(h)) == hub_h, V(h)$name, NA),
     vertex.label.dist = 1.2, vertex.label.color = "black",
     vertex.label.cex = 1.6, vertex.label.font = 2,
     vertex.label.family = "sans",
     edge.color = ecol, edge.width = 0.4, edge.arrow.mode = 0,
     edge.curved = 0.25,
     main = "Hub's neighbors grouped by genre")
legend("bottomleft", legend = names(pal2)[present], pt.bg = pal2[present],
       pch = 21, bty = "n", cex = 1.1, title = "Dominant genre",
       inset = c(-0.03, 0), xpd = TRUE)
dev.off()

# numbers for the slide caption
round(prop.table(table(V(h)$tag_f[others])), 3)    # genre mix of the hub's neighbors
round(prop.table(table(V(g)$tag_f)), 3)            # genre mix of the whole network
round(mean(same), 3)                               # share of neighbor ties that are same-tag




library(ggplot2); library(dplyr)

V(g)$comm <- igraph::membership(im)
top_ids <- names(sort(table(V(g)$comm), decreasing = TRUE))[1:4]

df <- data.frame(group = as.character(V(g)$comm), genre = V(g)$tag_f) %>%
  filter(group %in% top_ids) %>%
  mutate(group = paste0("Community ", match(group, top_ids)))

all_df <- data.frame(group = "Whole network", genre = V(g)$tag_f)

plot_df <- bind_rows(all_df, df) %>%
  count(group, genre) %>%
  group_by(group) %>% mutate(share = n / sum(n)) %>% ungroup()

plot_df$group <- factor(plot_df$group,
                        levels = c("Whole network", paste0("Community ", 1:4)))
plot_df$genre <- factor(plot_df$genre, levels = names(pal2))

p <- ggplot(plot_df, aes(group, share, fill = genre)) +
  geom_col(width = 0.7, color = "white") +
  scale_fill_manual(values = pal2, name = "Dominant genre") +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Share of users",
       title = "Genre mix of the largest Infomap communities") +
  theme_minimal(base_size = 16) +
  theme(panel.grid.major.x = element_blank())

ggsave("figures/fig_comm.png", p, width = 9, height = 6, dpi = 300)

# sizes for the caption
table(V(g)$comm)[top_ids]


# 3. largest communities: network panels + same-genre comparison
plot_panel <- function(h, main) {
  indeg <- degree(h, mode = "in")
  ep    <- ends(h, E(h), names = FALSE)
  same  <- V(h)$tag[ep[, 1]] == V(h)$tag[ep[, 2]]
  ecol  <- ifelse(same, adjustcolor("black", 0.35), adjustcolor("grey80", 0.15))
  set.seed(585)
  plot(h, layout = layout_with_fr(h),
       vertex.color = pal[V(h)$tag_f], vertex.frame.color = NA,
       vertex.size = 2 + 1.2 * sqrt(indeg), vertex.label = NA,
       edge.arrow.mode = 0, edge.width = 0.5, edge.color = ecol,
       main = main, cex.main = 1.3)
}


png("figures/fig_subgraphs.png", width = 3000, height = 3200, res = 300)
layout(matrix(c(1, 2, 3, 4, 5, 5), nrow = 3, byrow = TRUE),
       heights = c(1, 1, 0.12))
par(mar = c(0, 0, 2.5, 0))
for (i in 1:4) {
  sub    <- induced_subgraph(g, which(V(g)$comm == top_ids[i]))
  n_full <- vcount(sub)
  keep   <- order(degree(sub, mode = "in"), decreasing = TRUE)[1:min(100, n_full)]
  plot_panel(induced_subgraph(sub, keep),
             paste0("Community ", i, " (n = ", n_full, "; top 100 shown)"))
}
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = names(pal), pt.bg = pal, pch = 21, pt.cex = 2,
       horiz = TRUE, bty = "n", cex = 1.4, title = "Dominant genre")
dev.off()

# same-genre tie share vs. shuffled genre labels
same_share <- function(sub, tags) {
  ep <- ends(sub, E(sub), names = FALSE)
  mean(tags[ep[, 1]] == tags[ep[, 2]])
}

set.seed(585)
res <- do.call(rbind, lapply(1:4, function(i) {
  sub  <- induced_subgraph(g, which(V(g)$comm == top_ids[i]))
  tags <- V(sub)$tag
  obs  <- same_share(sub, tags)
  null <- replicate(500, same_share(sub, sample(tags)))
  data.frame(Community = paste("Community", i),
             Users = vcount(sub),
             Ties = ecount(sub),
             `Observed same-genre share` = round(obs, 3),
             `Shuffled (chance)` = round(mean(null), 3),
             Ratio = round(obs / mean(null), 2),
             check.names = FALSE)
}))
res
write.csv(res, "figures/tab_community_same_genre.csv", row.names = FALSE)

head(V(g)$tag)

