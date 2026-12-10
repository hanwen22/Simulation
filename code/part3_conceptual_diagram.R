
# Part 3: Conceptual diagram

pdf("results/part3_conceptual_diagram.pdf",
    width = 12, height = 7)

par(mar = c(0, 0, 0, 0))
plot.new()
plot.window(xlim = c(0, 12), ylim = c(0, 7))

# Title
text(6, 6.65,
     "Conceptual framework of the spatial habitat-loss model",
     cex = 1.35, font = 2)

# Helper function for boxes
draw_box <- function(x, y, w, h, title, detail) {
  rect(x, y, x+w, y+h,
       col = "grey95", border = "grey30", lwd = 1.5)
  text(x+w/2, y+h*0.68, title,
       font = 2, cex = 1.05)
  text(x+w/2, y+h*0.35, detail,
       cex = 0.78)
}

# Initial community
draw_box(0.5, 4.6, 2.4, 1.1,
         "Initial community",
         "20 x 20 grid; 20 species")

# Habitat loss
draw_box(3.5, 4.6, 2.4, 1.1,
         "Habitat loss",
         "75%, 50%, 25% retained")

# Local dynamics
draw_box(6.5, 4.6, 2.4, 1.1,
         "Local dynamics",
         "Mortality and recruitment")

# Outcomes
draw_box(9.5, 4.6, 2.0, 1.1,
         "Responses",
         "Richness and extinction")

# Arrows
arrows(2.9, 5.15, 3.5, 5.15, length = 0.12)
arrows(5.9, 5.15, 6.5, 5.15, length = 0.12)
arrows(8.9, 5.15, 9.5, 5.15, length = 0.12)

# Treatment information
text(4.7, 4.15,
     "Abrupt or gradual loss",
     cex = 0.85, font = 3)

# Local recruitment detail
draw_box(2.0, 2.35, 3.4, 1.0,
         "Neighbourhood recruitment",
         "Parent selected from occupied neighbouring cells")

draw_box(6.6, 2.35, 3.4, 1.0,
         "Speciation",
         "New species probability = 0.001")

# Connect dynamics to processes
arrows(7.7, 4.6, 4.5, 3.35,
       length = 0.12)
arrows(7.7, 4.6, 7.9, 3.35,
       length = 0.12)

# Timeline
rect(1.0, 0.65, 10.0, 0.8,
     col = "grey95", border = "grey30")
text(2.6, 1.15, "0-50 generations",
     font = 2, cex = 0.9)
text(2.6, 0.85, "Initial development", cex = 0.8)

text(6.0, 1.15, "50-100 generations",
     font = 2, cex = 0.9)
text(6.0, 0.85, "Habitat-loss period", cex = 0.8)

text(9.4, 1.15, "100-200 generations",
     font = 2, cex = 0.9)
text(9.4, 0.85, "Observation", cex = 0.8)

dev.off()

