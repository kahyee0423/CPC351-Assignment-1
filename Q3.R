# ======================================================
# Travelling Salesman Problem (TSP)
# Sorted Edges (Cheapest Link Heuristic)
# Includes traffic, weather, and road closure conditions
# ======================================================

cat("Enter number of coordinates: ")
n <- as.integer(readline())

cat("Enter all coordinates (x y per line):\n")
coords <- matrix(scan(what = numeric(), nmax = 2 * n), ncol = 2, byrow = TRUE)
rownames(coords) <- paste0("P", 1:n)

cat("\n✅ Coordinates entered:\n")
print(coords)

# ---- Step 2: Compute Euclidean distance matrix ----
euclidean <- function(a, b) sqrt(sum((a - b)^2))
dist_matrix <- matrix(Inf, n, n)

for (i in 1:n) {
  for (j in 1:n) {
    if (i != j)
      dist_matrix[i, j] <- euclidean(coords[i, ], coords[j, ])
  }
}

# ---- Step 3: Simulate dynamic conditions ----
set.seed(42) # for reproducibility

# Traffic congestion: 1.0 (clear) to 1.5 (heavy)
traffic_factor <- matrix(runif(n * n, 1.0, 1.5), n, n)

# Weather impact: 1.0 (good) to 1.3 (rainy/windy)
weather_factor <- matrix(runif(n * n, 1.0, 1.3), n, n)

# Road closures: add large penalty (simulate 10% chance closed)
road_closure <- matrix(0, n, n)
closure_prob <- runif(n * n)
road_closure[closure_prob > 0.9] <- 9999

# ---- Step 4: Compute effective travel cost ----
cost_matrix <- matrix(Inf, n, n)
for (i in 1:n) {
  for (j in 1:n) {
    if (i != j) {
      cost_matrix[i, j] <- dist_matrix[i, j] * traffic_factor[i, j] * weather_factor[i, j] + road_closure[i, j]
    }
  }
}

# ---- Step 5: Create and sort edges by cost ----
edges <- data.frame()
for (i in 1:(n - 1)) {
  for (j in (i + 1):n) {
    edges <- rbind(edges, data.frame(i = i, j = j, cost = cost_matrix[i, j]))
  }
}
edges <- edges[order(edges$cost), ]

# ---- Step 6: Cheapest Link Algorithm ----
parent <- 1:n
degree <- rep(0, n)
find_root <- function(x) { while (parent[x] != x) x <- parent[x]; x }
union_set <- function(x, y) { parent[find_root(x)] <<- find_root(y) }

selected <- data.frame()

for (k in 1:nrow(edges)) {
  i <- edges$i[k]
  j <- edges$j[k]
  cst <- edges$cost[k]
  
  if (degree[i] < 2 && degree[j] < 2 && (find_root(i) != find_root(j) || nrow(selected) == n - 1)) {
    selected <- rbind(selected, data.frame(i = i, j = j, cost = cst))
    degree[i] <- degree[i] + 1
    degree[j] <- degree[j] + 1
    union_set(i, j)
  }
  if (nrow(selected) == n) break
}

cat("\n✅ Edges selected (with conditions):\n")
print(selected)

# ---- Step 7: Build adjacency list and find cycle ----
adj <- vector("list", n)
for (r in 1:nrow(selected)) {
  i <- selected$i[r]; j <- selected$j[r]
  adj[[i]] <- c(adj[[i]], j)
  adj[[j]] <- c(adj[[j]], i)
}

path <- c(1)
current <- 1
prev <- NA

repeat {
  next_nodes <- setdiff(adj[[current]], prev)
  if (length(next_nodes) == 0) break
  next_node <- next_nodes[1]
  path <- c(path, next_node)
  prev <- current
  current <- next_node
  if (current == 1 && length(path) == n + 1) break
  if (length(path) > n + 1) break
}

#if (path[length(path)] != 1) path <- c(path, 1)

# ---- Step 8: Output final tour ----
cat("\n=== Hamiltonian Cycle (Adjusted for Conditions) ===\n")
for (i in 1:(length(path) - 1)) cat(paste0("P", path[i], " → "))
cat(paste0("P", path[length(path)], "\n"))

# ---- Step 9: Compute total effective distance ----
total_cost <- 0
for (i in 1:(length(path) - 1)) {
  total_cost <- total_cost + cost_matrix[path[i], path[i + 1]]
}
cat("\nTotal Effective Cost of Round Trip:", round(total_cost, 3), "\n")
