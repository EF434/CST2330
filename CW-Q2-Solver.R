# =============================================
#               CW - Question 2.2
#             Solution using solver
# =============================================

library(lpSolve)

# Objective Function.
f.obj <- c(2000, 1000, 3000)

# Values of Constraints.
f.con <- matrix(c(1, 3, 3, 3, 1, 4, 1, 0, 0), ncol = 3, byrow = TRUE)

# Operators of Constraints.
f.dir <- c("<=", "<=", ">=")

# Limits of Constraints.
f.rhs <- c(2000, 3000, 100)

# Defining values for solver function.
f.sol <- lp("max", f.obj, f.con, f.dir, f.rhs, int.vec = 1:3)


# Printing optimal number of each cars manufactured.
f.sol$solution

# Printing the maximum profit.
f.sol$objval

# =================
# Plotting 3D graph
# =================


library(plotly)

# Create a grid of x and y values
x <- seq(0, 2000, length.out = 30)
y <- seq(0, 700, length.out = 30)
grid <- expand.grid(x = x, y = y)

# Semiconductors: x + 3y + 3z = 2000 => z = (2000 - x - 3y) / 3
grid$z <- (2000 - 1 * grid$x - 3 * grid$y) / 3
z_matrix <- matrix(grid$z, nrow = length(x), ncol = length(y))

# Production: 3x + y + 4z = 3000 => z = (3000 - 3x - y) / 4
grid$z2 <- (3000 - 3 * grid$x - 1 * grid$y) / 4
z2_matrix <- matrix(grid$z2, nrow = length(x), ncol = length(y))

# Render the 3D plane
plot_ly() %>%
  add_surface(x = ~x, y = ~y, z = ~z_matrix,
              colorscale = list(c(0, "blue"), c(1, "blue")),
              opacity = 0.3, showscale = FALSE) %>%
  add_surface(x = ~x, y = ~y, z = ~z2_matrix,
              colorscale = list(c(0, "green"), c(1, "green")),
              opacity = 0.3, showscale = FALSE) %>%
  add_surface(x = matrix(100, 2, 2),
              y = matrix(c(0, 700, 0, 700), 2),
              z = matrix(c(0, 0, 750, 750), 2),
              colorscale = list(c(0, "red"), c(1, "red")),
              opacity = 1, showscale = FALSE)




# ================================
# Changing Semiconductors to 4000
# ================================


# Objective Function.
f.obj <- c(2000, 1000, 3000)

# Values of Constraints.
f.con <- matrix(c(1, 3, 3, 3, 1, 4, 1, 0, 0), ncol = 3, byrow = TRUE)

# Operators of Constraints.
f.dir <- c("<=", "<=", ">=")

# Limits of Constraints.
f.rhs <- c(4000, 3000, 100)

# Defining values for solver function.
f.sol <- lp("max", f.obj, f.con, f.dir, f.rhs, int.vec = 1:3)


# Printing optimal number of each cars manufactured.
f.sol$solution

# Printing the maximum profit.
f.sol$objval

# =================
# Plotting 3D graph
# =================


library(plotly)

# Create a grid of x and y values
x <- seq(0, 2000, length.out = 30)
y <- seq(0, 1400, length.out = 30)
grid <- expand.grid(x = x, y = y)

# Semiconductors: x + 3y + 3z = 4000 => z = (4000 - x - 3y) / 3
grid$z <- (4000 - 1 * grid$x - 3 * grid$y) / 3
z_matrix <- matrix(grid$z, nrow = length(x), ncol = length(y))

# Production: 3x + y + 4z = 3000 => z = (3000 - 3x - y) / 4
grid$z2 <- (3000 - 3 * grid$x - 1 * grid$y) / 4
z2_matrix <- matrix(grid$z2, nrow = length(x), ncol = length(y))

# Render the 3D plane
plot_ly() %>%
  add_surface(x = ~x, y = ~y, z = ~z_matrix,
              colorscale = list(c(0, "blue"), c(1, "blue")),
              opacity = 0.3, showscale = FALSE) %>%
  add_surface(x = ~x, y = ~y, z = ~z2_matrix,
              colorscale = list(c(0, "green"), c(1, "green")),
              opacity = 0.3, showscale = FALSE) %>%
  add_surface(x = matrix(100, 2, 2),
              y = matrix(c(0, 1400, 0, 1400), 2),
              z = matrix(c(0, 0, 1300, 1300), 2),
              colorscale = list(c(0, "red"), c(1, "red")),
              opacity = 1, showscale = FALSE)





