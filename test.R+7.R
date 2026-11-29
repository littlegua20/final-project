install.packages("ggplot2")
library(ggplot2)

ggplot(data = iris, aes(x = Sepal.Length, y = Sepal.Width, color = Species))+
  geom_point(size = 5)