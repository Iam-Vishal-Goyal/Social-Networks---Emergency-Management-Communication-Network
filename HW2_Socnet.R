
# Setting up Working Directory
# session -> set working directory -> choose directory
setwd("~/Desktop/UCD Documents/Social Networks/HW2")
getwd()

# clearing working Environment 
rm(list = ls()) 

# Loading dataset ourdata.RData
load("socnets_hw2.RData")

# checking what items are inside the dataset
ls()

#directed_net
#undirected_net
#helens
#hurr
#large_net

# Installing necessary libraries 
install.packages("statnet", dependencies = TRUE) 
install.packages("network")
install.packages("sna")
install.packages("igraph")
install.packages("intergraph")


# Loading the package
library(statnet) # Loads sna, network, and ERGM automatically.
library(network)
library(sna)
library(igraph)
library(intergraph)

#################################################
#         PART 1 : NETWORK DENSITY              #
#################################################

#Question 1 — Undirected Network Density
 
# How to calculate density?
# formula : 
#        Density =               number of Edge
#                   -----------------------------------------
#                         no. of Nodes(no. of Nodes - 1)
#                         ------------------------------
#                                       2

#Let's take no. of nodes = n & no. of edge = E

#Thus 
#         Density =     2E            
#                   -----------   
#                     n(n-1)        

# Note:- Source : lecture slide - socnet_w5.1


#Cheching the object type of undirected_net
class(undirected_net)                             #network

# Plotting the undirected network to check the value of n & E 
gplot.network(undirected_net,
     displaylabels = TRUE,
     vertex.cex = 3,
     vertex.col = "red",
     vertex.border = "black",
     label.cex = 1.2,
     main = "Undirected Network")

# number of nodes
network.size(undirected_net)              # node = 6

# number of edges
network.edgecount(undirected_net)         # Edge = 10

#  Density =    2E             2*10       2
#           -----------   = ---------- = --- = 0.67 
#             n(n-1)          6(6-1)      3

# Checking if we get the same value using the function:
gden(undirected_net)               # Density = 0.67


#Question 2 — Directed Network Density

#Firstly we will plot the Direct_net Network 
gplot.network(directed_net,
     displaylabels = TRUE,
     vertex.cex = 2.5,
     label.cex = 1.2,
     main = "Directed Network")

#How to calculate Density of Directed Netwroks
# formula : 
#        Density =               number of Edge
#                   -----------------------------------------
#                         no. of Nodes(no. of Nodes - 1)

#Let's take no. of nodes = n & no. of edge = E

#Thus 
#         Density =      E            
#                   -----------   
#                     n(n-1)        


# number of nodes
network.size(directed_net)              # n = 5

# number of edges
network.edgecount(directed_net)         # E = 8 

#  Density =    E               8         8
#           -----------   = ---------- = --- = 0.4 
#             n(n-1)          5(5-1)      20


# Checking if we get the same value using the function:
gden(directed_net)                      # density = 0.4

#Question 3 — Large Directed Network Density

# we will plot the Large Direct_net Network 
gplot.network(large_net,
             displaylabels = TRUE,
             vertex.cex = 1.5,
             label.cex = 0.8,
             main = "Large Directed Network")

# number of nodes
network.size(large_net)                 # n = 100

# number of edges
network.edgecount(large_net)            # E = 798

#  Density =    E              798        
#           -----------   = ---------- = 0.0806 
#             n(n-1)        100(100-1)    


#Checking the density 
gden(large_net)                         # Density = 0.0806

# Checking for count of mutual, asymmetric and null dyads
dyad.census(large_net)      # Mutual(M) = 40, Assymetric(A) = 718, Null(N) = 4192

# As per Dyad census
# number of Dyads = M + A + N = 40+718+4192 = 4950
# number of edges = 2M + A = 2*40 + 718 = 798
#
# Density = (M + A/2)      40 + 718/2      399
#          -----------  = ------------ = ------- = 0.0806
#          (M + A + N)        4950         4950

#################################################
#         PART 2 : RECIPROCITY                  #
#################################################

#Calculating Dyadic Reciprocity 
#            (M + N)          40 + 4192
#       = ------------  = ----------------- = 0.8549
#          (M + A + N)     40 + 718 + 4192

#verifying dyadic reciprocity through R commond 
grecip(large_net, measure = "dyadic")            # 0.8549495

#Calculating Edgewise Reciprocity
#
#              2M             2*40
#       = ------------  = ------------ = 0.10025
#           (2M + A)       2*40 + 718
#
#verifying edgewise reciprocity through R commond
grecip(large_net, measure = "edgewise")           # 0.10025

#############################################################################
#         PART 3 : The Mt. St. Helens Emergency Management Network          #
#############################################################################

#Question 5 — Network Visualization with Node Attributes

#Let's plot the Communication Network
gplot(helens,
     displaylabels = TRUE,
     vertex.cex = 1.8,
     label.cex = 0.7,
     main = "Mt. St. Helens Emergency Communication Network")


#checking the number of organisations in the network
network.size(helens)

#checking types of organizations involved in emergency response.
table(helens %v% "Sponsorship")

#pulling all the names in a variable
sponsorship <- helens %v% "Sponsorship"

#Colouring the nodes based on sponsorship category
node_colors <- ifelse(sponsorship == "Federal", "red",
                 ifelse(sponsorship == "State", "blue",
                   ifelse(sponsorship == "County", "green",
                     ifelse(sponsorship == "City", "orange",
                                           "purple"))))
#Creating the final plot based on node colours
gplot(helens,
     displaylabels = TRUE,
     vertex.col = node_colors,
     vertex.cex = 1.5,
     label.cex = 0.7,
     main = "Mt. St. Helens Emergency Management Communication Network")

#Question 6 — Centrality Measure Selection and Calculation

#Calculating the Betweenness Centrality of the Emergence Network
bet_cent <- betweenness(helens)

#Checking for the values of the Betweenness Centrality
bet_cent

#Question 7 — Updated Network Visualization (Node Scaling)

#By extracting the Statistics we can identify the Min, Max 
summary(bet_cent)

#Controlling the node size
node_size <- (bet_cent / max(bet_cent)) * 2 + 1

#Plotting the graph
gplot(helens,
     displaylabels = TRUE,
     vertex.col = node_colors,
     vertex.cex = node_size,
     label.cex = 0.7,
     mode = "fruchtermanreingold",
     main = "Mt. St. Helens Emergency Communication Network (Node Size = Betweenness Centrality)")

legend("bottomright",
       legend = c("Federal","State","County","City","Private"),
       col = c("red","blue","green","orange","purple"),
       pch = 15,
       cex = 0.5)

#############################################################################
#             Part 4: Comparative Analysis — Hurricane Frederic             #
#############################################################################

#Question 9 — Hurricane Frederic Network Visualization

#Let's plot the Hurricane Frederic Network
gplot(hurr,
      displaylabels = TRUE,
      vertex.cex = 1.8,
      label.cex = 0.7,
      main = "Hurricane Frederic Network")

#Pulling the betweenness centrality values of every organisation in a variable
bet_hurr <- betweenness(hurr)

#Checking for the values of the Betweenness Centrality
bet_hurr

#extracting the summary like min/max of bet_hurr variable that stores the values of centrality
summary(bet_hurr)

#Setting the node size
node_size_hurr <- (bet_hurr / max(bet_hurr)) * 2 + 1

#Creating a variable to store organisation names based on sponsorship
sponsorship_hurr <- hurr %v% "Sponsorship"

#Setting conditions to fix the node colours based on sponsorship
node_colors_hurr <- ifelse(sponsorship_hurr == "Federal", "red",
                      ifelse(sponsorship_hurr == "State", "blue",
                        ifelse(sponsorship_hurr == "County", "green",
                          ifelse(sponsorship_hurr == "City", "orange",
                                                "purple"))))
#Plotting the graph
gplot(hurr,
     displaylabels = TRUE,
     vertex.col = node_colors_hurr,
     vertex.cex = node_size_hurr,
     label.cex = 0.7,
     mode = "fruchtermanreingold",
     main = "Hurricane Frederic Emergency Communication Network (Node Size = Betweenness)")

legend("bottomleft",
       legend = c("Federal","State","County","City","Private"),
       col = c("red","blue","green","orange","purple"),
       pch = 15,
       cex = 0.5)

#Question 10 — Side-by-Side Comparison Plot

#Now we have to display both the Networks (Helen & Hurricane) side by side to make a comaprison

# --- Side-by-Side: -------------------------------------

# par(mfrow) splits the plot window into a grid: c(rows, cols).
# c(1, 2) gives us one row and two columns - two plots side by side.
par(mfrow = c(1, 2))

#for Helen Emergency communication network
gplot(helens,
     displaylabels = TRUE,
     vertex.col = node_colors,
     vertex.cex = node_size,
     label.cex = 0.6,
     mode = "fruchtermanreingold",
     main = "Mt. St. Helens Communication Network")

#for Hurricane Frederic Emergency Communication Network
gplot(hurr,
     displaylabels = TRUE,
     vertex.col = node_colors_hurr,
     vertex.cex = node_size_hurr,
     label.cex = 0.6,
     mode = "fruchtermanreingold",
     main = "Hurricane Frederic Communication Network")


#Question 11 — Hierarchy and Reciprocity Measures

#Calculation Dyadic and Edgewise Reciprocity for both Helen and Hurricane Network
grecip(helens, measure = "dyadic")
grecip(helens, measure = "edgewise")

grecip(hurr, measure = "dyadic")
grecip(hurr, measure = "edgewise")


#Calculating Krackhardt Hierarchy for both the Networks
#Krackhardt Hierarchy measures how hierarchical vs reciprocal a network is.

krackhardt_helen <- 1 - gtrans(helens, mode = "digraph")

krackhardt_hurr <- 1 - gtrans(hurr, mode = "digraph")

krackhardt_helen
krackhardt_hurr


#________________________________end of script__________________________________________
