library(archeofrag)
 
 rubish <- .make_rubish_data(111)
 rubish$fragments$fullgraph <- 1
 
 rubish.g <- archeofrag::make_frag_object(cr=rubish$connection, fragments = rubish$fragments)
 rubish.g <- archeofrag::make_cr_graph(rubish.g)

 
 test_that("Example 'rubish site' data set: full graph cohesion is correct", {
   cohesion.full <- archeofrag::frag.layers.cohesion(rubish.g, "fullgraph", verbose=F)
   expect_equal(c(cohesion.full, use.names=F), 0.63050)
 })
 
 
 test_that("Example 'rubish site' data set: subset 5-6 cohesion is correct", {
   
   rubish.g56 <- archeofrag::frag.get.layers.pair(rubish.g, "layer", c(5,6))
   rubish.g56 <- archeofrag::frag.edges.weighting(rubish.g56, "layer")
   
   cohesion.l56 <- archeofrag::frag.layers.cohesion(rubish.g56, "layer")
   expect_equal(c(cohesion.l56[[1]], use.names=F), 0.9382)
 })

