server <- function(input, output, session) { 
  .data <- NULL  
  i <- NULL  
  x <- NULL
  value <- NULL
  subset.var <- NULL
  morpho.var <- NULL
  x.var <- NULL
  y.var <- NULL
  z.var <- NULL
  edges.to.remove <- NULL
  cohesion  <- NULL
  random.seed <- NULL
  
  spatial.variable <- reactiveVal("-")
  graph.complete <- reactiveVal()
  graph.complete.init <- reactiveVal()
  graph.list <- reactiveVal()
  robustness.res <- reactiveVal()
  robustness.densplot <- reactiveVal()
  robustness.boxplot <- reactiveVal()
  rng.robustness <- reactiveVal()
  rng.simul <- reactiveVal()
  robustness.exec.time <- reactiveVal()
  
  # parallelize box, count n workers
  output$parallelize.box <- renderUI({
    span(`data-toggle` = "tooltip", `data-placement` = "bottom",
         title = "Tick for enabling parallelization to speed up computation.",
         checkboxInput("parallelize",
                       paste0("Parallelize (", foreach::getDoParWorkers(), "/", 
                              parallel::detectCores(), " cores)"), value = TRUE)
    )
  })
  
  
  # DATA INPUT ----
  userNodes <- reactive({
    req(input$inputNodes)
    validate(
      need(input$inputNodes,
           message = "Choose a node file or use the example data.")
    )
    input$inputNodes
  })
  
  userEdges <- reactive({
    validate(
      need(input$inputEdges,
           message = "Choose an edge file or use the example data.")
    )
    input$inputEdges
  })
  
  # datasets list ----
  archeofrag.datasets <- utils::data(package = "archeofrag")$result[, "Item"]
  
  data.names <- gsub(".*\\((.*)\\)", "\\1", archeofrag.datasets)
  data.names <- unique(data.names)
  archeofrag.datasets <- gsub("(.*) \\(.*","\\1", archeofrag.datasets)
  
  connection.datasets <- archeofrag.datasets[ grep(".connection", archeofrag.datasets)]
  fragments.datasets <- archeofrag.datasets[ grep(".fragments", archeofrag.datasets)]
  
  data.names <- gsub("([A-Z])", " \\1", data.names)
  data.names <- gsub("^ ", "", data.names)
  
  output$dataset.selector <- renderUI({  
    data.names <- sort(c("-", data.names, "Rubish Site *"))
    selectInput("use_example", "Load example data", 
                choices = c(data.names, use.names=FALSE), 
                selected = "-")
  })
  

# rubish generator ----
rubish <-  reactive({
  if(is.null(input$rubish.seed)){ 
    rubish.seed <- 0 
    } else {
    rubish.seed <- input$rubish.seed
  }
  .make_rubish_data(seed = 111 + rubish.seed)
})
  
  graph.data <- reactive({
    req(input$use_example)
    
    if(input$use_example  %in% data.names) {
      idx <- which(data.names == input$use_example)
      eval(parse(text = paste0("edges.df <- archeofrag::",  connection.datasets[idx])))
      eval(parse(text = paste0("objects.df <- archeofrag::", fragments.datasets[idx])))
      # eval(parse(text = paste0("edges.df <- archeofrag::",   names(data.names[idx]), ".connection" )))
      # eval(parse(text = paste0("objects.df <- archeofrag::", names(data.names[idx]), ".fragments" )))
    } else if(input$use_example == "Rubish Site *"){
      edges.df   <- rubish()$connection
      objects.df <- rubish()$fragments
    } else {
      
      query <- shiny::parseQueryString(session$clientData$url_search)
      
      if ( ! is.null(query[['objects']])) {
        objects.df <- utils::read.csv(url(as.character(query[['objects']])))
      } else{
        objects.df <- utils::read.csv(userNodes()$datapath, header = T, sep=input$sep)
      }
      if ( ! is.null(query[['relations']])) {
        edges.df <- utils::read.csv(url(as.character(query[['relations']])))
      } else{
        edges.df <- utils::read.csv(userEdges()$datapath, header = T, sep=input$sep)
      }
    }
    
    spatial.variable("-")  
    graph.complete(NULL) 
    graph.complete.init(NULL)
    robustness.res(NULL)
    robustness.boxplot(NULL)
    robustness.densplot(NULL)
    
    list("objects.df"=objects.df, "edges.df"=edges.df)
  })
  
  observeEvent(input$load.rubish.link, {
    data.names <- sort(c("-", data.names, "Rubish Site *"))
    updateSelectInput(session,
                      "use_example", "Load example data", 
                      choices = c("-", data.names, use.names=FALSE), 
                      selected = "Rubish Site *")
  })
  
  
  
  # spatial variable selector ----
  output$variable.selector <- renderUI({
    req(graph.data())

    objects.df <- graph.data()$objects.df
    
    choices.val <- c("-", names(objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    names(choices.val) <- names(choices.val)
    
    selectInput("spatial.variable", "Spatial variable",
                selected = "-",
                choices = choices.val, width= "90%")
  })
  
  
  observe({
    req(input$spatial.variable)
    spatial.variable(input$spatial.variable)
  })
  
  graph.data2 <- reactive({ # add current spatial variable ----
    req(graph.data, spatial.variable())
    
    g.data <- graph.data()
    objects.df <- g.data$objects.df
    
    if(spatial.variable() == "-" | ! spatial.variable() %in% colnames(objects.df)){
      objects.df$spatial.variable <- "Full graph"
    } else {
      objects.df$spatial.variable <- as.character(eval(parse(text = paste0("objects.df$", spatial.variable() ))))
    }
    
    list("objects.df"=objects.df, "edges.df"=g.data$edges.df)
  })
  
  graph.data3 <- reactive({ #  Data subsetting ----
    req(graph.data2, input$subset.variable)
    
    g.data <- graph.data2() #KKKK
    
    objects.df <- g.data$objects.df
    edges.df <- g.data$edges.df
    
    subset.values <- input$subset.values
    
    if(input$subset.variable == "-") subset.values <- NULL
    
    if( ! is.null(subset.values)){
      expr <- paste0("objects.df[objects.df$", input$subset.variable, " %in% subset.values, ]")
      objects.df <- eval(parse(text = expr))
      
      edges.df <- edges.df[edges.df[, 1] %in% objects.df[, 1], ]
      edges.df <- edges.df[edges.df[, 2] %in% objects.df[, 1], ]
    }
    
    list("objects.df"=objects.df, "edges.df"=edges.df)
  })
  
  
  # SELECTORS ----
  # ... pair of units selector ----
  output$layers.selector <- renderUI({
    req(graph.list)
    if(is.null(graph.list())) return()
    
    g.list <- graph.list()
    
    choices.val <- seq_len(length(g.list))
    names(choices.val) <- names(g.list)
    
    selectInput("units.pair", "Subset / pair of units to study",
                choices = choices.val, width= "90%")
  })
  
  # ... sub-setting variable selector ----
  output$subset.selector <- renderUI({
    req(graph.data())
    
    g.data <- graph.data()
    objects.df <- g.data$objects.df
    choices.val <- names(objects.df)
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    names(choices.val) <- names(choices.val)
    choices.val <- c("-", choices.val)
    
    selectInput("subset.variable", "Subset by (optional)",
                choices = choices.val, width= "90%")
  })
  
  output$subset.options <- renderUI({
    req(input$subset.variable)
    
    if(input$subset.variable == "-") return()
    
    removeNotification("subset.variable_too.many.values")
    
    g.data <- graph.data()
    objects.df <- g.data$objects.df
    values <- sort(unique(eval(parse(text = paste0("objects.df$", input$subset.variable)))))
    
    if(length(values) > 100){ 
      showNotification(paste0("The '", input$subset.variable, "' variable has too many values. Select another variable."),
                       id ="subset.variable_too.many.values",   duration = 8, type = "warning")
      return()
    }
    
    checkboxGroupInput("subset.values", "", choices = values, selected = values) 
  })
  
  
  # ... morpho selector ----
  output$morpho.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("morpho.variable", "Morphometry variable",
                choices = choices.val, width= "90%")
  })
  
  # ... x selector ----
  output$x.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("x.variable", "X coordinates",
                choices = choices.val, width= "90%")
  })
  
  # ... y selector ----
  output$y.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("y.variable", "Y coordinates",
                choices = choices.val, width= "90%")
  })
  
  # ... z selector ----
  output$z.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("z.variable", "Z coordinates",
                choices = choices.val, width= "90%")
  })
  
  # ... x.plot selector ----
  output$x.plot.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("x.plot.variable", "X coordinates",
                choices = choices.val, width= "90%")
  })
  
  # ... y.plot selector ----
  output$y.plot.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("y.plot.variable", "Y coordinates",
                choices = choices.val, width= "90%")
  })
  
  # ... z.plot selector ----
  output$z.plot.selector <- renderUI({
    req(graph.data3())
    
    choices.val <- c("-", names(graph.data()$objects.df))
    choices.val <- choices.val[ ! tolower(choices.val) == "id"]
    
    selectInput("z.plot.variable", "Z coordinates",
                choices = choices.val, width= "90%")
  })
  
  
  # MAKE GRAPH LIST----
  
  observe({
    req(graph.data3, spatial.variable())
    
    g.data <- graph.data3()
    if(is.null(g.data) | is.null(g.data$objects.df)) return()
    
    try(graph <- archeofrag::make_frag_object(g.data$edges.df, fragments = g.data$objects.df), silent = TRUE)
    
    if( ! exists("graph")){
      showNotification(geterrmessage(), duration = 10, type = "error")
      return()
    }
    
    graph <- archeofrag::make_cr_graph(graph)
    
    if( ! is.null(input$morpho.variable)){ graph <- .check_weighting_variable(graph, input$morpho.variable)}
    if( ! is.null(input$x.variable)){ graph <- .check_weighting_variable(graph, input$x.variable)}
    if( ! is.null(input$y.variable)){ graph <- .check_weighting_variable(graph, input$y.variable)}
    if( ! is.null(input$z.variable)){ graph <- .check_weighting_variable(graph, input$z.variable)}
    
    graph <- igraph::set_graph_attr(graph, "subset.name", NA)
    
    graph.complete.init(graph)
    graph.complete(graph)
  })
  

  
  extract.pair.graph <- function(pairs.df, pair.id, graph.obj, morpho.var, x.var, y.var, z.var){ # this function includes calls to global variables 
    g <- archeofrag::frag.get.layers.pair(graph.obj, "spatial.variable", pairs.df[, pair.id], verbose = FALSE)
    if(is.null(g)){ return() }
    if(length(unique(igraph::V(g)$spatial.variable)) != 2){ return() }
    
    archeofrag::frag.edges.weighting(g, "spatial.variable", morphometry = morpho.var, 
                                     x = x.var, y = y.var, z = z.var, verbose = FALSE)
  }
  
  graph.list <- reactive({
    req(graph.complete)
    if(is.null(graph.complete())) return()
    
    graph <- graph.complete()
    
    sp.units <- unique(igraph::V(graph)$spatial.variable)
    
    removeNotification("spatial.variable_too.many.values")
    
    
  ## if > 50 spatial units ----
    if(length(sp.units) > 50){  
      showNotification(paste0("The '", input$spatial.variable, "' variable has too many values. Select another variable."),
                       id ="spatial.variable_too.many.values",   duration = 8, type = "warning")
      return()
    }
    
  ## if 2 to 50 spatial units ----
    if(length(sp.units) > 2 & length(sp.units) < 51) {  
      pairs <- utils::combn(sort(sp.units), 2)
      
      morpho.variable <- input$morpho.variable
      x.variable <- input$x.variable
      y.variable <- input$y.variable
      z.variable <- input$z.variable
      
      if(input$parallelize){
        g.list <- foreach::foreach(x = seq_len(ncol(pairs))) %dopar% { 
          extract.pair.graph(pairs.df = pairs, pair.id = x, graph.obj = graph,
                             morpho.var = morpho.variable, 
                             x.var = x.variable, y.var = y.variable, z.var = z.variable)
          }
      } else {
        g.list <- lapply(seq_len(ncol(pairs)), function(x) 
          extract.pair.graph(pairs.df = pairs, pair.id = x, graph.obj = graph,
                             morpho.var = morpho.variable, 
                             x.var = x.variable, y.var = y.variable, z.var = z.variable))
      }
      
      names(g.list) <- sapply(seq_len(ncol(pairs)), function(x)
        paste(pairs[1, x], "/", pairs[2, x]))
      
      g.list <- g.list[ ! sapply(g.list, is.null)]
      return(g.list)
  }
  
  
  ## by spatial units (no pair) ----
  if(input$subset.variable != "-" & ! is.null(input$subset.values)){  
    g.list <- lapply(input$subset.values, function(x){
      g  <- igraph::induced_subgraph(graph,
                                     igraph::vertex_attr(graph, input$subset.variable) == x)
      g <- igraph::delete_vertices(g, igraph::degree(g) == 0)
      g <- igraph::set_graph_attr(g, "subset.name", x)
    })
    names(g.list) <- input$subset.values
    return(g.list)
  }
  
    
  ## if 1 spatial unit ----
  if(length(sp.units) == 1) { 
      g.list <- list(graph)
      if(input$spatial.variable == "-") { names(g.list) <- "Full graph"}
      
      if(is.null(input$subset.values)) return(g.list)
    }
    
  })
  
  
  
  graph.selected <- reactive({
    req(graph.list(), input$units.pair)
    graph.list <- graph.list()
    
    graph.list[[as.numeric(input$units.pair)]]
  })
  
  
  
  # GET GRAPH PARAMS ----
  input.graph.params <- reactive({ 
    req(graph.selected())
    archeofrag::frag.get.parameters(graph.selected(), "spatial.variable", verbose = FALSE)
  })
  
  output$n.components <- renderUI({
    req(input.graph.params()) 
    numericInput("n.components", "Initial objects count", value = input.graph.params()$n.components, width = "100%")
  })
  
  output$components.balance <- renderUI({
    req(input.graph.params())
    if(is.na(input.graph.params()$components.balance)) return()
    sliderInput("components.balance", "Estimated initial objects balance",
                min = 0, max= 1, step = .01, 
                value = input.graph.params()$components.balance, width = "100%")
  })
  
  output$balance <- renderUI({
    req(input.graph.params, input$asymmetric)
    if(is.na(input.graph.params()$balance)) return()
    sliderInput("balance", "Estimated fragments balance",  min = 0, max= 1, step = .01,
                value = input.graph.params()$balance, width = "100%")
  })
  
  output$n.final.fragments <- renderUI({
    req(input.graph.params())
    numericInput("n.final.fragments", "Final fragments count", value = input.graph.params()$vertices, width = "100%")
  })
  
  output$n.final.edges <- renderUI({
    req(input.graph.params())
    val <- NULL
    if(input$edge.constraint) val <- igraph::gsize(graph.selected())
    
    numericInput("n.final.edges", "Final relationships count",
                 value = val, width = "100%")
  })
  
  output$n.final.edges.tolerance <- renderUI({
    req(input.graph.params())
    sliderInput("n.final.edges.tolerance", 
                 paste0("+/- tolerance (%)"),
                 min = 0, max= 50, step = 5,
                 value = 0, width = "100%")
  })
  
  output$disturbance <- renderUI({
    req(input.graph.params())
    if(is.na(input.graph.params()$disturbance)) return()
    sliderInput("disturbance", "Final disturbance", min = 0, max= .5, step = .01, 
                value = input.graph.params()$disturbance, width = "100%")
  })
  
  output$aggreg.factor <- renderUI({
    req(input.graph.params())
    if(is.na(input.graph.params()$aggreg.factor)) return()
    sliderInput("aggreg.factor", "Fragments aggregation", min = 0, max= 1, step = .01, 
                value = input.graph.params()$aggreg.factor, width = "100%")
  })
  
  output$asymmetric <- renderUI({
    req(input.graph.params(), input$units.pair)
    units.pair <- names(graph.list())[as.numeric(input$units.pair)]
    
    if(is.null(units.pair)) return()
    
    eval(parse(text = paste0(
      "selectInput('asymmetric', 'Unidirectional transport from unit', ",
      "choices = c('none' = 'none', '",
      gsub("/", "->", units.pair), "' = '1', '",
      gsub("^(.*) / (.*)$", "\\2 -> \\1", units.pair), "' = '2'),",
      "selected = 'none', width = '100%')"
    )))
  })
  
  output$planar <- renderUI({
    req(input.graph.params())
    
    planar <- input.graph.params()$planar
    if(is.na(planar)) { 
      planar <- FALSE 
      showNotification("The RBGL package is not installed: the `planarity` value cannot be determinated and 'Generate only planar graphs' is set to FALSE", duration = 10, type = "warning")
    }
    
    checkboxInput("planar", "Generate only planar graphs", value = planar)
  })
  
  
  # PRESENTATION ----
  
  output$dataset.presentation <- renderUI({
    req(graph.data(), graph.complete())
    
    if(input$use_example  %in% data.names) {
      graph.data <- graph.data()
      fragments.df <- graph.data$objects.df
      edges.df <- graph.data$edges.df
      graph.complete <- graph.complete()
      
      HTML(paste0(" <div align=left>
                  <h2>Data presentation: ", comment(fragments.df)[1], "</h2>",
                  "<ul>",
                  "<li><b>Site</b>: ", comment(fragments.df)[1], "</li>",
                  "<li><b>Period</b>: ", comment(fragments.df)[3], "</li>",
                  "<li><b>Material</b>: ", comment(fragments.df)[2], "</li>",
                  "<li><b>Fragments</b>: ", igraph::gorder(graph.complete), "</li>",
                  "<li><b>Fragment groups</b>: ", igraph::count_components(graph.complete), "</li>",
                  "<li><b>Refitting connection relationships</b>: ", igraph::gsize(graph.complete), "</li>",
                  "<li><b>Observed spatial variable(s)</b>: ", comment(fragments.df)[4], "</li>",
                  "<li><b>Dataset DOI</b>: <a href=https://doi.org/",  comment(fragments.df)[5], "  target=_blank>", comment(fragments.df)[5],  "</a> </li>",
                  "</ul></div>"
      ))
    } else if (input$use_example == "Rubish Site *"){
      HTML("
          <div align=left><h1>Data set presentation: Rubish Site</h1></div>",
           "<ul>",
                  "<li><b>Site</b>: Rubish site</li>",
                  "<li><b>Period</b>: Unknown (suspiciously very recent) </li>",
                  "<li><b>Material</b>: glass fragments</li>",
                  "<li><b>Fragments</b>: ", igraph::gorder(graph.complete()), "</li>",
                  "<li><b>Fragment groups</b>: ", igraph::count_components(graph.complete()), "</li>",
                  "<li><b>Refitting connection relationships</b>: ", igraph::gsize(graph.complete()), "</li>",
                  "<li><b>Observed spatial variable(s)</b>: 1</li>",
            "</ul>
          <div align=center>
          <div style=width:100%;, align=left>",
      markdown("
The Rubbish Site is a well-known archaeological location situated at N66.6, W13.12, on the slopes of In Silico Valley (Randomness County). It was extensively excavated from April 1st, 1969 (2 am) to April 1st, 1969 (3 am) by Professor Sauvignon & his team. Their efforts led to the identification of 5+1 stratigraphic units (=6). Intensive post-excavation analyses were carried out the next day, despite the difficult conditions faced by the team of experts. Refits were meticulously sought out amongst fragments of glass bottles, which excited the archaeologists as they looked surprisingly similar to the modern bottles they had just enjoyed the day before, suggesting long-term persistence of artefact shape and consumption habits.

However, on this very hard day and on the edge of such a ground-breaking discovery, saving the archaeologists' energy was necessary. Therefore, Prof. Sauvignon ~~lazily~~ timingly, and wisely decided to apply the [TSAR](https://doi.org/10.21105/joss.04335) method, using the _archeofrag.gui_ software to automate and speed up its application.

-   Gathering his team together, he claimed, as was his custom to: 'look at it before drinking it!'. Accordingly, the team started with data **visualisation**, noting with much enthusiasm that the beautiful  bottle-green graph the emerged with its two huge connected components looked promising.
-   Knowing Sauvignon's passion for stratigraphy, without wasting a second, his most devoted student brought him the results of _cohesion_ measurements he made, using **layer** as a spatial variable. The old professor pretended not to be excited and, although he noticed the very strange zero value returned for Layer 2 and the surprisingly high cohesion of Layer 5, he only mumbled, 'Well, I'm sure there is some mixing here! Have you ever heard of taphonomy?!'.
-   Suddenly willing to demonstrate (once again) his superior archaeological flair to his team, Prof. Sauvignon required a comparative tanglegram to be drawn immediately to detect stratigraphic anomalies. As usual, the team praised his sharp intuition: those dendrograms revealed the **abnormal ordering** of Layers 1, 2, and 3! 'What a mess!' shouted Sauvignon, realising that the **ranking of spatial units by cohesion** proved weak archaeological support for Layers 2 and 3 whereas Layer 1 was more solid.
-   More intrigued than ever, the scientists examined in more detail the pairwise comparisons of _cohesion_ and _admixture_ values. But how to interpret them? Sauvignon put his hand in one of the manifold pockets of his trousers.  After a while, he bandished a crinkled and dirty piece of paper featuring some diagrams he got from an [obscure scientific article](https://doi.org/10.1016/j.jas.2021.105501). 'This is our Rosetta stone,' he claimed proudly, before starting to interpret the numerical values:
    - Layers 1 and 2 feature an average difference between **cohesion** values and a **low** but non-null admixture, making it difficult to say anything more about possible formation scenarios. 
    - Layers 2 and 3 presented a rather **low** difference between **cohesion** values and a **low admixture** value as well, suggesting transport of fragments between two units.
    - Layers 1 and 3 showed a **very small** difference between *cohesion* values and a **high admixture** value, suggesting the movement of fragments within a single initial unit (i.e. Layer 1+3)... contradicting the previous result!
    - Results for Layers 4 and 5 were similar to those for Layers 1 and 2.
    - Layers 5 and 6 had **significantly** different **cohesion** values and a **low** but non-null **admixture** value, suggesting the displacement of fragments from one certain unit (from Layer 5 to an uncertain Layer 6).
-   At this point, for such an clever archaeologist as Sauvignon was, it became obvious that some of the six spatial units should be merged. But which one? Eager to know more, he himself ran the **spatial units optimisation** function.
    -   At first he discovered that merging Layers 1 and 2, 3 and 4, and 5 and 6, respectively, resulted in a more distinct series of spatial units. And that's what he did.
    - But Sauvignon was that sort of man led by insatiable curiosity, so he ran it a second time, which revealed that the sets of layers '1+2' and '3+4' should also be merged! And that's what he did.
-   All this was good and the observed sequence started to make more sense. However, the mystery of its formation process remained in 'total darkness' (Sauvignon's words). Addressing his team, still amazed by the mergedresults, he was about to ask for _something_ when the last sleeping team member suddenly awoke, and, interrupting the venerable Professor, shamefully admitted that he mixed up the bags for Layers 1 & 2. All the calculations had to be redone! With the **'corrected layer' variable** this time! ... because stratigraphic divisions are never '[data given by the field](https://shs.hal.science/halshs-04234326v1/document)'! Obviously bored, Sauvignon decided it was high time for his fifth cup of coffee of the day, while he waited for the results.
-   Hopefully, the mixing proved to have no consequence. The investigations into the site formation could be resumed. While they were still plunged into confusion, Sauvignon declared that there was no other alternative than invoking the method feared by his most estimed colleagues: **simulations**. Only simulation would help understanding the still puzzling formation of the site. So they did, under Sauvignon's guidance, who urged them to simulate the past '_From (a moment in) the Alteration phase to the Excavation event_', and nothing more (considering how weak and tired their good old computer was, the last they had for this field campaign). All scenarios were tested in a computational frenzy, namely two or one deposition events with the transport of material:
    -   between Layers '1+2+3+4' and Layers '5+6',
    -   from Layers '1+2+3+4' to Layers '5+6',
    -   from Layers '5+6' to Layers '1+2+3+4'.

The answer they got was astonishing. All simulated results converged, clearly suggesting a **single** depositional event, independent of the tested conditions. Everything became crystal clear, and Prof. Sauvignon shouted his famously loud 'EUREKA!': the alleged cultural layers rich in glass bottles were actually part of the same depositional event, which he dated exactly to... yesterday! Distinguishing them was totally irrelevant, not resulting from suspicious post-depositional processes, but from his colleagues' tendency to hallucinate subtle sedimentary differences when excavating after partying...the night before!
        
And that's how, based on these breathtaking results subsequently reproduced using _R programming code_, Prof. Sauvignon famously gave the site its name that is known today by all archaeologists as the Rubbish Site.

               ")
      )
    }
  })
  
  output$rubish.seed.button <-  renderUI({
    req(input$use_example)
    if(input$use_example == "Rubish Site *"){
      actionButton("rubish.seed", "Generate another Rubish site!")
    }
  }) 
  
  # COHESION ANALYSIS-----
  # 1) Measurements ----
  #  UI elements ----
  
  output$stats.title <- renderUI({
    req(graph.selected())
    
    title <- "<h2>Statistics by pair of spatial units</h2>"
    if(length(unique(igraph::V(graph.selected())$spatial.variable)) == 1){
      title <- "<h2>Statistics for a single spatial unit</h2>"
    }
    HTML(title)
  }) 
  
  
    make.stat.table <- function(g, subset.variable, morpho.variable, x.variable, y.variable, z.variable){
      g.stats <- list(balance = NA, components.balance = NA)
      
      only.one.spatial.value <- length(unique(igraph::V(g)$spatial.variable)) == 1
      
      if(igraph::gorder(g) > 6 & igraph::gsize(g) > 2){
        g.stats <- archeofrag::frag.get.parameters(g, layer.attr = "spatial.variable", verbose = FALSE)
      } else{ return() }
      
      cohesion <- archeofrag::frag.layers.cohesion(g, "spatial.variable",
                                                   morpho.variable,
                                                   x.variable,
                                                   y.variable,
                                                   z.variable,
                                                   verbose = FALSE)
      cohesion <- round(cohesion, 2)
      
      cohesion.diff <- sort(cohesion)
      cohesion.diff <- round(cohesion.diff[2] - cohesion.diff[1], 2)
      
      cohesion.single <- NA
      subsets.names <- NA
      sp.units.names <- "Full graph"
      
      
      if(only.one.spatial.value){
        cohesion.single <- cohesion
        cohesion.diff <- NA
        cohesion <- NA
        if(subset.variable != "-"){
          subsets.names <- g$subset.name
          sp.units.names <- NA
        } 
      } else {
        sp.units.names <- paste(sort(unique(igraph::V(g)$spatial.variable)), collapse=" / ")
      }
      
      stats.df <- data.frame(
        "Spatial units" = sp.units.names,
        "Subset" = subsets.names,
        "N. Groups" =  as.integer(igraph::components(g)$no),
        "N. Fragments" = as.integer(igraph::gorder(g)),
        "N. Relations" = as.integer(igraph::gsize(g)),
        "Frag. Balance" = g.stats$balance,
        "Objects Balance" = g.stats$components.balance,
        "Cohesion" = cohesion.single,
        "Cohesion 1st unit" = cohesion[1],
        "Cohesion 2nd unit" = cohesion[2],
        "Cohesion diff" = cohesion.diff,
        "Admixture" =  round(archeofrag::frag.layers.admixture(g, "spatial.variable",
                                                               morpho.variable,
                                                               x.variable,
                                                               y.variable,
                                                               z.variable,
                                                               verbose = FALSE), 3)
      )
      if(only.one.spatial.value){
        stats.df <- stats.df[, ! apply(stats.df, 2, is.na)]
      } else{
        stats.df <- stats.df[ , ! names(stats.df) %in% c("Subset", "Cohesion")]
      }
      stats.df
    }
  
    
    
  stats.table <- reactive({    # stats table ----
    req(graph.list(), input$morpho.variable)
    g.list <- graph.list()
    
    showNotification(HTML("<b>Computing... please wait.</b>"), id = "waiting.msg", duration = NULL, type = "message") # see 'removeNotification' below
    
    if(input$parallelize){
      df <- foreach::foreach(g = g.list, 
                             subset.var = rep(input$subset.variable, length(g.list)),
                             morpho.var = rep(input$morpho.variable, length(g.list)),
                             x.var = rep(input$x.variable, length(g.list)),
                             y.var = rep(input$y.variable, length(g.list)),
                             z.var = rep(input$z.variable, length(g.list)),
                             .combine = "rbind", .errorhandling = "remove") %dopar% {
                               make.stat.table(g, 
                                               subset.var, 
                                               morpho.var,
                                               x.var,
                                               y.var,
                                               z.var) }
    } else{
      df <- sapply(g.list, function(g) make.stat.table(g, input$subset.variable))
      df <- data.frame(t(df))
      df[, seq(2, ncol(df))] <- apply(df[, seq(2, ncol(df))], 2, as.numeric)
      df[, 1] <- as.character(df[, 1])
    }
    colnames(df) <- gsub("\\.\\.", " ", colnames(df))
    
    removeNotification("waiting.msg")
    
    df
  })
  
  
  output$weightingWarning <- renderUI({
    req(graph.complete())
    
    g <- graph.complete()
    
    only.one.spatial.value <- length(unique(igraph::V(g)$spatial.variable)) == 1
    optional.weightings.are.used <- any(c(input$morpho.variable, input$x.variable, input$y.variable, input$z.variable) != "-")
    
    if(only.one.spatial.value & optional.weightings.are.used) {
      "NB: There is only 1 spatial unit under study, optional weightings are not used."
    }
  })
  
  
  output$resultsTab <- DT::renderDT({ 
    req(stats.table)
    DT::datatable(stats.table(), rownames = FALSE, escape = FALSE, style = "default", selection = 'none',
                  options = list(dom = 'tp'))
  })
  
  output$download.measurements.tab <- downloadHandler(
    filename = paste0("archeofrag-measurements-", spatial.variable(), ".csv"),
    content = function(file) {
      write.csv(stats.table(), file, row.names = TRUE)
    }
  )
  # spatial units ranking ----
  output$unit.ranks <- renderTable({
    req(spatial.variable)
    stats.tab <- stats.table()
    
    if(spatial.variable() == "-") return()
    if(nrow(stats.tab) == 1) return()
    
    rownames(stats.tab) <- stats.tab[, 1]
    stats.tab <- stats.tab[, c(7, 8)]
    
    archeofrag::frag.cohesion.ranking(stats.tab, add.math.signs = TRUE)
    
  }, rownames=TRUE, align="r")
  
  
  
  dissimilarityTab <- reactive({  # dissimilarity table ----
    req(stats.table, graph.data3, spatial.variable())
    
    if(spatial.variable() == "-" | nrow(stats.table()) == 1) return()
    
    stats.table <- stats.table()
    
    stats.table$unit1 <- gsub("(.*) / .*", "\\1", stats.table[, 1])
    stats.table$unit2 <- gsub("^.* / (.*$)", "\\1", stats.table[, 1])
    
    pairs <- sort(unique(c(stats.table$unit1, stats.table$unit2)))
    pairs <- utils::combn(pairs, 2)
    pairs <- t(as.data.frame(pairs))
    pairs <- rbind(pairs, pairs[, c(2, 1)])
    
    colnames(pairs) <- c("unit1", "unit2")
    pairs <- merge(pairs,
                   stats.table[, c("Admixture", "unit1", "unit2")], 
                   by = c("unit1", "unit2"), all.x = TRUE)
    
    if(input$normalise.diss){
      pairs$Admixture <- ( pairs$Admixture - min(pairs$Admixture, na.rm = TRUE)) / 
        (max(pairs$Admixture, na.rm = TRUE) - min(pairs$Admixture, na.rm = TRUE))
    }
    
    diss <- stats::reshape(pairs, timevar = "unit1", idvar = "unit2",  v.names = "Admixture", direction = "wide")
    diss <- as.matrix(diss)
    colnames(diss) <- gsub("^Admixture.", "", colnames(diss))
    rownames(diss) <- diss[, 1]
    diss <- diss[, -1]
    diss <- diss[ order(rownames(diss)), order(colnames(diss))]
    diss <- apply(diss, 2,  as.numeric)
    rownames(diss) <- colnames(diss)
    
    diag(diss) <- 1
    diss[is.na(diss)] <- 0
    diss[upper.tri(diss)] <- NA
    1 - diss
  })
  
  
  output$dissimilarityTab <- renderTable({ 
    req(dissimilarityTab)
    dissimilarityTab()
  }, rownames = TRUE, colnames = TRUE, na = "-")
  
  
  output$download.dissimilarityTab <- downloadHandler(
    filename = paste0("archeofrag-dissimilarity-", spatial.variable(), ".csv"),
    content = function(file) {
      write.csv(dissimilarityTab(), file, row.names = TRUE)
    }
  )
  
  
  # tanglegram ----
  
  clustering.method.names <- c("UPGMA" = "average", "WPGMA" = "mcquitty", "Single linkage" = "single", "Complete linkage" = "complete",  Ward = "ward.D2")
  
  expected.dendrogram <- reactive({
    req(dissimilarityTab)
    expected.dissimilarityTab <- dissimilarityTab()
    expected.dissimilarityTab[ lower.tri(expected.dissimilarityTab, diag = FALSE) ] <- 1
    diag(expected.dissimilarityTab) <- 0
    
    expected.dissimilarityTab <- stats::as.dist(expected.dissimilarityTab)
    
    stats::as.dendrogram(stats::hclust(expected.dissimilarityTab, method = "average"))
  })
  
  
  observed.dendrograms <- reactive({
    req(dissimilarityTab())
    
    observed.dissimilarityTab <- dissimilarityTab()
    observed.dissimilarityTab <- stats::as.dist(observed.dissimilarityTab)
    
    # compute clusterings and dendrograms: 
    dendrograms.list <- lapply(clustering.method.names, function(method)  
      stats::as.dendrogram(stats::hclust(observed.dissimilarityTab, method = method)))
    
    names(dendrograms.list) <- clustering.method.names
    dendrograms.list
  })
  
  
  selected.clustering.method.name <- reactive({
    names(clustering.method.names)[clustering.method.names == input$clustmethod]
  })
  
  
  clustering.stats.df <- reactive({
    req(observed.dendrograms(), expected.dendrogram(), dissimilarityTab())
    
    observed.dendrograms <- observed.dendrograms()
    expected.dendrogram <-  expected.dendrogram()
    
    # compute entanglement:
    entanglement.values <- sapply(seq_len(length(clustering.method.names)), function(x) 
      dendextend::entanglement(sort(observed.dendrograms[[x]]), sort(expected.dendrogram)))
    entanglement.values <- round(entanglement.values, 2)
    
    # turn dissimilarity tab into distance tab
    observed.dissimilarityTab <- dissimilarityTab()
    observed.dissimilarityTab <- stats::as.dist(observed.dissimilarityTab)
    
    # compute cophenetic correlations:
    cophenetic.cor.values <- sapply(seq_len(length(clustering.method.names)), function(x) 
      stats::cor(observed.dissimilarityTab, stats::cophenetic(stats::as.hclust(observed.dendrograms[[x]]))))
    cophenetic.cor.values <- round(cophenetic.cor.values, 2)
    
    # compute Baker's Gamma  correlations:
    bakers.cor.values <- sapply(seq_len(length(clustering.method.names)), function(x) 
      dendextend::cor_bakers_gamma(expected.dendrogram, observed.dendrograms[[x]]))
    bakers.cor.values <- round(bakers.cor.values, 2)
    
    # output table
    stats.df <- data.frame("Method" = names(clustering.method.names),
                           "Cophenetic correlation" = cophenetic.cor.values,
                           "Entanglement" =  entanglement.values, 
                           "Baker's Gamma correlation" = bakers.cor.values,
                           check.names = FALSE)
    stats.df[order(stats.df$Entanglement, decreasing = FALSE), ]
  })
  
  output$clustering.stats <- renderDT({
    
    tab <- clustering.stats.df()
    
    sketch <-  "<table class='display'>
                  <thead>
                    <tr>
                      <th rowspan=2> Method</th>
                      <th>Observed tree</th>
                      <th colspan=2> Observed and expected trees</th>
                    </tr>
                    <tr>
                      <th>Cophenetic correlation</th>
                      <th>Entanglement</th>
                      <th>Baker's Gamma correlation</th>
                    </tr>
                  </thead>
                </table>"
    
    
    
    DT::datatable(tab, container = sketch, rownames = FALSE, style = "default", selection = 'none', options = list(dom = 't'))
  })
  
  
  output$admix.clustering.selector <- renderUI({
    clustering.method.options <- clustering.method.names
    selectInput("clustmethod", "Clustering method", choices = clustering.method.options)
  })  
  
  
  selected.tanglegrams <- reactive({
    req(observed.dendrograms(), expected.dendrogram(), input$clustmethod)
    
    observed.dendrograms <- observed.dendrograms()
    expected.dendrogram <- expected.dendrogram()
    
    list(observed.dendrograms[ names(observed.dendrograms) == input$clustmethod ][[1]],
         expected.dendrogram)
  })
  
  
  output$tanglegram.plot <- renderPlot({
    req(selected.tanglegrams())
    
    clustering.stats.df <- clustering.stats.df()
    idx <- clustering.stats.df[, 1] == names(clustering.method.names)[which(clustering.method.names == input$clustmethod)]
    
    dendextend::tanglegram(selected.tanglegrams()[[1]], selected.tanglegrams()[[2]],
                           sort = TRUE,
                           main = toupper(spatial.variable()),
                           margin_bottom = 11, margin_inner = 12,
                           lab.cex = 1.4, cex_main = 1.6, cex_sub = 1,
                           main_left = "Observed", main_right = "Expected",
                           common_subtrees_color_branches = TRUE,
                           common_subtrees_color_lines = T,
                           highlight_branches_lwd = FALSE, 
                           highlight_distinct_edges = FALSE)
    graphics::mtext(paste0("\n\n\n",
                           "Dissimilarity: 1 - admixture",
                           "\n",
                           "Clustering method: ", selected.clustering.method.name(),
                           "\n",
                           "Cophenetic correlation: ", clustering.stats.df[idx, ]$"Cophenetic correlation",
                           "\n",
                           "Entanglement value: ", clustering.stats.df[idx, ]$Entanglement,
                           "\n",
                           "Baker correlation: ", clustering.stats.df[idx, ]$"Baker's Gamma correlation"
    ), side =  1)
  })
  
  
  output$tanglegram.download <- downloadHandler(
    filename = paste0("archeofrag-dissimilarity-tanglegram-", spatial.variable(), "-",  selected.clustering.method.name(), ".svg"),
    content = function(file) {
      clustering.stats.df <- clustering.stats.df()
      idx <- clustering.stats.df[, 1] == names(clustering.method.names)[which(clustering.method.names == input$clustmethod)]
      grDevices::svg(file,  width = 10)
      dendextend::tanglegram(selected.tanglegrams()[[1]], selected.tanglegrams()[[2]],
                             sort = TRUE,
                             main = toupper(spatial.variable()),
                             margin_bottom = 11, margin_inner = 12,
                             lab.cex = 1.4, cex_main = 1.6, cex_sub = 1,
                             main_left = "Observed", main_right = "Expected",
                             highlight_branches_lwd = FALSE, highlight_distinct_edges = FALSE)
      mtext(paste0("\n\n\n",
                   "Dissimilarity: 1 - admixture",
                   "\n",
                   "Clustering method: ", selected.clustering.method.name(),
                   "\n",
                   "Cophenetic correlation: ", clustering.stats.df[idx, ]$"Cophenetic correlation",
                   "\n",
                   "Entanglement value: ", clustering.stats.df[idx, ]$Entanglement,
                   "\n",
                   "Baker correlation: ", clustering.stats.df[idx, ]$"Baker's Gamma correlation"
      ), side =  1)
      grDevices::dev.off()
    }
  )
  
  output$tanglegram.download.button <- renderUI({
    downloadButton("tanglegram.download", "Download as SVG")
  })
  
  
  # 2) Robustness -----
  
  robustness.obs.cohesion <- reactive({
    req(graph.selected())
    g <- graph.selected()
    
    if(spatial.variable() == "-") return()
    if(length(unique(igraph::V(g)$spatial.variable)) <= 1) return()
    
    g <- frag.edges.weighting(g, "spatial.variable")    
    frag.layers.cohesion(g, "spatial.variable")
  })
  
  ## presentation text -----
  output$robustness.txt <- renderText({
    req(robustness.obs.cohesion())
    
    robustness.obs.cohesion <- round(robustness.obs.cohesion(), 2)
    
    sp.units <- sort(unique(igraph::V(graph.selected())$spatial.variable))
    
    paste("Considering the selected pair of spatial units from the <b>", spatial.variable(), "</b> variable,",
          "the cohesion values measured for archaeologically observed data are:
          <ul>
              <li>", robustness.obs.cohesion[1], 
          "for <font color=YellowGreen><b>", sp.units[1], "</b></font></li>",
          "<li>", robustness.obs.cohesion[2], 
          "for <font color=Purple><b>",       sp.units[2], "</b></font></li>",
          "</ul>"
    )  
  })
  
  exec.robustness <- function(g, edges.to.remove){
    g <- igraph::delete_edges(g, sample(seq_len(igraph::gsize(g)), edges.to.remove, replace=FALSE))
    igraph::delete_vertices(g, igraph::degree(g) == 0)
  }
  
  
  ## generate random numbers -----
  observe({
    req(input$robustnessReplications, input$robustnessSeed)
    
    edges.to.remove.perc <- seq(input$robustnessRange[1],
                                input$robustnessRange[2], by = input$robustnessStep) / 100
    my.seed <- as.integer(input$robustnessSeed)
    if(is.na(input$robustnessSeed)){
      my.seed <- sample(seq_len(1000), 1)
    }
    rng.robustness(rngtools::RNGseq(length(edges.to.remove.perc) * input$robustnessReplications,
                                    seed = my.seed))
  })
  
  ## run robustness ####
  observeEvent(input$goRobustness, { 
    req(input$robustnessReplications, input$robustnessRange, graph.selected())
    
    g <- graph.selected()
    rng.robustness <- rng.robustness()
    
    if(length(unique(V(g)$spatial.variable)) == 1){
      showNotification("Select a spatial variable and a pair of spatial units.",
                       duration = 10, type = "warning")
      return()
    }
    
    
    if( (input$robustnessRange[2] - input$robustnessRange[1]) / input$robustnessStep < 1){
      showNotification(HTML("Increase the <b>range values</b> or decrease the <b>step value</b>."),
                       duration = 5, type = "warning")
      return()
    }
    
    
    start.time <- Sys.time()  # save start time
    showNotification(HTML("<b>Computing... please wait.</b>"), id = "waiting.msg", duration = NULL, type = "message") # see 'removeNotification' below
    
    if(input$robustnessReplications < 30 | input$robustnessReplications > 1000) {
      showNotification("The number of replication must be in [30, 1000].", type="warning")
      return()
    }
    
    edges.to.remove.perc <- seq(input$robustnessRange[1],
                                input$robustnessRange[2], by = input$robustnessStep) / 100
    
    # if the use doesn't set up a seed, change it:
    if(is.na(input$robustnessSeed)){
      my.seed <- sample(seq_len(100), 1)
      rng.robustness <- rngtools::RNGseq(length(edges.to.remove.perc) * input$robustnessReplications,
                                         seed = my.seed)
    }
    
    if(input$parallelize){
      doParallel::registerDoParallel()
      res <- foreach::foreach(i = seq_len(length(edges.to.remove.perc)), .combine='rbind') %:%
        foreach::foreach(replications = seq_len(input$robustnessReplications),
                         random.seed = rng.robustness[(i - 1) * input$robustnessReplications + seq_len(input$robustnessReplications)],
                         .combine = "rbind", .errorhandling = "remove") %dopar%{
                           rngtools::setRNG(random.seed)
                           
                           g.sub <- exec.robustness(g, ceiling(igraph::gsize(g) * edges.to.remove.perc[i]))
                           g.sub <- archeofrag::frag.edges.weighting(g.sub, "spatial.variable")
                           c(edges.to.remove.perc[i], archeofrag::frag.layers.cohesion(g.sub, "spatial.variable"))
                         }
    } else { # serial execution
      idx <- 1
      res <- foreach::foreach(edges.to.remove = edges.to.remove.perc, .combine='rbind') %:%
        foreach::foreach(replications = seq_len(input$robustnessReplications),
                         .combine = "rbind", .errorhandling = "remove") %do%{
                           rngtools::setRNG(rng.robustness[[idx]])
                           idx <- idx + 1
                           g.sub <- exec.robustness(g, ceiling(igraph::gsize(g) * edges.to.remove))
                           g.sub <- archeofrag::frag.edges.weighting(g.sub, "spatial.variable")
                           c(edges.to.remove, archeofrag::frag.layers.cohesion(g.sub, "spatial.variable"))
                         }
    }
    exec.time <- Sys.time() - start.time
    exec.time <- paste(round(as.numeric(exec.time), 0), units(exec.time))
    robustness.exec.time(exec.time)
    removeNotification("waiting.msg")
    
    sp.units <- sort(unique(V(g)$spatial.variable))
    res <- rbind(data.frame("perc" = res[, 1],
                            "cohesion" = res[, 2], 
                            "spatial.unit" = sp.units[1]),
                 data.frame("perc" = res[, 1], 
                            "cohesion" = res[, 3], 
                            "spatial.unit" =  sp.units[2])
    )
    robustness.res(res)
  })
  
  
  observeEvent(input$goRobustness, {
    req(robustness.res())
    
    robustness.res <- robustness.res()
    if(is.null(robustness.res)) return()
    
    robustness.obs.cohesion <- robustness.obs.cohesion()
    
    
    boxplot <- ggplot2::ggplot(robustness.res, 
                               ggplot2::aes(x = factor(paste0(sprintf("%02s", .data[["perc"]] * 100), "%")),
                                            y = .data[["cohesion"]], 
                                            fill = .data[["spatial.unit"]],
                               )) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_boxplot(show.legend = TRUE, linewidth=.3, size=.7, shape=21,
                            position="nudge", alpha = .8) +
      ggplot2::geom_hline(yintercept = robustness.obs.cohesion[1], color = "red", linetype = 2) +
      ggplot2::geom_hline(yintercept = robustness.obs.cohesion[2], color = "red", linetype = 3) +
      ggplot2::scale_fill_manual("Spatial units", values = c("yellowgreen", "purple")) +
      ggplot2::xlab("% of deleted connection relationships") +
      ggplot2::ggtitle(paste0("Robustness analysis of cohesion measurements for: ",
                              spatial.variable(), ", ",
                              names(graph.list())[as.integer(input$units.pair)]))
    
    robustness.boxplot(boxplot)
    
    
    if(length(unique(robustness.res$perc)) > 11){
      robustness.densplot(NULL)
      return()
    }
    
    robustness.res <- robustness.res[ which(robustness.res$perc != 0), ]
    
    robustness.obs.cohesion2 <- data.frame(sort(unique(robustness.res$spatial.unit)), 
                                           t(robustness.obs.cohesion))
    colnames(robustness.obs.cohesion2) <- c("spatial.unit", "cohesion")
    
    densplot <- ggplot2::ggplot(robustness.res, 
                                ggplot2::aes(fill = factor(paste0(sprintf("%02s", .data[["perc"]] * 100), "%")),
                                             x = .data[["cohesion"]], 
                                )) +
      ggplot2::theme_light(base_size = 12) +
      geom_density(alpha=.5) +
      ggplot2::geom_vline(data = robustness.obs.cohesion2, aes(xintercept = cohesion), color="red") +
      facet_wrap(~spatial.unit, ncol=1, scales="free_x") +
      ggplot2::scale_fill_viridis_d("% of deleted connection relationships:") +
      ggplot2::ylab("Cohesion") +
      ggplot2::ggtitle(paste0("Robustness analysis of cohesion measurements for: ",
                              spatial.variable(), ", ",
                              names(graph.list())[as.integer(input$units.pair)])) +
      ggplot2::theme(legend.position = "bottom", legend.direction = "horizontal") +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1))
    
    robustness.densplot(densplot)
  })
  
  
  ## plot robustness ----
  output$robustness.boxplot <- renderPlot({ robustness.boxplot() })
  output$robustness.densplot <- renderPlot({ robustness.densplot() })
  
  
  output$robustness.boxplot.download <- downloadHandler(
    filename = paste0("archeofrag-robustness-boxplot-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = robustness.boxplot(), device = "svg", width=10, height=5, pointsize = 14)
    }
  )
  
  output$robustness.boxplot.download.button <- renderUI({
    if(is.null(robustness.boxplot())) return()
    downloadButton("robustness.boxplot.download", "as SVG") 
  })
  
  
  
  output$robustness.densplot.download <- downloadHandler(
    filename = paste0("archeofrag-robustness-density-plot-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = robustness.densplot(), device = "svg", width=10, height=5, pointsize = 14)
    }
  )
  
  output$robustness.densplot.download.button <- renderUI({
    if(is.null(robustness.densplot())) return()
    downloadButton("robustness.densplot.download", "as SVG") 
  })
  
  
  ## dl robustness table ----
  output$robustness.res.download <- downloadHandler(
    filename =  paste0("archeofrag-robustness-", spatial.variable(), "-",
                       gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".csv"),
    content = function(file) {
      utils::write.csv(robustness.res(), file, row.names = FALSE)
    }
  )
  
  output$robustness.res.download.button <- renderUI({
    if(is.null(robustness.boxplot())) return()
    downloadButton("robustness.res.download", "as CSV") 
  })
  
  
  ## robustness result text ----
  robustnessText <- eventReactive(input$goRobustness, {
    req(robustness.res)
    
    if(is.null(robustness.res())) return()
    
    range.start <- input$robustnessRange[1]
    if(range.start == 0) range.start <- 1
    
    sens.graph.nr <- seq(range.start, 
                         input$robustnessRange[2],
                         by = input$robustnessStep)
    sens.graph.nr <- length(sens.graph.nr) * input$robustnessReplications
    
    paste0("<b>Computation results:</b> ", sens.graph.nr, " graphs and cohesion measures computed in ",
           robustness.exec.time(), ".<br>")
  })
  
  output$robustnessText <- renderText({robustnessText()})
  
  # SIMULATION ####
  
  # Function to execute the simulation and retrieve some measures:
  exec.simulation  <- function(initial.layers, n.components, vertices, edges.nr,
                               balance, components.balance, disturbance,
                               aggreg.factor, planar, 
                               asymmetric.transport.from, asymmetric.balance.adjust,
                               edge.loss, vertice.loss){
    
    g <- archeofrag::frag.simul.process(initial.layers, n.components, vertices, 
                                        edges = edges.nr,
                                        balance = balance, 
                                        components.balance = components.balance, 
                                        disturbance = disturbance,
                                        aggreg.factor = aggreg.factor,
                                        planar = planar, 
                                        asymmetric.transport.from,
                                        asymmetric.balance.adjustment = asymmetric.balance.adjust)
    
    if(edge.loss != 0){
      g <- archeofrag::frag.observer.failure(g, likelihood = edge.loss / 100, remove.vertices=TRUE)[[1]]
    }
    if(vertice.loss != 0){
      n.frag.to.remove <- round((vertice.loss / 100) * igraph::gorder(g), 0)
      g <- archeofrag::frag.graph.reduce(g, n.frag.to.remove = n.frag.to.remove, conserve.objects.nr=FALSE)
    }
    
    data.frame(
      "admixture" = round(archeofrag::frag.layers.admixture(g, "layer", verbose = FALSE), 3),
      "cohes" = rbind(archeofrag::frag.layers.cohesion(g, "layer", verbose = FALSE)),
      "n.objects" = as.integer(igraph::components(g)$no),
      "e.obs" = igraph::gsize(g),
      "v.obs" = igraph::gorder(g),
      "balance.obs" = table(igraph::V(g)$layer)[1] / igraph::gorder(g),
      "weights.sum" = sum(igraph::E(g)$weight),
      "weights.median" = stats::median(igraph::E(g)$weight),
      "weights.sd" = stats::mad(igraph::E(g)$weight)
    )    
  }
  
  
  ## generate random numbers -----
  observe({
    req(input$replications, input$simulSeed)
    
    seed.simul <- as.integer(input$simulSeed)
    if(is.na(input$simulSeed)){
      seed.simul <- sample(seq_len(100), 1)
    }
    rng.simul(rngtools::RNGseq(input$replications * 2, seed = seed.simul))
  })
  
  
  hypotheses <- eventReactive(input$goButton, { # run simulation ####
    
    req(input$replications)
    req(graph.selected())
    graph <- graph.selected()
    rng.simul <- rng.simul()
    
    removeNotification("waiting.msg")
    removeNotification("no.solution")
    removeNotification("no.simul.results1")
    removeNotification("no.simul.results2")
    
    if(input$replications < 30 | input$replications > 1000) {
      showNotification("The number of replication must be in [30, 1000].", type="warning")
      return(NULL)
    }
    
    start.time <- Sys.time()  # save start time
    
    showNotification(HTML("<b>Computing... please wait.</b>"), id = "waiting.msg", duration = NULL, type = "message") # see 'removeNotification' below
    
    asymmetric <- input$asymmetric
    asymmetric.balance.adjust <- TRUE
    if(asymmetric == "none"){
      asymmetric <- 0
      asymmetric.balance.adjust <- FALSE
    }
    
    params <- list("n.components" = input$n.components,
                   "n.final.fragments" = input$n.final.fragments,  
                   "balance" = input$balance,
                   "components.balance" = input$components.balance,
                   "disturbance" = input$disturbance,
                   "aggreg.factor" = input$aggreg.factor,
                   "planar" = input$planar,
                   "edge.loss" = input$edge.loss,
                   "vertice.loss" = input$vertice.loss)
    
    # if the user doesn't set up a seed, change it:
    if(is.na(input$simulSeed)){
      seed.simul <- sample(seq_len(1000), 1)
      rng.simul(rngtools::RNGseq(input$replications * 2, seed = seed.simul))
    }
    
    edges.val <- Inf
    if(input$edge.constraint){
      edges.val <- input$n.final.edges
      edges.mod <- round(input$n.final.edges * (input$n.final.edges.tolerance / 100))
      edges.val <- seq(edges.val - edges.mod, edges.val + edges.mod, 1)
    }
    
    if(input$parallelize){
      hypothese1.res <- foreach::foreach(i = seq_len(input$replications),
                                         .combine = "rbind",
                                         .errorhandling = "remove") %dopar%{
                                           rngtools::setRNG(rng.simul()[[i]])
                                           exec.simulation(initial.layers = 1,
                                                           n.components = params$n.components,
                                                           vertices = params$n.final.fragments, 
                                                           edges.nr = sample(c(edges.val, edges.val), 1),
                                                           balance = params$balance,
                                                           components.balance = params$components.balance,
                                                           disturbance = params$disturbance,
                                                           aggreg.factor = params$aggreg.factor,
                                                           planar = params$planar,
                                                           asymmetric.transport.from = asymmetric,
                                                           asymmetric.balance.adjust = asymmetric.balance.adjust,
                                                           edge.loss = params$edge.loss,
                                                           vertice.loss = params$vertice.loss)
                                         }
      
      hypothese2.res <- foreach::foreach(i = seq_len(input$replications),
                                         .combine = "rbind",
                                         .errorhandling = "remove") %dopar%{
                                           rngtools::setRNG(rng.simul()[[i + input$replications]])
                                           exec.simulation(initial.layers = 2,
                                                           n.components = params$n.components,
                                                           vertices = params$n.final.fragments,
                                                           edges = sample(c(edges.val, edges.val), 1),
                                                           balance = params$balance,
                                                           components.balance = params$components.balance,
                                                           disturbance = params$disturbance,
                                                           aggreg.factor = params$aggreg.factor,
                                                           planar = params$planar,
                                                           asymmetric.transport.from = asymmetric,
                                                           asymmetric.balance.adjus = asymmetric.balance.adjust,
                                                           edge.loss = params$edge.loss,
                                                           vertice.loss = params$vertice.loss)
                                         }
      
    } else {
      idx <- 1
      hypothese1.res <- foreach::foreach(i = seq_len(input$replications),  .combine = "rbind",
                                         .errorhandling = "remove") %do%{
                                           rngtools::setRNG(rng.simul()[[idx]])
                                           idx <- idx + 1
                                           exec.simulation(initial.layers = 1,
                                                           n.components = params$n.components,
                                                           vertices = params$n.final.fragments,  
                                                           edges.nr=sample(c(edges.val, edges.val), 1),
                                                           balance = params$balance,
                                                           components.balance = params$components.balance,
                                                           disturbance = params$disturbance,
                                                           aggreg.factor = params$aggreg.factor,
                                                           planar = params$planar,
                                                           asymmetric.transport.from = asymmetric,
                                                           asymmetric.balance.adjust = asymmetric.balance.adjust,
                                                           edge.loss = params$edge.loss,
                                                           vertice.loss = params$vertice.loss)
                                         }
      
      hypothese2.res <- foreach::foreach(i = seq_len(input$replications), .combine = "rbind",
                                         .errorhandling = "remove") %do%{
                                           rngtools::setRNG(rng.simul()[[idx]])
                                           idx <- idx + 1
                                           exec.simulation(initial.layers = 2,
                                                           n.components = params$n.components,
                                                           vertices = params$n.final.fragments,  
                                                           edges.nr=sample(c(edges.val, edges.val), 1),
                                                           balance = params$balance,
                                                           components.balance = params$components.balance,
                                                           disturbance = params$disturbance,
                                                           aggreg.factor = params$aggreg.factor,
                                                           planar = params$planar,
                                                           asymmetric.transport.from = asymmetric,
                                                           asymmetric.balance.adjust = asymmetric.balance.adjust,
                                                           edge.loss = params$edge.loss,
                                                           vertice.loss = params$vertice.loss)
                                         }
    } # end else
    
    if(is.null(hypothese1.res) & is.null(hypothese2.res)){
      removeNotification("waiting.msg")
      showNotification("No solution found for those parameters.", duration = 12, id="no.solution")
      return(NULL)
    }
    
    no.h1.res <- TRUE
    if( ! is.null(hypothese1.res)){
      no.h1.res <- nrow(hypothese1.res[complete.cases(hypothese1.res),]) < 30
    }
    no.h2.res <- TRUE
    if( ! is.null(hypothese2.res)){
      no.h2.res <- nrow(hypothese2.res[complete.cases(hypothese2.res),]) < 30
    } 
    
    removeNotification("waiting.msg")
    
    if(no.h1.res & no.h2.res){
      showNotification("Less than 30 graphs with valid cohesion values generated with these parameters. Increase the number of replications or decrease the values of 'information loss' parameters.")
      return(NULL)
    }
    
    if(no.h1.res){
      showNotification("Less than 30 graphs with valid cohesion values generated under the 'single deposition event' hypothesis with these parameters.", 
                       id="no.simul.results1")
      hypothese1.res <- hypothese2.res[1, ]
      hypothese1.res[,] <- NA
    }
    
    if(no.h2.res){
      showNotification("Less than 30 graphs with valid cohesion values generated under the 'two deposition events' hypothesis with these parameters.", 
                       id="no.simul.results2")
      hypothese2.res <- hypothese1.res[1, ]
      hypothese2.res[,] <- NA
    }
    
    hypothese1.res$hypothesis <- "1"
    hypothese2.res$hypothesis <- "2"
    
    hypotheses.df <- rbind(hypothese1.res, hypothese2.res)
    exec.time <- Sys.time() - start.time
    
    comment(hypotheses.df) <- paste(round(as.numeric(exec.time), 0), units(exec.time))
    hypotheses.df
  })
  
  output$simul.graph.nr <- renderUI({
    req(hypotheses)
    hypotheses.df <- hypotheses()
    
    if(is.null(hypotheses.df)) return()
    hypotheses.df <- hypotheses.df[complete.cases(hypotheses.df),]
    
    res.by.hypo <- table(c(hypotheses.df$hypothesis, "1", "2")) - 1
    
    HTML(paste0("<b>", nrow(hypotheses.df), "</b> valid graphs generated in <b>",
                       comment(hypotheses.df), "</b> (<b>",
         res.by.hypo[[1]], "</b> for H1, <b>", res.by.hypo[[2]], "</b> for H2)."
         ))
  })
  
  summary.tab <- eventReactive(input$goButton, {# summary table  ----
    req(hypotheses)
    
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    if(sort(table(hypotheses.df$hypothesis))[1] < 30) return() # if results about one hypothesis only
    
    colnames(hypotheses.df) <- c("admixture", "cohesion1", "cohesion2", "n.objects", "edges", "fragments", "balance", "weightsum", "weights.median", "weights.sd", "hypothesis")
    hypotheses.df <- hypotheses.df[, c("admixture", "cohesion1", "cohesion2", "edges", "balance", "weightsum", "hypothesis")]
    
    summary.df <- archeofrag::frag.simul.summarise(graph.selected(), 
                                                   layer.attr = "spatial.variable", 
                                                   res.h1 = hypotheses.df[hypotheses.df$hypothesis == "1", -ncol(hypotheses.df)], 
                                                   res.h2 = hypotheses.df[hypotheses.df$hypothesis == "2", -ncol(hypotheses.df)], 
                                                   cohesion1.attr = "cohesion1", cohesion2.attr = "cohesion2", 
                                                   admixture.attr = "admixture", 
                                                   verbose = FALSE)
    colnames(summary.df)  <- c("H1 != H2?", "p.value", "Obs. value/H1", "Obs. value/H2")
    summary.df
  })
  
  output$summary.tab <- renderTable({summary.tab()}, rownames = TRUE)
  
  
  
  # .. plot cohesion ####
  test.simul.cohesion.plot <- eventReactive(input$goButton, {   
    req(hypotheses)
    
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    
    obs.graph <- graph.selected()
    
    hypotheses.df2 <- stats::reshape(hypotheses.df, dir = "long",
                                     varying = c("cohes.cohesion1", "cohes.cohesion2"),
                                     v.names = "cohesion", timevar="Layer")
    
    units.pair <- names(graph.list())[as.numeric(input$units.pair)]
    
    hypotheses.df2$Layer <- factor(hypotheses.df2$Layer, 
                                   labels = c(gsub("^(.*) /.*", "\\1", units.pair), gsub("^.*/ (.*)", "\\1", units.pair)))
    
    hypotheses.df2$hypothesis <- factor(hypotheses.df2$hypothesis, levels = c("1", "2"),
                                        labels=c("Hypothesis: 1 deposition event", "Hypothesis: 2 deposition events"))
    
    cohes.values <- archeofrag::frag.layers.cohesion(obs.graph, "spatial.variable", verbose = FALSE)
    
    ggplot2::ggplot(hypotheses.df2, ggplot2::aes(x = .data[["cohesion"]], fill = .data[["Layer"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::geom_boxplot(outlier.shape = 21) +
      ggplot2::geom_vline(xintercept = cohes.values[1],  color = "#BBDF27FF") +
      ggplot2::geom_vline(xintercept = cohes.values[2], color = "#440154FF") +
      ggplot2::facet_wrap(~hypothesis, ncol=1,   scales = "free_y") +
      ggplot2::scale_fill_manual("spatial unit", values = c("#BBDF27FF", "#440154FF")) +
      ggplot2::scale_x_continuous("Cohesion", limits=c(0,1)) + ggplot2::ggtitle("Cohesion by spatial unit") +
      ggplot2::theme(strip.text = ggplot2::element_text(size = 13))
  })
  output$test.simul.cohesion.plot <- renderPlot({test.simul.cohesion.plot()})
  
  output$cohesion.plot.download <- downloadHandler(
    filename = paste0("archeofrag-cohesion-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.cohesion.plot(), device = "svg", width=10, height=5, pointsize = 14)
    }
  )
  
  output$cohesion.plot.download.button <- renderUI({
    if(is.null(test.simul.cohesion.plot())) return()
    downloadButton("cohesion.plot.download", "as SVG") 
  })
  
  
  
  # .. plot admixture ####
  test.simul.admixture.plot <- eventReactive(input$goButton, {   
    req(hypotheses)
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    obs.graph <- graph.selected() 
    
    ggplot2::ggplot(hypotheses.df, ggplot2::aes(x = .data[["admixture"]], fill= .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::scale_fill_grey(start = .4, end = .9) +
      ggplot2::geom_vline(xintercept = round(archeofrag::frag.layers.admixture(obs.graph,
                                                                               "spatial.variable", verbose=FALSE), 3)) +
      ggplot2::xlab("Admixture") + ggplot2::ggtitle("Admixture")
  })
  
  output$test.simul.admixture.plot <- renderPlot({ test.simul.admixture.plot()  })
  
  output$admixture.plot.download <- downloadHandler(
    filename = paste0("archeofrag-admixture-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.admixture.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  output$admixture.plot.download.button <- renderUI({
    if(is.null(test.simul.admixture.plot())) return()
    downloadButton("admixture.plot.download", "as SVG") 
  })
  
  # .. plot edge count ####
  test.simul.edges.plot <- eventReactive(input$goButton, {   
    req(hypotheses)
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    obs.graph <- graph.selected()
    
    ggplot2::ggplot(hypotheses.df, ggplot2::aes(x= .data[["e.obs"]], fill = .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::scale_fill_grey(start = .4, end = .9) +
      ggplot2::geom_vline(xintercept = igraph::gsize(obs.graph))  + 
      ggplot2::xlab("Relationships count") + ggplot2::ggtitle("Relationships count")
  })
  
  output$test.simul.edges.plot <- renderPlot({test.simul.edges.plot()})
  
  output$edges.plot.download <- downloadHandler(
    filename = paste0("archeofrag-relation-count-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.edges.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  output$edges.plot.download.button <- renderUI({
    if(is.null(test.simul.edges.plot())) return()
    downloadButton("edges.plot.download", "as SVG") 
  })
  
  
  # .. plot object count ####
  test.simul.objects.plot <- eventReactive(input$goButton, {   
    req(hypotheses)
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    if(length(unique(hypotheses.df$n.objects)) < 3) return()
    obs.graph <- graph.selected()
    
    ggplot2::ggplot(hypotheses.df, ggplot2::aes(x= .data[["n.objects"]], fill = .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::scale_fill_grey(start = .4, end = .9) +
      ggplot2::geom_vline(xintercept = igraph::components(obs.graph)$no)  + 
      ggplot2::scale_x_continuous("Object count", breaks = function(x) unique(round(pretty(x), 0)) ) +
      ggplot2::ggtitle("Object count")
  })
  
  output$test.simul.objects.plot <- renderPlot({test.simul.objects.plot()})
  
  output$objects.plot.download <- downloadHandler(
    filename = paste0("archeofrag-object-count-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.objects.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  
  output$test.simul.objects.block <- renderUI({
    if(is.null(test.simul.objects.plot())) return()
    
    HTML(paste0(
      h2("Object count"),
      column(10, align="center",
             HTML("<div style=width:40%;, align=left><p>
                   The number of objects (i.e. sets of connected fragments). This value is equal to the 'initial objects count', unless one of the 'Information loss' parameters is not null.
                  </p></div>")
      ),
      fluidRow(column(10,
                      imageOutput("test.simul.objects.plot", height = "200px", width= "100%")),
               column(1, 
                      downloadButton("objects.plot.download", "as SVG"),
                      style="padding-top:80px;"))
    ))
  })
  
  
  
  # .. plot fragments count ####
  test.simul.frag.plot <- eventReactive(input$goButton, {   
    req(hypotheses)
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    
    if(length(unique(hypotheses.df$v.obs)) < 3) return()
    obs.graph <- graph.selected()
    
    ggplot2::ggplot(hypotheses.df, ggplot2::aes(x= .data[["v.obs"]], fill = .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::scale_fill_grey(start = .4, end = .9) +
      ggplot2::geom_vline(xintercept = igraph::gorder(obs.graph))  + 
      ggplot2::scale_x_continuous("Fragment count", breaks = function(x) unique(round(pretty(x), 0)) ) +
      ggplot2::ggtitle("Fragment count")
  })
  
  output$test.simul.frag.plot <- renderPlot({test.simul.frag.plot()})
  
  output$frag.plot.download <- downloadHandler(
    filename = paste0("archeofrag-fragment-count-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.frag.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  
  output$test.simul.frag.block <- renderUI({
    if(is.null(test.simul.frag.plot())) return()
    
    HTML(paste0(
      h2("Fragments count"),
      column(10, align="center",
             HTML("<div style=width:40%;, align=left><p>
                   The number of fragments. This value is equal to the 'Final fragments count', unless one of the 'Information loss' parameters is not null.
                  </p></div>")
      ),
      fluidRow(column(10,
                      imageOutput("test.simul.frag.plot", height = "200px", width= "100%")),
               column(1, 
                      downloadButton("frag.plot.download", "as SVG"),
                      style="padding-top:80px;"))
    ))
  })
  
  # .. plot weights ####
  test.simul.weights.plot <- eventReactive(input$goButton, { 
    req(hypotheses)
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    obs.graph <- graph.selected()
    
    w.sum.df <- cbind(hypotheses.df[, c("hypothesis", "weights.sum")], var = "Sum")
    w.sd.df <- cbind(hypotheses.df[, c("hypothesis", "weights.sd")], var = "Median absolute deviation")
    w.median.df <- cbind(hypotheses.df[, c("hypothesis", "weights.median")], var = "Median")
    colnames(w.sum.df)[2] <- "value"
    colnames(w.sd.df)[2] <- "value"
    colnames(w.median.df)[2] <- "value"
    weights.df <- rbind(w.sum.df, w.sd.df, w.median.df)
    
    vlines <-  data.frame("var" = c("Median absolute deviation", "Median", "Sum"),
                          "value" = c(stats::mad(igraph::E(obs.graph)$weight), 
                                      stats::median(igraph::E(obs.graph)$weight),
                                      sum(igraph::E(obs.graph)$weight)) )
    
    ggplot2::ggplot(weights.df, ggplot2::aes(x = .data[["value"]],  fill = .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3) +
      ggplot2::scale_fill_grey(start = .4, end = .9)  +
      ggplot2::geom_vline(data = vlines,  ggplot2::aes(xintercept = value)) + 
      ggplot2::facet_wrap(~var, ncol=1, scales = "free") +
      ggplot2::xlab("Connection strength") + ggplot2::ggtitle("Connection strength") +
      ggplot2::theme(strip.text = ggplot2::element_text(size = 13))
  })
  
  output$test.simul.weights.plot <-  renderPlot({test.simul.weights.plot()})
  
  output$weights.plot.download <- downloadHandler(
    filename = paste0("archeofrag-weights-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.weights.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  output$weights.plot.download.button <- renderUI({
    if(is.null(test.simul.weights.plot())) return()
    downloadButton("weights.plot.download", "as SVG") 
  })
  
  # .. plot frag. balance ####
  test.simul.balance.plot <-  eventReactive(input$goButton, {  
    req(hypotheses())
    hypotheses.df <- hypotheses()
    if(is.null(hypotheses.df)) return()
    obs.graph <- graph.selected()
    
    ggplot2::ggplot(hypotheses.df, ggplot2::aes(x= .data[["balance.obs"]], fill = .data[["hypothesis"]])) +
      ggplot2::theme_light(base_size = 12) +
      ggplot2::geom_density(alpha=.5, linewidth=.3, bw=.01)  +
      ggplot2::geom_vline(xintercept = input.graph.params()$balance) +
      ggplot2::scale_x_continuous("Fragments balance") + #, breaks = seq(.2, .4, .02)) + #) +
      ggplot2::scale_fill_grey(start = .4, end = .9) + ggplot2::ggtitle("Fragments balance")
  })
  output$test.simul.balance.plot <- renderPlot({test.simul.balance.plot()})
  
  output$balance.plot.download <- downloadHandler(
    filename = paste0("archeofrag-fragment-balance-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      ggplot2::ggsave(file, plot = test.simul.balance.plot(), device = "svg", width=10, height=3, pointsize = 14)
    }
  )
  
  output$balance.plot.download.button <- renderUI({
    if(is.null(test.simul.balance.plot())) return()
    downloadButton("balance.plot.download", "as SVG") 
  })
  
  
  # SPATIAL UNITS OPTIMISATION ####
  output$optimisation.sp.ui <- renderUI({
    graph <- graph.complete()
    
    if(is.null(graph)) return()
    
    spatial.units <- sort(unique(igraph::V(graph)$spatial.variable))
    checkboxGroupInput("optimisation.sp", "Spatial units",
                       choices = spatial.units,
                       selected = spatial.units[seq_len(6)],
                       inline = TRUE
    )
  })
  
  
  # ... spatial unit checkboxes grid  ----
  optimisation.sp.merge <- reactive({
    req(graph.complete, graph.list)
    graph <- graph.complete()
    
    if(is.null(graph)) return()
    
    spatial.units <- sort(unique(igraph::V(graph)$spatial.variable))
    spatial.units2 <- expand.grid(spatial.units, spatial.units)
    
    merge.su.pairs <- apply(spatial.units2, 1, function(su){
      as.character(checkboxInput(inputId = paste0("merge.", su[1], ".", su[2]), label="", width="10px") )
    })
    
    df <- matrix(merge.su.pairs, ncol = length(spatial.units))
    df <- as.data.frame(df)
    rownames(df) <- spatial.units
    colnames(df) <- spatial.units
    
    df[upper.tri(df, diag = TRUE)] <- ""
    
    df[ -1, -ncol(df)]
  })
  
  
  output$optimisation.sp.merge.ui <- renderDT({
    req(optimisation.sp.merge)
    df <- optimisation.sp.merge()
    
    if(length(df) == 1){
      df <- data.frame(Message = "No additional merge possible. Click on 'reset' to explore other options.")
    }
    
    DT::datatable(df,
                  escape = FALSE,  selection = 'none', filter = "none",
                  options = list(dom = 't', ordering = FALSE, paging = FALSE,
                                 preDrawCallback = DT::JS("function() {Shiny.unbindAll(this.api().table().node()); }"), 
                                 drawCallback = DT::JS("function() {Shiny.bindAll(this.api().table().node()); } ")
                  ))
  })
  
  # ... units to merge ----
  optimisation.table <- eventReactive(input$optimisationButton, {
    req(graph.complete, input$optimisation.sp)
    graph <- graph.complete()
    
    start.time <- Sys.time()  # save start time
    
    spatial.units <- unique(igraph::V(graph)$spatial.variable)
    spatial.units <- spatial.units[spatial.units %in% input$optimisation.sp]
    
    if(length(spatial.units) < 3){
      showNotification("At least 3 spatial units are required. No possible merge.", duration = 10, type = "warning")
      return()
    } 
    
    if(length(spatial.units) > 8){
      showNotification("Select no more than 8 spatial units to combine.", duration = 10, type = "warning")
      return()
    }
    
    if(length(spatial.units) == 8){
      showNotification("Computing... please wait.", id = "waiting.msg1", duration = NULL, type = "message")
    }
    
    # 1. list all combinations:
    pairs  <- .heap_permutation(spatial.units)
    
    # 2. filter duplicated combinations (within a pair the order of the spatial units don't matter)
    n.pairs <- floor(length(spatial.units) / 2)
    n.pairs <- matrix(seq_len(2 * n.pairs), ncol = 2, byrow = TRUE)
    
    # ... for each pair of columns, create a tag combining the two labels
    for(row in seq_len(nrow(n.pairs))){
      pairs <- cbind(pairs, apply(pairs, 1, function(x, cols = c(n.pairs[row, ]))  paste0(sort(x[ cols ]), collapse = "")))
    }
    # ... remove duplicated tags
    pairs <- pairs[ ! duplicated(pairs[, seq(length(spatial.units) + 1, ncol(pairs))]), ]
    
    # clean, remove tags columns
    pairs <- pairs[, seq_len(length(spatial.units))]
    
    # 3.  create a reference table with recoded spatial units
    recoded.spatial.units <- pairs
    
    # merge some or all possible pairs of spatial units:
    if(input$parallelize){
      recoded.spatial.units <- foreach::foreach(i = seq(0, nrow(n.pairs) -1), .combine = "rbind", .errorhandling = "remove") %dopar% {
        df <- recoded.spatial.units
        for(row in seq_len(nrow(n.pairs) - i) ){
          df[, n.pairs[row, ]] <- apply(df[, n.pairs[row, ]], 1, function(x) paste0(sort(unlist(x)), collapse = " + "))
        }
        df
      }
    } else {
      recoded.spatial.units <- lapply(seq(0, nrow(n.pairs) -1), function(i){
        df <- recoded.spatial.units
        for(row in seq_len(nrow(n.pairs) - i) ){
          df[, n.pairs[row, ]] <- apply(df[, n.pairs[row, ]], 1, function(x) paste0(sort(unlist(x)), collapse = " + "))
        }
        df
      })
      recoded.spatial.units <- do.call("rbind", recoded.spatial.units)
    }
    
    # duplicate the rows of reference table to get the same row numbers than the recoded table:
    eval(parse(text =  paste0("pairs <- rbind(", paste0(rep("pairs, ", nrow(n.pairs) - 1), collapse = ""), "pairs)")))
    
    # add a line for the non-merged units series:
    pairs <- rbind(spatial.units, pairs, deparse.level = 0)
    recoded.spatial.units <- rbind(spatial.units, recoded.spatial.units, deparse.level = 0)
    
    # NeW method : remove duplicates:
    idx <- t(apply(recoded.spatial.units, 1, sort))
    idx <- ! duplicated(idx)
    
    pairs <- pairs[idx, ]
    recoded.spatial.units <- recoded.spatial.units[idx, ]
    
    # Function which, for each combination of spatial units 
    frag.get.cohesion.dispersion <- function(g, raw.spatial.units.row, recoded.spatial.units.row){
      # 1) recodes spatial units:
      additional.sp.units <- unique(igraph::V(g)$spatial.variable) # determine which are the non selected spatial units
      additional.sp.units <- additional.sp.units[ ! additional.sp.units %in% raw.spatial.units.row]
      
      igraph::V(g)$sp.u.aggregated <- as.character(factor(igraph::V(g)$spatial.variable,
                                                          levels = c(raw.spatial.units.row, additional.sp.units),
                                                          labels = c(recoded.spatial.units.row, additional.sp.units)))
      # 2) computes edges weights
      if(length(unique(V(g)$sp.u.aggregated)) == 2){
        g <- archeofrag::frag.edges.weighting(g, "sp.u.aggregated", verbose = FALSE)
      }
      # 3) summarises the difference between cohesion values:
      cohesion.res <- NA
      cohesion.res <- archeofrag::frag.layers.cohesion(graph = g, layer.attr = "sp.u.aggregated", verbose = FALSE)
      cohesion.diff <- apply(cohesion.res, 1, function(x)  sort.int(x)[2] - sort.int(x)[1] )
      admix.res <- apply(cohesion.res, 1, function(x) 1 - sum(x))
      
      c("cohesion.diff.median" = stats::median(cohesion.diff, na.rm = TRUE),
        "cohesion.diff.mad" = stats::mad(cohesion.diff, na.rm = TRUE),
        "admixture.median"  = stats::median(admix.res, na.rm = TRUE),
        "admixture.mad" = stats::mad(admix.res, na.rm = TRUE),
        "admixture.mean"  = mean(admix.res, na.rm = TRUE),
        "admixture.sd" = stats::sd(admix.res, na.rm = TRUE)
      )
    }
    
    # ... run computation ----
    # (Note this is the slowest step of the workflow (and it might be improved)
    removeNotification("waiting.msg1")
    showNotification(HTML("Computing values for <b>", nrow(pairs)-1," solutions</b>... please wait."),
                     id = "waiting.msg2", duration = NULL, type = "message") # cf 'removeNotification'
    
    if(input$parallelize){
      cohes.diff.res <- foreach::foreach(i = seq_len(nrow(pairs)), .combine = "rbind", .errorhandling = "pass") %dopar%{
        frag.get.cohesion.dispersion(graph, 
                                     raw.spatial.units.row = pairs[i, ],
                                     recoded.spatial.units.row = recoded.spatial.units[i, ])
      }
    } else{
      cohes.diff.res <- sapply(seq_len(nrow(pairs)), function(i){
        frag.get.cohesion.dispersion(graph,
                                     raw.spatial.units.row = pairs[i, ],
                                     recoded.spatial.units.row = recoded.spatial.units[i, ])
      })
      cohes.diff.res <- t(cohes.diff.res)
    }
    # remove duplicated merged spatial units labels:
    recoded.spatial.units <- apply(recoded.spatial.units, 1, function(x) {x[which(duplicated(x))] <- "" ; x}, simplify = FALSE)
    recoded.spatial.units <- do.call("rbind", recoded.spatial.units)
    recoded.spatial.units <- data.frame(recoded.spatial.units)
    
    # tag observed result
    recoded.spatial.units$type <- "merged"
    recoded.spatial.units[1, ]$type <- "observed"
    recoded.spatial.units[1, seq_len(length(spatial.units))] <- sapply(recoded.spatial.units[1, seq_len(length(spatial.units))], 
                                                                       function(x) paste0("<font color=Orange>", x, "</font>"))
    
    recoded.spatial.units <- cbind(recoded.spatial.units, cohes.diff.res)
    recoded.spatial.units[recoded.spatial.units == ""] <- NA
    
    # sort labels by row:
    idx <- seq_len(ncol(pairs))
    recoded.spatial.units[, idx] <- t(apply(recoded.spatial.units[, idx], 1,
                                            function(x) sort(unlist(x), na.last = TRUE)))
    
    # remove empty columns
    idx <- apply(recoded.spatial.units, 2, function(x) ! all(is.na(x)))
    recoded.spatial.units <- recoded.spatial.units[, idx ]
    
    idx <- seq(which(names(recoded.spatial.units) == "cohesion.diff.median"), ncol(recoded.spatial.units))
    
    recoded.spatial.units[, idx] <- apply(recoded.spatial.units[, idx], 2, round, 3)
    
    # order the result by cohesion difference median value:
    idx <- order(unlist(recoded.spatial.units$"cohesion.diff.median"),
                 unlist(recoded.spatial.units$"admixture.median"), 
                 unlist(recoded.spatial.units[, 1]))
    
    # retrieve execution time:
    exec.time <- Sys.time() - start.time
    exec.time <- paste(round(as.numeric(exec.time), 0), units(exec.time))
    
    # remove notification
    removeNotification("waiting.msg2")
    
    list(recoded.spatial.units[idx, ], "exec.time" = exec.time)
  })  
  
  
  # ... merge stats table ----
  output$optimisationTab <- DT::renderDT({ 
    tab <- optimisation.table()[[1]]
    
    if(is.null(tab)) return()
    
    sketch <-  paste0("<table class='display'>
  <thead>
    <tr>",
                      paste0(sapply(seq_len(ncol(tab) - 6),
                                    function(x)  paste0('<th rowspan=2>Sp. unit ', x, '</th>' , collapse = "")), collapse = ""),
                      "<th colspan=2>Cohesion difference</th>
      <th colspan=4>Admixture</th>
    </tr>
    <tr>
      <th>Median</th>
      <th>MAD</th>
      <th>Median</th>
      <th>MAD</th>
      <th>Mean</th>
      <th>SD</th>
    </tr>
  </thead>
</table>", collapse="")
    
    DT::datatable(tab, rownames = FALSE, container = sketch, escape = FALSE, style = "default", selection = 'none',
                  options = list(dom = 'tp',
                                 columnDefs = list(list(visible = FALSE, targets ="type")))
    )
  })
  
  output$optimisation.res.download <- downloadHandler(
    filename =  paste0("archeofrag-spatial-units-optimisation-", 
                       gsub("^-$", "", spatial.variable()),
                       ".csv"),,
    content = function(file) {
      utils::write.csv(optimisation.table()[[1]], file, row.names = FALSE)
    }
  )
  
  
  
  output$optimisationText <- renderText({
    req(optimisation.table)
    
    optim.results <- optimisation.table()
    
    if(is.null(optim.results[[1]])) return()
    
    obs.cohes.diff.median <- optim.results[[1]][optim.results[[1]]$type == "observed", ]$cohesion.diff.median
    obs.cohes.diff.mad <- optim.results[[1]][optim.results[[1]]$type == "observed", ]$cohesion.diff.mad
    
    min.cohes.diff.median <- min(optim.results[[1]][, ]$cohesion.diff.median)
    obs.cohes.diff.median.nr <- sum(optim.results[[1]][, ]$cohesion.diff.median < obs.cohes.diff.median)
    
    if(obs.cohes.diff.median == min.cohes.diff.median){
      comments.str <- "No merging solution has a lower median value for cohesion differences."
    } else{
      comments.str <- paste(obs.cohes.diff.median.nr, "merging solutions returned lower median <i>cohesion difference</i> values than the <font color=Orange>non-merged</font> units series.")
    }
    
    nr.sp.units <- which(names(optim.results[[1]]) == "type") - 1
    
    paste0("<b>Computation results:</b> ", nrow(optim.results[[1]]) -1,
           " merging solutions  from ", nr.sp.units, " spatial units, computed in ", optim.results$exec.time, ".<br>",
           "<b>Median of the cohesion differences for the non-merged units series:</b> ",
           obs.cohes.diff.median,  " +/- ", obs.cohes.diff.mad, ".<br>",
           "<b>Comment:</b> ", comments.str
    )
  })
  
  
  # ... merge and udpate graph.complete ----
  observeEvent(input$mergeButton, { 
    req(optimisation.sp.merge, graph.selected)
    graph.init <- graph.complete()    # save a copy
    graph.to.update <- graph.complete()
    
    units.to.merge <- optimisation.sp.merge()
    units.to.merge <- expand.grid(rownames(units.to.merge), colnames(units.to.merge))
    
    idx <- apply(units.to.merge, 1, function(su){
      eval(parse(text = paste0("isTRUE(input$'merge.", su[1], ".", su[2], "')" )))
    })
    
    units.to.merge <- units.to.merge[idx, ]
    
    g <- igraph::graph_from_data_frame(units.to.merge)
    igraph::V(g)$membership <- igraph::components(g)$membership
    
    for(cluster in unique(igraph::V(g)$membership)){
      selected.units <- sort(igraph::V(g)[igraph::V(g)$membership == cluster]$name)
      igraph::V(graph.to.update)[ igraph::V(graph.to.update)$spatial.variable %in% selected.units]$spatial.variable <- paste0(selected.units, collapse = "+")
    }
    
    if(length(unique(igraph::V(graph.to.update)$spatial.variable)) == 1){
      showNotification("Merging results in only one spatial units. Change settings.",
                       duration = 10, type = "warning")
      graph.complete(graph.init)
    } else {
      graph.complete(graph.to.update)
    }
  })
  
  
  observeEvent(input$resetMergeButton, {
    graph.complete(graph.complete.init())
  })
  
  
  # VISUALISATION ####
  
  # fabryka export ----
  
  fabryka.data <- reactive({
    req(graph.complete())
    
    check <- c(input$x.plot.variable, input$y.plot.variable, input$z.plot.variable) %in% names(igraph::vertex_attr(graph.complete()))
    
    if( ! sum(check) == 3) return()
    
    refits.df <- graph.data3()$edges.df
    objects.df <- graph.data3()$objects.df
    
    
    idx <- which(colnames(objects.df) %in% c("id", input$subset.variable, "spatial.variable",  "x", "y", "z"))
    objects.df <- objects.df[ , idx]
    
    refits.df <- merge(refits.df, objects.df, by.x="id1", by.y="id")
    refits.df <- merge(refits.df, objects.df, by.x="id2", by.y="id", suffixes=c(".from", ".to"))
    
    # add subset variables and values
    refits.df$code <- "All"
    if(input$subset.variable != "-"){
      code.var <- refits.df[, grep(input$subset.variable, colnames(refits.df))] 
      code.var <- apply(code.var, 1, function(x){
        if(x[1] == x[2]){res <- x[1]} 
        else {res <- paste(sort(c(x[1], x[2])), collapse="-")}
        res
      })
      refits.df$code <- code.var
    }
    
    sample.var <- refits.df[, grep("spatial.variable", colnames(refits.df))] 
    sample.var <- apply(sample.var, 1, function(x){
      if(x[1] == x[2]){res <- x[1]} 
      else {res <- paste(sort(c(x[1], x[2])), collapse="-")}
      res
    } )
    refits.df$sample <- sample.var
    
    refits.df$id <- paste(refits.df$id1, refits.df$id2, sep="-")
    colnames(refits.df)[c(3:5, 7:9)] <- c("X1", "Y1", "Z1", "X2", "Y2", "Z2")
    
    refits.df[, c("id", "code", "sample", "X1", "Y1", "Z1", "X2", "Y2", "Z2")]
  })
  
  output$download.fabryka <- downloadHandler(
    filename = "fabryka.csv",
    content = function(file) {
      utils::write.csv2(fabryka.data(), file, row.names = FALSE)
    }
  )
  
  fabryka.url <- reactive({
    req(fabryka.data())
    fabryka.url <- session$registerDataObj(name = "table",
                                           data = fabryka.data(),
                                           filterFunc = function(data, req) { 
                                             shiny::httpResponse(200, "text/csv",
                                                                 utils::write.csv2(data, row.names=FALSE)
                                             )
                                           })
    object.id2 <- gsub(".*w=(.*)&nonce.*", "\\1", fabryka.url)
    
    data.url <- paste0(session$clientData$url_protocol, "//",
                       session$clientData$url_hostname,
                       session$clientData$url_pathname,
                       object.id2, 
                       "/session/", session$token, "/download/download.fabryka")
    
    
    paste0("https://analytics.huma-num.fr/Sebastien.Plutniak/fabryka/?data=", data.url, "&dataType=5")
  })
  
  
  output$fabryka.export1 <- renderUI({
    req(graph.complete())
    
    fabryka.str <- HTML("<font color=grey>Click to export data to the 'fabryka' application.</font>")
    
    check <- c(input$x.plot.variable, input$y.plot.variable, input$z.plot.variable) %in% names(igraph::vertex_attr(graph.complete()))
    
    if(sum(check) == 3){
      fabryka.str <- tagList(
        "Click to ", 
        actionLink("run.fabryka",
                   label = "export data to the 'fabryka' ",
                   onclick = paste("window.open('",
                                   fabryka.url(), "', '_blank')")),
        "application."
      )
    }
    
    fabryka.str
  })
  
  
  output$fabryka.export2 <- renderUI({
    req(graph.complete())
    
    fabryka.str <- HTML("<font color=grey>Download fabryka-compliant data as a CSV file. </font>")
    
    check <- c(input$x.plot.variable, input$y.plot.variable, input$z.plot.variable) %in% names(igraph::vertex_attr(graph.complete()))
    
    if(sum(check) == 3){
      fabryka.str <- tagList(
        "Download fabryka-compliant data as a",
        downloadLink("download.fabryka", " CSV"), " file.",
      )
    }
    
    fabryka.str
  })
  
  # visualisation text ----
  output$visualisation.title <- renderText({
    req(graph.selected())
    
    units.pair <- names(graph.list())[as.numeric(input$units.pair)]
    g <- graph.selected()
    
    conditional.color.text <- ""
    conditional.spatial.var.name <- "</b>"
    
    if(length(unique(V(g)$spatial.variable)) == 2){
      conditional.color.text <- paste0("<li>colors: spatial units associated with the fragments (<b><font color=YellowGreen>green</font></b> for <b>",  
                                       gsub("^(.*)/.*", "\\1", units.pair), 
                                       "</b>, <b><font color=purple>purple</font></b> for <b>",
                                       gsub("^.*/(.*)", "\\1", units.pair), 
                                       "</b>)</li>")
      conditional.spatial.var.name <- paste0("</b> from the <b>",
                                             spatial.variable(), "</b> variable")
    }
    
    paste0("Fragmentation graph for spatial units <b>", units.pair, 
           conditional.spatial.var.name,
           "</b> 
            <ul>
              <li>lines: connection relationships (n=", igraph::gsize(g), ")</li> 
              <li>nodes: fragments (n=", igraph::gorder(g), ")</li>",
           conditional.color.text,
           "</ul>")
  })
  
  
  frag.graph.viz <- reactive({    # graph plot -----
    req(input$x.plot.variable, graph.selected())
    
    g <- graph.selected()
    igraph::E(g)$weight <- 1 # TODO: temporary workaround to deal with unexpected 'negative' weights from frag.edge.weight
    use.coords <- input$x.plot.variable != "-" & input$y.plot.variable != "-"
    if(use.coords){
      
      
      coords <- cbind(igraph::vertex_attr(g, input$x.plot.variable),
                      igraph::vertex_attr(g, input$y.plot.variable))
      
      v.to.delete <- ! complete.cases(coords)
      
      if(sum(v.to.delete) > 0){
        coords <- coords[ ! v.to.delete, ]
        g <- igraph::delete_vertices(g, v.to.delete)
        
        showNotification(HTML(paste0("Incomplete coordinates, ", 
                                     sum(v.to.delete), " fragments removed.")), 
                         duration = 5, type = "message")
      }
      
      g$layout <- scale(as.matrix(coords))
    }
    
    # remove the X,Y,Z attributes to avoid  conflict with plot() for graph with 1 spatial unit
    v.attr <-  names(igraph::vertex_attr(g)) 
    g <-  Reduce(igraph::delete_vertex_attr, v.attr[ v.attr %in%  c("x", "y", "z")], g)
    
    g
  })
  
  output$frag.graph.viz.plot <- renderPlot({ 
    archeofrag::frag.graph.plot(frag.graph.viz(),
                                layer.attr = "spatial.variable",
                                node.size = input$node.size,
                                main = gsub("-: ", "",
                                            paste0(spatial.variable(), ": ", 
                                                   names(graph.list())[as.numeric(input$units.pair)],
                                                   "\n", 
                                                   igraph::gorder(frag.graph.viz()), " fragments, ",
                                                   igraph::gsize(frag.graph.viz()), " relationships")
                                ) # end gsub
    ) #end plot
  })
  
  
  output$frag.graph.viz.download <- downloadHandler(
    filename = paste0("archeofrag-frag-graph-", spatial.variable(), "-",
                      gsub(" / ", "-", names(graph.list())[as.numeric(input$units.pair)]), ".svg"),
    content = function(file) {
      grDevices::svg(file)
      par(mar = c(0, 0, 0, 0))
      archeofrag::frag.graph.plot(frag.graph.viz(),
                                  layer.attr = "spatial.variable",
                                  node.size = input$node.size,
                                  main = gsub("-: ", "",
                                              paste0(spatial.variable(), ": ", 
                                                     names(graph.list())[as.numeric(input$units.pair)],
                                                     "\n", 
                                                     igraph::gorder(frag.graph.viz()), " fragments, ",
                                                     igraph::gsize(frag.graph.viz()), " relationships")
                                  ) # end gsub
      ) #end plot
      grDevices::dev.off()
    }
  )
  
  output$frag.graph.viz.download.button <- renderUI({
    if(is.null(frag.graph.viz())) return()
    downloadButton("frag.graph.viz.download", "Download plot as SVG")
  })
  
  
  
  # R CODE ----
  
  r.code <- reactive({
    req(input$n.components)
    
    asymmetric <- input$asymmetric
    if(asymmetric == "none"){
      asymmetric.str <- ""
    } else{
      asymmetric.str <- paste0("                                     asymmetric.transport.from = ", asymmetric, ",<br>")
    }
    
    mode <- "%par%"
    if(input$parallelize) mode <- "%dopar%"
    
    generate.run.code <- function(n.layers, edge.loss, vertice.loss){
      
      connection.to.remove.str <- ""
      if(edge.loss > 0){
        connection.to.remove.str <- paste0("              g <- archeofrag::frag.observer.failure(g, likelihood = ",
                                           edge.loss, " / 100,<br>",
                                           "                                                     remove.vertices = TRUE)[[1]]<br>")
      }
      
      frag.to.remove.str <- ""
      if(vertice.loss > 0){
        frag.to.remove.str <- paste0("              n.frag.to.remove <- round(",
                                     input$vertice.loss, " / 100) * igraph::gorder(g), 0)<br>",
                                     "              g <- archeofrag::frag.graph.reduce(g, n.frag.to.remove = n.frag.to.remove,<br>",
                                     "                                                    conserve.objects.nr = FALSE)<br>")
      }
      
      paste0("<pre>",
             "h", n.layers, " <- foreach(i=1:", input$replications, ", .combine = 'rbind', .errorhandling = 'remove') ", mode," {<br><br>",
             "             g <- frag.simul.process(initial.layers = ", n.layers, ",\n",
             "                                     n.components = ", input$n.components, ",<br>",
             "                                     vertices = ", input$n.final.fragments, ",<br>",  
             "                                     balance = ", input$balance, ",<br>",
             "                                     components.balance = ", input$components.balance, ",<br>",
             "                                     disturbance = ", input$disturbance, ",<br>",
             "                                     aggreg.factor = ", input$aggreg.factor, ",<br>",
             asymmetric.str,
             "                                     planar = ", input$planar, ")<br>",
             connection.to.remove.str,
             frag.to.remove.str,
             "              data.frame(<br>",
             "                 'admixture'       = round(frag.layers.admixture(g, 'layer'), 3),<br>",
             "                 'cohesion'        = rbind(frag.layers.cohesion(g, 'layer')),<br>",
             "                 'relations'       = igraph::gsize(g),<br>",
             "                 'balance'         = table(igraph::V(g)$layer)[1] / igraph::gorder(g),<br>",
             "                 'weights.sum'     = sum(igraph::E(g)$weight),<br>",
             "                 'weights.median'  = stats::median(igraph::E(g)$weight),<br>",
             "                 'weights.mad'     = stats::mad(igraph::E(g)$weight)<br>",
             "              )<br>",
             "       }", 
             "</pre>")
    }
    
    sessioninfo.str <- toLatex(utils::sessionInfo(), locale = FALSE)
    sessioninfo.str <- paste0(sessioninfo.str[- c(1, length(sessioninfo.str))], collapse = "<br>")
    sessioninfo.str <- paste0("<pre>", sessioninfo.str, "</pre>")
    sessioninfo.str <- gsub("\\\\item ", "", sessioninfo.str)
    sessioninfo.str <- gsub("\\\\verb", "", sessioninfo.str)
    sessioninfo.str <- gsub("[~|]", " ", sessioninfo.str)
    sessioninfo.str <- gsub(" <br>; \\\\quad\\\\", ",", sessioninfo.str)
    
    parallel.string <- ""
    if(input$parallelize) parallel.string <- "library(doParallel)<br>registerDoParallel()<br>"
    
    paste0("<pre>library(archeofrag) <br>library(igraph) <br>library(foreach)<br>", parallel.string, "</pre>",
           generate.run.code(1, edge.loss = input$edge.loss, vertice.loss = input$vertice.loss), 
           "<br>", 
           generate.run.code(2, edge.loss = input$edge.loss, vertice.loss = input$vertice.loss),
           "<br><h2>Session info</h2>",
           sessioninfo.str
    )
  }) # end reactive
  
  output$r.code <- reactive({r.code()})
  
  observeEvent(input$r.code.copy.button, {
    Rcode.plaintext <- r.code()
    
    Rcode.plaintext <- gsub("<br>", "\n", Rcode.plaintext)
    Rcode.plaintext <- gsub("</?pre>", "", Rcode.plaintext)
    session$sendCustomMessage("txt", Rcode.plaintext)
  })
  
  
  # openMOLE  ----
  # .. UI elements  ----
  
  output$OM.objectsNumber.min.ui <- renderUI({
    numericInput("OM.objectsNumber.min", "minimum", min = 1, step = 1, 
                 value = round(input.graph.params()$n.components / 2, 0))
  })
  
  output$OM.objectsNumber.max.ui <- renderUI({
    numericInput("OM.objectsNumber.max", "maximum", min = 1, step = 1,
                 value =  input.graph.params()$n.components * 10)
  })
  
  output$OM.fragmentsNumber.min.ui <- renderUI({
    numericInput("OM.fragmentsNumber.min", "minimum", min = 1, step = 1, 
                 value =  input.graph.params()$vertices)
  })
  
  output$OM.fragmentsNumber.max.ui <- renderUI({
    numericInput("OM.fragmentsNumber.max", "maximum", min = 1, step = 1,
                 value =  input.graph.params()$vertices * 100)
  })
  
  output$OM.FinalfragmentsCount.sens.ui <- renderUI({
    sliderInput("OM.fragmentsCountOut.sens", 
                paste0("Final fragments count (obs. value: ", input.graph.params()$vertices, ") +/- (%)"), 
                width="100%",
                value = 15, min = 0, max = 50, step = 1)
  })
  
  output$OM.fragmentsBalance.val.ui <- renderUI({
    bal <- input.graph.params()$balance
    if(is.na(bal)) return()
    sliderInput("OM.fragmentsBalance.val", 
                paste0("Fragments balance (obs. value: ", input.graph.params()$balance, ")"),
                min = 0.01, max=0.99, step = 0.01, 
                value = c(bal - .1, bal + .1))
  })
  
  output$OM.objectsBalance.val.ui <- renderUI({
    comp.bal <- input.graph.params()$components.balance
    if(is.na(comp.bal)) return()
    sliderInput("OM.objectsBalance.val", 
                paste0("Initial objects balance (obs. value: ", input.graph.params()$components.balance, ")"),
                min = 0.01, max = 0.99, step = 0.01, 
                value = c(comp.bal - .1, comp.bal + .1))
  })
  
  output$OM.disturbance.val.ui <- renderUI({
    disturbance <- input.graph.params()$disturbance
    if(is.na(input.graph.params()$disturbance)) return()
    disturbance.max <- disturbance + .1
    disturbance.min <- disturbance - .1
    if(disturbance.min <= 0){disturbance.min <- 0.01}
    
    sliderInput("OM.disturbance.val",
                paste0("Disturbance (obs. value: ", input.graph.params()$disturbance, ")"), 
                min = 0, max = 1, step = 0.01, 
                value = c(disturbance.min, disturbance.max))
  })
  
  output$OM.aggregFactor.val.ui <- renderUI({
    agreg <- input.graph.params()$aggreg.factor
    if(is.na(input.graph.params()$aggreg.factor)) return()
    
    sliderInput("OM.aggregFactor.val", 
                paste0("Fragments aggregation (obs. value: ", input.graph.params()$aggreg.factor, ")"),
                min = 0, max = 1, step = 0.01, value = c(0, 1))
  })
  
  output$OM.asymmetric.selection <- renderUI({
    req(input.graph.params())
    units.pair <- names(graph.list())[as.numeric(input$units.pair)]
    
    from1to2  <- gsub("/", "->", units.pair)       
    from2to1 <- gsub("^(.*) / (.*)$", "\\2 -> \\1", units.pair)
    
    eval(parse(text = paste0(
      "selectInput('OM.asymmetric.val', 'Unidirectional transport from unit', ",
      "choices = c('none' = 'none',",
      "'", from1to2, "' = '1',", 
      "'", from2to1, "' = '2',",
      "'", from2to1, ", ", from2to1, "' = '1, 2',",
      "'", "none, ", from2to1, ", ", from2to1, "' = 'none, 1, 2'",
      "),",
      "selected = '", "none, ", from2to1, ", ", from2to1,"', width = '100%')"
    )))
  })
  
  
  # .. code ----
  openMOLE.code <- reactive({
    req(input$OM.asymmetric.val)
    
    
    # .. origin variables ----
    OM.layerNumber.str <- ""
    OM.objectsNumber.str <- ""
    OM.fragmentsNumber.str <- ""
    OM.fragmentsBalance.str <- ""
    OM.objectsBalance.str <- ""
    OM.disturbance.str <- ""
    OM.aggregFactor.str <- ""
    OM.preserveObjectsNumber.str <- ""
    OM.preserveFragmentsBalance.str <- ""
    OM.preserveInterUnitsConnection.str <- ""
    OM.planarGraphsOnly.str <- ""
    OM.asymmetric.str <- ""
    
    OM.layerNumber.str <- paste0("    layerNumber in Seq(", input$OM.layerNumber.val, "),<br>")
    OM.objectsNumber.str <- paste0("    objectsNumber in (", format(input$OM.objectsNumber.min, nsmall = 2), " to ",
                                   format(input$OM.objectsNumber.max, nsmall = 2), "),<br>")
    OM.fragmentsNumber.str <- paste0("    fragmentsNumber in (", format(input$OM.fragmentsNumber.min, nsmall = 2), " to ",
                                     format(input$OM.fragmentsNumber.max, nsmall = 2), "),<br>")
    
    # final fragment count (min / max)
    final.frag.count.adjust <- round(input.graph.params()$vertices * input$OM.fragmentsCountOut.sens / 100, 0)
    finalFragCountMin <- input.graph.params()$vertices - final.frag.count.adjust
    finalFragCountMax <- input.graph.params()$vertices + final.frag.count.adjust
    
    
    OM.finalFragmentsNumberMaxOut.str <- ""
    OM.finalFragmentsNumberMax.map.str <- ""
    OM.finalFragmentsNumberMax.init.str <- ""
    finalFragCountMin.comment <- ""
    
    if(finalFragCountMin != finalFragCountMax){
      finalFragCountMin.comment <- paste0("  // i.e. observed value -",  input$OM.fragmentsCountOut.sens , "%")
      finalFragCountMax.comment <- paste0("  // i.e. observed value +",  input$OM.fragmentsCountOut.sens , "%")
      
      OM.finalFragmentsNumberMaxOut.str <- paste0('  finalFragmentsNumberMax := ', finalFragCountMax, ',',
                                                  finalFragCountMax.comment,
                                                  '<br>') 
      OM.finalFragmentsNumberMax.map.str <- '  inputs += finalFragmentsNumberMax.mapped,<br>'
      OM.finalFragmentsNumberMax.init.str <- 'val finalFragmentsNumberMax = Val[Int]<br>'
    }
    
    OM.finalFragmentsNumberMinOut.str <- paste0('  finalFragmentsNumberMin := ', finalFragCountMin, ',',
                                                finalFragCountMin.comment,
                                                '<br>') 
    
    # preserve object number
    preserveObjectsNumber.str <- unlist(strsplit(input$OM.preserveObjectsNumber.val, split = ", "))
    
    if(length(preserveObjectsNumber.str) > 1){
      OM.preserveObjectsNumber.str <- "    preserveObjectsNumber in TrueFalse,<br>"
    }
    
    # preserve fragments balance
    preserveFragmentsBalance.str <- unlist(strsplit(input$OM.preserveFragmentsBalance.val, split = ", "))
    
    if(length(preserveFragmentsBalance.str) > 1){
      OM.preserveFragmentsBalance.str <- "    preserveFragmentsBalance in TrueFalse,<br>"
    }    
    
    # preserve inter units connection
    preserveInterUnitsConnection.str <- unlist(strsplit(input$OM.preserveInterUnitsConnection.val, split = ", "))
    
    if(length(preserveInterUnitsConnection.str) > 1){
      OM.preserveInterUnitsConnection.str <- "    preserveInterUnitsConnection in TrueFalse,<br>"
    }    
    
    # planarity
    planarGraphOnly.str <- unlist(strsplit(input$OM.planarGraphsOnly.val, split = ", "))
    
    if(length(planarGraphOnly.str) > 1){
      OM.planarGraphsOnly.str <- "    planarGraphsOnly in TrueFalse,<br>"
    }
    
    # asymmetric transport
    asymmetric.val <- gsub("none", "0", input$OM.asymmetric.val)
    asymmetric.str <- as.integer(unlist(strsplit(asymmetric.val, split = ", ")))
    
    if(length(asymmetric.str) > 1){
      OM.asymmetric.str <- paste0("    asymmetricTransport in Seq(", paste(asymmetric.str, collapse = ", "), "),<br>")
    }
    
    # For each variable, 4 strings are defined and used only if the variable is selected as an objective:
    # .init.str: variable declaration
    # .map.str: OM variable mapping
    # .R.str: R code
    # .obj.str: open mole code to declare the variable as an objective
    OM.relationCountOut.obj.str  <- ""
    OM.objectCountOut.obj.str  <- ""
    OM.disturbanceOut.obj.str  <- ""
    OM.objectsBalanceOut.obj.str  <- ""
    OM.fragBalanceOut.obj.str  <- ""
    OM.asymmetricOut.obj.str  <- ""
    OM.aggregFactorOut.obj.str  <- ""
    # OM.weightsumOut.obj.str  <- ""
    OM.cohesion1Out.obj.str  <- ""
    OM.cohesion2Out.obj.str  <- ""
    OM.admixtureOut.obj.str  <- ""
    
    OM.relationCountOut.map.str  <- ""
    OM.objectCountOut.map.str  <- ""
    OM.disturbanceOut.map.str  <- ""
    OM.objectsBalanceOut.map.str  <- ""
    OM.fragBalanceOut.map.str  <- ""
    OM.aggregFactorOut.map.str  <- ""
    # OM.weightsumOut.map.str  <- ""
    OM.cohesion.map.str  <- ""
    OM.cohesion1Out.map.str  <- ""
    OM.cohesion2Out.map.str  <- ""
    OM.admixtureOut.map.str  <- ""
    OM.finalFragmentCountOut.map.str <- ""
    OM.isPlanarOut.map.str <- ""
    
    OM.relationCountOut.R.init.str  <- ""
    OM.objectCountOut.R.init.str  <- ""
    OM.disturbanceOut.R.init.str  <- ""
    OM.objectsBalanceOut.R.init.str  <- ""
    OM.fragBalanceOut.R.init.str  <- ""
    OM.aggregFactorOut.R.init.str  <- ""
    # OM.weightsumOut.R.init.str  <- ""
    OM.cohesion.R.init.str  <- ""
    OM.cohesion1Out.R.init.str  <- ""
    OM.cohesion2Out.R.init.str  <- ""
    OM.admixtureOut.R.init.str  <- ""
    OM.finalFragmentCountOut.R.init.str <- ""
    OM.isPlanarOut.R.init.str <- ""
    
    OM.relationCountOut.R.str  <- ""
    OM.objectCountOut.R.str  <- ""
    OM.disturbanceOut.R.str  <- ""
    OM.objectsBalanceOut.R.str  <- ""
    OM.fragBalanceOut.R.str  <- ""
    OM.aggregFactorOut.R.str  <- ""
    # OM.weightsumOut.R.str  <- ""
    OM.cohesion.R.str  <- ""
    OM.cohesion1Out.R.str  <- ""
    OM.cohesion2Out.R.str  <- ""
    OM.admixtureOut.R.str  <- ""
    OM.finalFragmentCountOut.R.str <- ""
    OM.isPlanarOut.R.str <- ""
    
    OM.relationCountOut.init.str <- ""
    OM.objectCountOut.init.str <- ""
    OM.disturbanceOut.init.str <- ""
    OM.objectsBalanceOut.init.str <- ""
    OM.fragBalanceOut.init.str <- ""
    OM.aggregFactorOut.init.str <- ""
    # OM.weightsumOut.init.str  <- ""
    OM.cohesion1Out.init.str <- ""
    OM.cohesion2Out.init.str <- ""
    OM.admixtureOut.init.str <- ""
    OM.finalFragmentCountOut.init.str <- ""
    OM.isPlanarOut.init.str <- ""
    
    obs.admix <-  round(archeofrag::frag.layers.admixture(graph.selected(), "spatial.variable", verbose = FALSE), 2)
    obs.cohesion <- round(archeofrag::frag.layers.cohesion(graph.selected(), "spatial.variable", verbose = FALSE), 2)
    
    if(input$OM.relationCountOut){ 
      OM.relationCountOut.init.str <- 'val relationCountOut = Val[Int]<br>' 
      OM.relationCountOut.map.str  <- '  outputs += relationCountOut.mapped,<br>'
      OM.relationCountOut.R.init.str <- "            relationCountOut <- -1<br>"
      OM.relationCountOut.R.str <- "                relationCountOut <- frag.params$edges<br>"
      
      OM.relationCountOut.sens <- 0.1
      if(input$OM.relationCountOut.sens != 0){
        OM.relationCountOut.sens <- round(input.graph.params()$edges * input$OM.relationCountOut.sens / 100, 0)
      }
      OM.relationCountOut.obj.str <- paste0("    relationCountOut evaluate \"relationCountOut.map(x => math.abs(x - ",
                                            input.graph.params()$edges, ")).max\" under ", OM.relationCountOut.sens, ",<br>")
    }
    
    if(input$OM.objectCountOut){
      
      OM.objectCountOut.init.str <- 'val objectCountOut = Val[Int]<br>' 
      OM.objectCountOut.map.str  <- '  outputs += objectCountOut.mapped,<br>'
      OM.objectCountOut.R.init.str <- '            objectCountOut   <- -1<br>'
      OM.objectCountOut.R.str <- '                objectCountOut   <- frag.params$n.components<br>'
      
      OM.objectCountOut.sens <- 0.1
      OM.objectCountOut.comment <- ""
      
      if(input$OM.objectCountOut.sens != 0){
        OM.objectCountOut.sens <- round(input.graph.params()$n.components * input$OM.objectCountOut.sens / 100, 0)
        OM.objectCountOut.comment <- paste0("  // i.e. observed value +/-",  input$OM.objectCountOut.sens , "%")
      }
      
      
      OM.objectCountOut.obj.str <- paste0("    objectCountOut evaluate \"objectCountOut.map(x => math.abs(x - ",
                                          input.graph.params()$n.components, ")).max\" under ", OM.objectCountOut.sens, ",",
                                          OM.objectCountOut.comment,
                                          "<br>")
    }
    
    if(input$OM.disturbanceOut){
      OM.disturbanceOut.init.str <- 'val disturbanceOut = Val[Double]<br>' 
      OM.disturbanceOut.map.str  <- '  outputs += disturbanceOut.mapped,<br>'
      OM.disturbanceOut.R.init.str <- '            disturbanceOut   <- -1.0<br>'
      OM.disturbanceOut.R.str <- '                disturbanceOut   <- frag.params$disturbance<br>'
      
      OM.disturbanceOut.sens <- 0.001
      if(input$OM.disturbanceOut.sens != 0){OM.disturbanceOut.sens <- input$OM.disturbanceOut.sens}
      OM.disturbanceOut.obj.str <- paste0("    disturbanceOut evaluate \"disturbanceOut.map(x => math.abs(x - ",
                                          input.graph.params()$disturbance, ")).max\" under ", OM.disturbanceOut.sens, ",<br>")
    }
    
    if(input$OM.objectsBalanceOut){
      OM.objectsBalanceOut.init.str <- 'val objectsBalanceOut = Val[Double]<br>' 
      OM.objectsBalanceOut.map.str  <- '  outputs += objectsBalanceOut.mapped,<br>'
      OM.objectsBalanceOut.R.init.str <- '            objectsBalanceOut <- -1.0<br>'
      OM.objectsBalanceOut.R.str <- '                objectsBalanceOut <- frag.params$components.balance<br>'
      
      OM.objectsBalanceOut.sens <- 0.001
      if(input$OM.objectsBalanceOut.sens != 0){OM.objectsBalanceOut.sens <- input$OM.objectsBalanceOut.sens}
      OM.objectsBalanceOut.obj.str <- paste0("    objectsBalanceOut evaluate \"objectsBalanceOut.map(x => math.abs(x - ",
                                             input.graph.params()$components.balance, ")).max\" under ", OM.objectsBalanceOut.sens, ",<br>")
    }
    
    if(input$OM.fragBalanceOut){
      OM.fragBalanceOut.init.str <- 'val fragBalanceOut = Val[Double]<br>' 
      OM.fragBalanceOut.map.str  <- '  outputs += fragBalanceOut.mapped,<br>'
      OM.fragBalanceOut.R.init.str <- '            fragBalanceOut   <- -1.0<br>'
      OM.fragBalanceOut.R.str <- '                fragBalanceOut   <- frag.params$balance<br>'
      
      OM.fragBalanceOut.sens <- 0.001
      if(input$OM.fragBalanceOut.sens != 0){OM.fragBalanceOut.sens <- input$OM.fragBalanceOut.sens}
      OM.fragBalanceOut.obj.str <- paste0("    fragBalanceOut evaluate \"fragBalanceOut.map(x => math.abs(x - ",
                                          input.graph.params()$balance, ")).max\" under ", OM.fragBalanceOut.sens, ",<br>")
    }
    
    if(input$OM.aggregFactorOut){
      OM.aggregFactorOut.init.str <- 'val aggregationOut = Val[Double]<br>' 
      OM.aggregFactorOut.map.str  <- '  outputs += aggregationOut.mapped,<br>'
      OM.aggregFactorOut.R.init.str <- '            aggregationOut   <- -1.0<br>'
      OM.aggregFactorOut.R.str <- '                aggregationOut   <- frag.params$aggreg.factor<br>'
      
      OM.aggregFactorOut.sens <- 0.001
      if(input$OM.aggregFactorOut.sens != 0){OM.aggregFactorOut.sens <- input$OM.aggregFactorOut.sens}
      OM.aggregFactorOut.obj.str <- paste0("    aggregationOut evaluate \"aggregationOut.map(x => math.abs(x - ",
                                           obs.admix, ")).max\" under ", OM.aggregFactorOut.sens, ",<br>")
    }
    # if(input$OM.weightsumOut) OM.weightsumOut.str <- paste0("weightsumOut delta", input$TODO, "under", OM.weightsumOut.sens, ",<br>")
    
    if(input$OM.cohesion1Out | input$OM.cohesion2Out) {
      OM.cohesion.R.str <- '                cohesion.results <- frag.layers.cohesion(g, \'layer\')<br><br>'
    }
    
    if(input$OM.cohesion1Out) {
      
      OM.cohesion1Out.sens <- 0.0049
      if(input$OM.cohesion1Out.sens != 0){OM.cohesion1Out.sens <- input$OM.cohesion1Out.sens}
      
      OM.cohesion1Out.init.str <- 'val cohesion1Out = Val[Double]<br>' 
      OM.cohesion1Out.map.str  <- '  outputs += cohesion1Out.mapped,<br>'
      OM.cohesion1Out.R.init.str <- '            cohesion1Out     <- -1.0<br>'
      OM.cohesion1Out.R.str <- '                cohesion1Out     <- cohesion.results[1]<br>'
      OM.cohesion1Out.obj.str <- paste0("    cohesion1Out   evaluate \"cohesion1Out.map(x => math.abs(x - ",
                                        obs.cohesion[1], ")).max\" under ", OM.cohesion1Out.sens, ",<br>")
    }
    
    if(input$OM.cohesion2Out){
      
      OM.cohesion2Out.sens <- 0.0049
      if(input$OM.cohesion2Out.sens != 0){OM.cohesion2Out.sens <- input$OM.cohesion2Out.sens}
      
      OM.cohesion2Out.init.str <- 'val cohesion2Out = Val[Double]<br>' 
      OM.cohesion2Out.map.str  <- '  outputs += cohesion2Out.mapped,<br>'
      OM.cohesion2Out.R.init.str <- '            cohesion2Out     <- -1.0<br>'
      OM.cohesion2Out.R.str <- '                cohesion2Out     <- cohesion.results[2]<br>'
      OM.cohesion2Out.obj.str <- paste0("    cohesion2Out   evaluate \"cohesion2Out.map(x => math.abs(x - ",
                                        obs.cohesion[2], ")).max\" under ",  OM.cohesion2Out.sens, ",<br>")
    }
    
    if(input$OM.admixtureOut){
      
      OM.admixtureOut.sens <- 0.0049
      if(input$OM.admixtureOut.sens != 0){OM.admixtureOut.sens <- input$OM.admixtureOut.sens}
      
      OM.admixtureOut.init.str <- 'val admixtureOut = Val[Double]<br>'
      OM.admixtureOut.map.str  <- '  outputs += admixtureOut.mapped,<br>'
      OM.admixtureOut.R.init.str <- '            admixtureOut     <- -1.0<br>'
      
      OM.admixtureOut.R.str <- '                admixtureOut     <- frag.layers.admixture(g, \'layer\')<br>'
      if(input$OM.cohesion1Out | input$OM.cohesion2Out){
        OM.admixtureOut.R.str <- '                admixtureOut     <- 1 - sum(cohesion.results)<br>'
      }
      
      OM.admixtureOut.obj.str <- paste0("    admixtureOut   evaluate \"admixtureOut.map(x => math.abs(x - ",
                                        obs.admix, ")).max\" under ", OM.admixtureOut.sens, ",<br>")
    }
    
    if(input$OM.fragmentsCountOut.sens > 0){
      OM.finalFragmentCountOut.init.str <-   'val finalFragmentCountOut = Val[Int]<br>' 
      OM.finalFragmentCountOut.map.str  <-   '  outputs += finalFragmentCountOut.mapped,<br>'
      OM.finalFragmentCountOut.R.init.str <- '            finalFragmentCountOut <- -1.0<br>'
      OM.finalFragmentCountOut.R.str <-      '                finalFragmentCountOut <- frag.params$vertices <br>'
    }
    
    
    if((length(planarGraphOnly.str) > 1)){
      OM.isPlanarOut.init.str <-   'val isPlanarOut = Val[Boolean]<br>' 
      OM.isPlanarOut.map.str  <-   '  outputs += isPlanarOut.mapped,<br>'
      OM.isPlanarOut.R.init.str <- '            isPlanarOut      <- -1.0<br>'
      OM.isPlanarOut.R.str <-      '                isPlanarOut      <- frag.params$planar <br>'
    }
    
    
    
    get.param.str <- ""
    if(input$OM.relationCountOut | input$OM.objectCountOut | input$OM.disturbanceOut | input$OM.objectsBalanceOut | input$OM.fragBalanceOut | input$OM.aggregFactorOut){
      get.param.str <- '                frag.params      <- frag.get.parameters(g, \'layer\')<br>'
    }
    
    # Default initialisation values for ranges: by default, the value read on the studied graph. However, if the values selected by the user are equal, replace the default value by this selected value
    fragmentsBalance.default <- input.graph.params()$balance
    if(input$OM.fragmentsBalance.val[1] == input$OM.fragmentsBalance.val[2]){
      fragmentsBalance.default <- input$OM.fragmentsBalance.val[1]
    }
    
    objectsBalance.default <- input.graph.params()$components.balance 
    if(input$OM.objectsBalance.val[1] == input$OM.objectsBalance.val[2]){
      objectsBalance.default <-   input$OM.objectsBalance.val[1]
    }
    
    disturbance.default <- input.graph.params()$disturbance 
    if(input$OM.disturbance.val[1] == input$OM.disturbance.val[2]){
      disturbance.default <-   input$OM.disturbance.val[1]
    }
    
    aggregFactor.default <- 0 # input.graph.params()$aggreg.factor 
    if(input$OM.aggregFactor.val[1] == input$OM.aggregFactor.val[2]){
      aggregFactor.default <-  input$OM.aggregFactor.val[1]
    }
    
    
    # check whether ranges of value are available for origins variables
    if(input$OM.fragmentsBalance.val[1] != input$OM.fragmentsBalance.val[2]){
      OM.fragmentsBalance.str <- paste0("    fragmentsBalance in (", input$OM.fragmentsBalance.val[1], " to ",
                                        input$OM.fragmentsBalance.val[2], "),<br>")
    }
    
    if(input$OM.objectsBalance.val[1] != input$OM.objectsBalance.val[2]){
      OM.objectsBalance.str <- paste0("    objectsBalance in (", input$OM.objectsBalance.val[1], " to ",
                                      input$OM.objectsBalance.val[2], "),<br>")
    }
    
    if(input$OM.disturbance.val[1] != input$OM.disturbance.val[2]){ 
      OM.disturbance.str <- paste0("    disturbance in (", input$OM.disturbance.val[1], " to ",
                                   input$OM.disturbance.val[2], "),<br>")
    }
    
    if(input$OM.aggregFactor.val[1] != input$OM.aggregFactor.val[2]){ 
      OM.aggregFactor.str <- paste0("    aggregation in (", input$OM.aggregFactor.val[1], " to ",
                                    input$OM.aggregFactor.val[2], "),<br>")
    }
    
    # nfrag string, determining the number of fragments to remove
    frag.reduce.str <- paste0(
      '                g <- frag.graph.reduce(graph = g,<br>',
      '                                       n.frag.to.remove = length(g) - finalFragmentsNumberMin,<br>')
    
    if(finalFragCountMin != finalFragCountMax){
      frag.reduce.str <- paste0(
        '                n.frag <- igraph::gorder(g) - sample(seq.int(finalFragmentsNumberMin, finalFragmentsNumberMax), 1)<br>',
        '                g <- frag.graph.reduce(graph = g,<br>',
        '                                       n.frag.to.remove = n.frag,<br>')
    }
    
    frag.reduce.str <- paste0(frag.reduce.str,
                              '                                       conserve.objects.nr = preserveObjectsNumber,<br>',
                              '                                       conserve.fragments.balance = preserveFragmentsBalance,<br>',
                              '                                       conserve.inter.units.connection = preserveInterUnitsConnection)<br>')
    
    # .. settings ----
    OM.islands.str <- ""
    if(input$OM.islands > 0){
      OM.islands.str <- paste0(" by Island(", input$OM.islands, " minutes) ")
    }
    
    # .. model ----
    om.code <- paste0('<pre>',
                      '// Input values<br>',
                      'val layerNumber = Val[Int]<br>',
                      'val objectsNumber = Val[Int]<br>',
                      'val fragmentsNumber = Val[Int]<br>',
                      'val finalFragmentsNumberMin = Val[Int]<br>',
                      OM.finalFragmentsNumberMax.init.str,
                      'val objectsBalance = Val[Double]<br>',
                      'val fragmentsBalance = Val[Double]<br>',
                      'val disturbance = Val[Double]<br>',
                      'val aggregation = Val[Double]<br>',
                      'val asymmetricTransport = Val[Int]<br>',
                      'val planarGraphsOnly = Val[Boolean]<br>',
                      'val preserveObjectsNumber = Val[Boolean]<br>',
                      'val preserveFragmentsBalance = Val[Boolean]<br>',
                      'val preserveInterUnitsConnection = Val[Boolean]<br>',
                      'val seed = Val[Int]<br>',
                      '<br>',
                      '// Output values<br>',
                      'val seedOut = Val[Int]<br>',
                      OM.cohesion1Out.init.str,
                      OM.cohesion2Out.init.str,
                      OM.admixtureOut.init.str,
                      OM.relationCountOut.init.str,
                      OM.objectCountOut.init.str,
                      OM.objectsBalanceOut.init.str,
                      OM.fragBalanceOut.init.str,
                      OM.disturbanceOut.init.str,
                      OM.aggregFactorOut.init.str,
                      OM.finalFragmentCountOut.init.str,
                      OM.isPlanarOut.init.str,
                      '<br>',
                      'val local = LocalEnvironment(', input$OM.parallelize, ')  // Number of cores to use. Adjust as needed<br>',
                      '<br>',
                      'val archeofrag =  RTask(<br>',
                      '//  containerSystem = SingularityFlatImage(), // optionnal <br>',
                      '  script = """<br>',
                      '            library(archeofrag)<br>',
                      '            # Declare default values:<br>',
                      OM.cohesion1Out.R.init.str,
                      OM.cohesion2Out.R.init.str,
                      OM.admixtureOut.R.init.str,
                      OM.relationCountOut.R.init.str,
                      OM.objectCountOut.R.init.str,
                      OM.objectsBalanceOut.R.init.str,
                      OM.disturbanceOut.R.init.str,
                      OM.fragBalanceOut.R.init.str,
                      OM.aggregFactorOut.R.init.str,
                      OM.finalFragmentCountOut.R.init.str,
                      OM.isPlanarOut.R.init.str,
                      '<br>',
                      '            set.seed(seed)<br>',
                      '            seedOut <- seed<br>',
                      '            try({<br>',
                      '                # Generate fragmentation graph:<br>',
                      '                g <- frag.simul.process(initial.layers = layerNumber,<br>',
                      '                                        n.components = objectsNumber,<br>',
                      '                                        vertices = fragmentsNumber,<br>',
                      '                                        edges = Inf,<br>',
                      '                                        balance = fragmentsBalance,<br>',
                      '                                        components.balance = objectsBalance,<br>',
                      '                                        disturbance = disturbance,<br>',
                      '                                        aggreg.factor = aggregation,<br>',
                      '                                        asymmetric.transport.from = asymmetricTransport,<br>',
                      '                                        planar = planarGraphsOnly <br>',
                      '                                        )<br>',
                      '                # Randomly delete fragments:<br>',
                      frag.reduce.str,
                      
                      '                # compute edge weights:<br>',
                      '                g <- frag.edges.weighting(g, \'layer\')<br><br>',
                      '                # Measure values:<br>',
                      get.param.str,
                      OM.cohesion.R.str,
                      OM.cohesion1Out.R.str,
                      OM.cohesion2Out.R.str,
                      OM.admixtureOut.R.str,
                      OM.relationCountOut.R.str,
                      OM.objectCountOut.R.str,
                      OM.objectsBalanceOut.R.str,
                      OM.disturbanceOut.R.str,
                      OM.fragBalanceOut.R.str,
                      OM.aggregFactorOut.R.str,
                      OM.finalFragmentCountOut.R.str,
                      OM.isPlanarOut.R.str,
                      '            }, silent = FALSE)<br>',
                      '            """,<br>',
                      '  install = Seq(<br>',
                      '    """R --slave -e \'install.packages("BiocManager") ; library("BiocManager") ; BiocManager::install("RBGL")\' """,<br>',
                      '    """R --slave -e \'install.packages("remotes", dependencies = TRUE)\' """,<br>',
                      '    """R --slave -e \'library(remotes); remotes::install_github("sebastien-plutniak/archeofrag", force = TRUE)\' """<br>',
                      '  )<br>',
                      ') set (<br>',
                      '  inputs += seed.mapped,<br>',
                      '  inputs += objectsNumber.mapped,<br>',
                      '  inputs += fragmentsNumber.mapped,<br>',
                      '  inputs += finalFragmentsNumberMin.mapped,<br>',
                      OM.finalFragmentsNumberMax.map.str,
                      '  inputs += preserveObjectsNumber.mapped,<br>',
                      '  inputs += preserveFragmentsBalance.mapped,<br>',
                      '  inputs += preserveInterUnitsConnection.mapped,<br>',
                      '  inputs += fragmentsBalance.mapped,<br>',
                      '  inputs += objectsBalance.mapped,<br>',
                      '  inputs += disturbance.mapped,<br>',
                      '  inputs += layerNumber.mapped,<br>',
                      '  inputs += aggregation.mapped,<br>',
                      '  inputs += planarGraphsOnly.mapped,<br>',
                      '  inputs += asymmetricTransport.mapped,<br>',
                      '  outputs += seedOut.mapped,<br>',
                      OM.cohesion1Out.map.str,
                      OM.cohesion2Out.map.str,
                      OM.admixtureOut.map.str,
                      OM.relationCountOut.map.str,
                      OM.objectCountOut.map.str,
                      OM.objectsBalanceOut.map.str,
                      OM.disturbanceOut.map.str,
                      OM.fragBalanceOut.map.str,
                      OM.aggregFactorOut.map.str,
                      OM.finalFragmentCountOut.map.str,
                      OM.isPlanarOut.map.str,
                      '<br>  // Default settings:<br>',
                      '  seed := 1,<br>',
                      '  layerNumber := 1,<br>',
                      '  preserveObjectsNumber := ', preserveObjectsNumber.str[1], ',<br>',
                      '  preserveFragmentsBalance := ', preserveFragmentsBalance.str[1], ',<br>',
                      '  preserveInterUnitsConnection := ', preserveInterUnitsConnection.str[1], ',<br>',
                      '  asymmetricTransport := ', asymmetric.str[1], ',<br>',
                      '<br>  // Default values, based on the studied graph:<br>',
                      '  objectsNumber := ', input.graph.params()$n.components, ',<br>',
                      '  fragmentsNumber := ', input.graph.params()$vertices, ',<br>', 
                      OM.finalFragmentsNumberMinOut.str, 
                      OM.finalFragmentsNumberMaxOut.str, 
                      '  objectsBalance := ', objectsBalance.default, ',<br>', 
                      '  fragmentsBalance := ', fragmentsBalance.default, ',<br>', 
                      '  disturbance := ', disturbance.default, ',<br>', 
                      '  aggregation := ', aggregFactor.default, ',<br>', 
                      '  planarGraphsOnly := ', planarGraphOnly.str[1], '<br>',
                      ')<br>',
                      '<br>',
                      '<br>',
                      '// model settings<br>',
                      'HDOSEEvolution(<br>',
                      '  evaluation = archeofrag,<br>',
                      '  parallelism = ', input$OM.parallelize, ',                  //  nr of workers for parallelization. Adjust as needed<br>',
                      '  termination = ', input$OM.replications, ',                  //  nr of executions. Adjust as needed<br>',
                      '  origin = Seq(<br>',   # .... origin ----
                      OM.layerNumber.str,
                      OM.objectsNumber.str,
                      OM.fragmentsNumber.str,
                      OM.fragmentsBalance.str,
                      OM.objectsBalance.str,
                      OM.disturbance.str,
                      OM.aggregFactor.str,
                      OM.asymmetric.str,
                      OM.preserveObjectsNumber.str,
                      OM.preserveFragmentsBalance.str,
                      OM.preserveInterUnitsConnection.str,
                      OM.planarGraphsOnly.str,
                      '  ),<br>',
                      '  objective = Seq(<br>', # .... objective ----
                      OM.cohesion1Out.obj.str,
                      OM.cohesion2Out.obj.str,
                      OM.admixtureOut.obj.str,
                      OM.relationCountOut.obj.str,
                      OM.objectCountOut.obj.str,
                      OM.disturbanceOut.obj.str,
                      OM.aggregFactorOut.obj.str,
                      OM.objectsBalanceOut.obj.str,
                      OM.fragBalanceOut.obj.str,
                      '  ),<br>',
                      '  stochastic = Stochastic(seed = seed)<br>',
                      ') ', OM.islands.str,
                      'hook (workDirectory / "hdose-results", frequency = 100) on local // adjust execution machine',
                      "</pre>")
    
    gsub("\\(0 ", "\\(0.0 ", om.code)   # format 0 values as double for openMOLE
  }) # end reactive
  
  output$openMOLE.code <- reactive({openMOLE.code()})
  
  observeEvent(input$OMcode.copy.button, {
    OMCode.plaintext <- openMOLE.code()
    
    OMCode.plaintext <- gsub("<br>", "\n", OMCode.plaintext)
    OMCode.plaintext <- gsub("</?pre>", "", OMCode.plaintext)
    
    session$sendCustomMessage("txt", OMCode.plaintext)
  })
  
  
  # DATASETS ----
  get.data.comment <- function(dataname, comm.index){
    eval(parse(text = paste0("comment(archeofrag::", dataname, ")[", comm.index, "]")))
  }
  
  refit.summary <- data.frame(
    "Name" = sapply(fragments.datasets, get.data.comment, 1),
    "Fragments" = NA,
    "Relations" = NA,
    "Material" = tolower(sapply(fragments.datasets, get.data.comment, 2)),
    "Period" = sapply(fragments.datasets, get.data.comment, 3),
    "Spatial variables" = as.numeric(sapply(fragments.datasets, get.data.comment, 4)),
    "doi" = sapply(fragments.datasets, function(x) paste0("<a href=https://doi.org/",
                                                          get.data.comment(x, 5),
                                                          " target=_blank title='Click to access it.' >", 
                                                          get.data.comment(x, 5),
                                                          "</a>")),
    "doi.raw" = sapply(fragments.datasets, get.data.comment, 5)
  )
  row.names(refit.summary) <- seq_len(nrow(refit.summary))
  
  g_list <- lapply(seq_len(length(connection.datasets)), function(x){
    eval(parse(text = paste0("g <- archeofrag::make_frag_object(cr = archeofrag::", connection.datasets[x],
                             ", fragments=archeofrag::", ... =   fragments.datasets[x], ")" )))
    g <- archeofrag::make_cr_graph(g)
    g
  })
  
  refit.summary$Fragments <- sapply(g_list, igraph::gorder)
  refit.summary$Relations <- sapply(g_list, igraph::gsize)
  
  output$datasetsTab <- DT::renderDT({ 
    DT::datatable(refit.summary[, -8], rownames = TRUE,
                  escape = seq(3, 6),
                  style = "default",
                  selection = 'single',
                  options = list(dom = 't', pageLength = nrow(refit.summary))
    )
  })
  
  observeEvent(input$use_example, {
    row.id <- which(unique(data.names) == input$use_example)
    DT::selectRows(DT::dataTableProxy("datasetsTab"), row.id)
  })
  
  ## dl datasets table ----
  output$datasets.download <- downloadHandler(
    filename =  paste0("archeofrag-datasets.csv"),
    content = function(file) {
      utils::write.csv(refit.summary[, -7], file, row.names = TRUE)
    }
  )
  
  ## update dataset drop-list menu selection ----
  observeEvent(input$datasetsTab_rows_selected, {
    updateSelectInput(session,
                      "use_example", "Load example data", 
                      choices = c("-", data.names, use.names=FALSE), 
                      selected = data.names[input$datasetsTab_rows_selected]
    )
  })
  
  # FIGURES to zoom in -----
  output$workflow <- renderUI({tags$img(src = 'www/workflow.png', width = 500, align="center")})
  output$hypotheses6 <- renderUI({tags$img(src = 'www/simulation-6-hypotheses.png', width = 500, align="center")})
  
  
} # end server
