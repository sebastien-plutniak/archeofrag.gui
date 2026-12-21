
# archeofrag.gui 1.3.0
Released: 2026-12-18

* Tabs are renamed and reorganised.
* New 'Robustness analysis' tab, to test the stability of cohesion measures to missing information.
* In the visualisation tab, coordinates can be used to plot the fragmentation graph.
* Bug fix: isolated nodes are now removed in single spatial unit graphs.   
* Revise seed management in 'Site formation simulation', ensuring identical results from parallel and sequential computation.
* Add dataset selection from the 'Datasets' tab.
* In the 'Simulation' / 'Alteration > Excavation' tab, new option to constraint the edge number of the simulated graphs.
* Built-in documentation is revised and expanded, including new figures.
* Add unitary tests about the internal `make_rubish_data()` function.

# archeofrag.gui 1.2.0
Released: 2026-09-16

* Use the new function `archeofrag::frag.cohesion.ranking()` instead of built-in similar code.
* Exploration of the full graph, with no selection of spatial variable, is now possible and set as the default setting.
* Fragmentation graphs with only one spatial unit can now display be processed. Results from `archeofrag::frag.layers.cohesion()` are displayed.
* New internal `.check_weighting_variable()` functions.
* New 'Datasets' tab displaying summary information about 'archeofrag' embedded datasets.
* Significantly improved 'Spatial units optimisation' performances.
* Data export to the 'fabryka' application for spatial orientation analysis. 

# archeofrag.gui 1.1.4
Released: 2026-01-08

* In 'Spatial units optimisation', add mean and standard deviation for admixture. 
* Fix 'generate.rubish()' according to the new 'igraph' constraint on vertices name type.
* Fix error in spatial units ranking when parallelization isn't used.
* Add the `n.cores` parameter to control the number of cores to register for parallelization.

# archeofrag.gui 1.1.3

* Replace the admixture table in 'Measurements' tab by a dissimilarity matrix and add a download button. Add Baker's Gamme index. Improve entanglement computation.
* In the 'Measurements' tab, add new function to rank the spatial units based on their relative cohesion values.   
* Small changes in the openMOLE code generator. 

# archeofrag.gui 1.1.2
Released: 2025-05-27

* In the 'Spatial units optimisation' tab, the code has been optimised (including the use of the heap permutation algorithm) and the maximum number of spatial units to merge is set to 8 (versus 7 before).

# archeofrag.gui 1.1.1
Released: 2025-05-12

* In the 'Measurements' tab, the simple dendrogram is replaced by a tanglegram. Entanglement and cophenetic correlation are reported.
* A variable and its values can be optionally selected to subset the dataset.

# archeofrag.gui 1.1.0
Released: 2025-04-10

* Add R session information in 'R code' tab. 
* Display information about embedded datasets in 'Measurements' tab.
* Add new functionalities: 'Spatial units optimisation' to explore solutions of spatial units merging and merge spatial units.

# archeofrag.gui 1.0.0
Released: 2025-03-09

* Add code generation for the openMOLE platform.
* Add support for reproducibility, using the doRNG package.
* Plots for object count and fragment count are displayed, if relevant, in simulation results.
* The choice of the clustering method in the 'Measurements' tab is now possible.
* Updated and extended built-in documentation.

# archeofrag.gui 0.1.0
Released: 2024-12-19

* First release.

