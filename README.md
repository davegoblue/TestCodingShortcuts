# TestCodingShortcuts
Testing some coding shortcuts that I will want to use later in R

A few things that I want to learn how to implement in R based on what I have seen on the internet

* equivalents for MATCH and VLOOKUP, including the interval (non-exact) portions
* SET BY and MERGE BY (using dplyr or plyr?)
* normalizing and denormalizing data (tidy principles, using tidyr)
* sorting
* expanding knowledge of the base graphing package


All simple things to do, but knowing these will advance my capabilities in R
  
### Contents as of 17-FEB-2016  
* Exercise001 is for a general algorithm for lookups, aggregation/calculation, and graphing  
* TaverasRforExcel is for expanding on tips and tricks from Taveras (author of "R for Excel") with some of my explorations  

### Expansions week of 22-FEB-2016  
* Exercise002 is for simplifying the Exercise001 code  
* Exercise003 is for adding to the Exercise002 code the ability to calculate all possible outcomes  
* CheckSDPopSamp is for showing the sample vs. population calculations for variance and standard deviation  
  
### Expansions week of 04-APR-2016  
* RiskRuin_v001 uses exponents to calculate risk of ruin for games with integer outcomes  
* RiskRuin_v001 compares theory with simulation  
* RiskRuin_v001 compares theory with two forms of simulation (simulations very close, theory somewhat more conservative); next step is to optimize memory so this can be run for a larger number of attempts  
* RiskRuin_v001 corrected algorithm for finding p to solve polynomial when first run finds an inflection point prior to nBuckets  
* RiskRuin_v002 created to split processing in to chunks for better memory management; can run for very large N now; next step is to investigate whether speed can be further optimized  
  
### Expansions week of 11-APR-2016  
* RiskRuin_v002 converts graph to log10 scale and adds Chi-squared goodness of fit test  
* RiskRuin_v002 increases nPerTrial to 2.0 million and uses exactly 1% for cb    
* RiskRuin_v002 shows initial details of the some behind n*rr1^n (component of mean) and n^2*rr1^n (component of sd)  
  
### Expansions week of 25-APR-2016  
* RiskRuin_v002 adds proc.time() -- total is ~150 seconds for 2 * 2000 * 200000  
* RiskRuin_v002 back to 2 * 2000 * 2000000 -- total is ~1600 seconds  
* Created RiskRuin_v002.Rmd and RiskRuin_v002.html  
* Modified for 2 simulations, each of 2000 trials on 3 million hands - 36 minutes  
* Created RiskRuin_v002a.Rmd and RiskRuin_v002a.html to diagnose time by sub-component of calcOutcomes  
* Created RiskRuin_v002b.Rmd and RiskRuin_v002b.html to pre-process calcOutcomes for parallel attempts  
* Modified RiskRuin_v002b.Rmd and RiskRuin_v002b.html to run parallel - using 3 clusters cuts total run time ~50%  
  
### Expansions week of 02-MAY-2016  
* RiskRuin_v002b adds user-supplied flag for runParallel and time diagnostics (only if runParallel==FALSE)    
* Paired loops of 40 million (one no cb, and one with cb) take ~16 seconds each if not in parallel    
* Created TestParallel_v001 to look at the "sunk cost" timing for parallel vs. sequential in a simulation  
* TestParallel_v001 runs sequential, 3 parallel clusters doing 300% of total sequential work, and 3 parallel clusters doing 100% of total sequential work  
* TestParallel_v001 expanded to do 300% base work (due vecLen x3) and 900% base work (due vecLen x3 and nRuns x3)  
* TestParallel_v002 created to set cache=TRUE for all the calculations in TestParallel_v001  
* TestParallel_v002 invetsigates using 1-4 parallel clusters and comparing run times  
* TestParallel_v002 invetsigates using 1-5 parallel clusters, caches results, and plots elapsed time vs. # clusters  
* TestParallel_v002 invetsigates using 1-8 parallel clusters, caches results, and plots elapsed time vs. # clusters  
* TestParallel_v003 re-runs using 1-8 parallel clusters and preps for randomForest benchmarking    
* TestParallel_v003 runs randomForest sequentially using both the 10-fold cv and the 10-run bootstrap  
* TestParallel_v003 runs randomForest with 2 parallel clusters using both the 10-fold cv and the 10-run bootstrap  
* TestParallel_v003 runs randomForest with 3 parallel clusters using both the 10-fold cv and the 10-run bootstrap  
* TestParallel_v003 graphs accuracy impact of cv vs. bootstrap and sequential vs. parallel  
* TestParallel_v003 investigates efficiency of parallel for 10-fold cv on a much larger randomForest  
* TestParallel_v003 summarized for future reference    
  
### Expansions week of 09-MAY-2016  
* AssociativeArrays_v001 is an initial exploration of using the hash table to speed up lookups in R      

### Expansions week of 16-MAY-2016  
* Wizard001_v001 is an initial exploration of an algorithm displayed on the Wizard of Odds page  
  
### Expansions week of 20-JUN-2016  
* AssociativeArrays_v001 creates an associative array of word counts, similar to a dictionary in Python, then puts back together the appropriate key-value paris  
* AssociativeArrays_v001 shows an example of character lookups in a hashed environment    
* AssociativeArrays_v001 reproduces the Python word count dictionary on romeo-full.txt  
* AssociativeArrays_v001 reproduces the Python word count dictionary on tomsawyer_74.txt  
* AssociativeArrays_v001 compares run times by approach on tomsawyer_74.txt  
* AssociativeArrays_v001 explores words available in OED_from_Github.txt  
* AssociativeArrays_v001 searched for words in tomsawyer_74.txt in OED_from_Github.txt  
  
### Expansions week of 27-JUN-2016  
* AssociativeArrays_v001 updates word searches in tomsawyer_74.txt in OED_from_Github.txt  
* AssociativeArrays_v001 changes regular expressions to improve word searches in tomsawyer_74.txt in OED_from_Github.txt  
* AssociativeArrays_v001 further improves word searches in tomsawyer_74.txt in OED_from_Github.txt  
* AssociativeArrays_v001 explores word mismatches from tomsawyer_74.txt in OED_from_Github.txt  
* AssociativeArrays_v001 refines word matching from tomsawyer_74.txt in OED_from_Github.txt  
* RiskRuin_v003_DDB96_0200cb refines the risk of ruin program to look at 9/6 DDB with 2.00% cb  
* RiskRuin_v003_DDB96_0250cb refines the risk of ruin program to look at 9/6 DDB with 2.50% cb  

### Expansions week of 04-JUL-2016  
* RiskRuin_v003_DDB96_0250cb slightly adjusted for fixing typos  
* RiskRuin_v003_JB96_0200cb refines the risk of ruin program to look at 9/6 JB with 2.00% cb  
* RiskRuin_v003_BP85_0200cb refines the risk of ruin program to look at 8/5 BP with 2.00% cb  
* RiskRuin_v003_JB95_0200cb refines the risk of ruin program to look at 9/5 JB with 2.00% cb  
* RiskRuin_v003_Comparisons refines the risk of ruin program to compare various base games and cb  
* DataCamp_Insights_v001 captures a few key insights from "Introduction to R"  
* DataCamp_Insights_v001 captures additional insights from "Introduction to R" and "Intermediate R"  
* DataCamp_Insights_v001 finalizes key insights from "Introduction to R" and "Intermediate R"  
* DataCamp_Insights_v001 captures initial insights from "Writing Functions in R"  

### Expansions week of 11-JUL-2016  
* DataCamp_Insights_v001 captures additional insights from "Writing Functions in R"  
* DataCamp_Insights_v001 captures library(purrr) insights from "Writing Functions in R"  
* DataCamp_Insights_v001 finalizes documenting insights from "Writing Functions in R"  
* DataCamp_Insights_v001 captures initial notes on reading flat files and Excel files from "Reading Data in to R"  
* DataCamp_Insights_v001 captures initial notes on reading files from other statistical software in "Reading Data in to R"  
* DataCamp_Insights_v001 captures initial notes on using relational databases (SQL) in "Reading Data in to R"  
* DataCamp_Insights_v001 captures initial notes on reading web data in "Reading Data in to R"  

### Expansions week of 18-JUL-2016  
* DataCamp_Insights_v001 captures initial notes on "Cleaning Data in R"  
* DataCamp_Insights_v001 captures library(tidyr) notes from "Cleaning Data in R"  
* DataCamp_Insights_v001 captures remaining notes (lubridate, stringr) from "Cleaning Data in R"  
* DataCamp_Insights_v001 captures initial notes from "Data Manipulation with dplyr"  
* DataCamp_Insights_v001 captures additional notes from "Data Manipulation with dplyr"  
* DataCamp_Insights_v001 captures additional notes (filter, arrange) from "Data Manipulation with dplyr"  
* DataCamp_Insights_v001 captures additional notes (summarize, pipe/chain) from "Data Manipulation with dplyr"  
  
### Expansions week of 25-JUL-2016  
* DataCamp_Insights_v001 captures additional notes (group_by, database connections) from "Data Manipulation with dplyr"  
* DataCamp_Insights_v001 captures initial notes (basic syntax) from "Data Manipulation with data.table"  
* DataCamp_Insights_v001 captures additional notes from "Data Manipulation with data.table"  
* DataCamp_Insights_v001 captures remaining notes from "Data Manipulation with data.table"  
* DataCamp_Insights_v001 captures initial notes from "Data Visualization with ggplot (part 1)"  
* DataCamp_Insights_v001 captures additional notes from "Data Visualization with ggplot (part 1)"  
* DataCamp_Insights_v001 captures additional notes (aestehetics) from "Data Visualization with ggplot (part 1)"  

### Expansions week of 01-AUG-2016  
* DataCamp_Insights_v001 captures additional notes (geometries) from "Data Visualization with ggplot (part 1)"  
* DataCamp_Insights_v001 finalizes notes (qplot, wrap-up) from "Data Visualization with ggplot (part 1)"  
* DataCamp_Insights_v001 captures initial notes (statistics layer) from "Data Visualization with ggplot (part 2)"  
* DataCamp_Insights_v001 captures additional notes (coordinates, facets) from "Data Visualization with ggplot (part 2)"  
* DataCamp_Insights_v001 captures additional notes (themes) from "Data Visualization with ggplot (part 2)"  
* DataCamp_Insights_v001 captures additional notes (best practices) from "Data Visualization with ggplot (part 2)"  
* DataCamp_Insights_v001 captures additional notes (case study background) from "Data Visualization with ggplot (part 2)"  

### Expansions week of 08-AUG-2016  
* DataCamp_Insights_v001 captures initial notes (background) from "Data Visualization with ggvis"  
* DataCamp_Insights_v001 captures additional notes (layers) from "Data Visualization with ggvis"  
* DataCamp_Insights_v001 captures additional notes (visualizations) from "Data Visualization with ggvis"  
* DataCamp_Insights_v001 captures additional notes (interactivity) from "Data Visualization with ggvis"  
* DataCamp_Insights_v001 captures final notes (axes, scales, etc.) from "Data Visualization with ggvis"  
* DataCamp_Insights_v001 edited in preparation for additional notes going in to a new file  
* AdditionalCoding_v001 created to start looking at card games (Three Card Poker)  

### Expansions week of 15-AUG-2016  
* AdditionalCoding_v001 adapted for baseline of 5-card games  
* AdditionalCoding_v001 calculates all baseline 5-card values, and makes a random sample of 100 single-card replacements  
* AdditionalCoding_v001 experiments with data.table for key lookups  
* AdditionalCoding_v001 experiments with hash tables for key lookups  
* AdditionalCoding_v001 adds a few plots (ggplot2) for initial hand types  
* AdditionalCoding_v001 experiments further with data.table for the lookups   
* AdditionalCoding_v001 compares run times for data.table and hash tables for the lookups     

### Expansions week of 22-AUG-2016  
* DataCamp_Insights_v001 includes Module 01 practice examples from Intermediate R  
* AdditionalCoding_v001 experiments with additional methods for the hash table  
* AdditionalCoding_v001 experiments with array0, array4, and array5 from the Wizard of Odds Methodology  
* AdditionalCoding_v001 experiments with array3 from the Wizard of Odds Methodology  
* AdditionalCoding_v001 populates array3 by slightly adapting the Wizard of Odds Methodology  
* AdditionalCoding_v001 populates array2, though the process needs additional optimization for run-time  
* AdditionalCoding_v001 works through the conversion of any given 2-4 cards to an index for future functions    

### Expansions week of 29-AUG-2016  
* AdditionalCoding_v001 implements the re-draw of 1-4 cards using the key functions    
* AdditionalCoding_v002 keeps the most salient components of AdditionalCoding_v001 for next steps  
* AdditionalCoding_v002 populates and control-total checks array1-array5  
* AdditionalCoding_v002 assesses all hands assuming re-draws can replace the cards thrown away  
* AdditionalCoding_v002 assesses the 1-card redraws assuming no replacement  
* AdditionalCoding_v002 assesses the 2-card redraws assuming no replacement  
* AdditionalCoding_v002 assesses the combined impact of 1-card draws and 2-card redraws both assuming no replacement  

### Expansions week of 05-SEP-2016  
* AdditionalCoding_v002 assesses the 3-card redraws assuming no replacement  
* AdditionalCoding_v002 assesses the combined impact of 1/2/3-card redraws all assuming no replacement
* AdditionalCoding_v002 assesses the 4-card redraws assuming no replacement  
* AdditionalCoding_v002 assesses the combined impact of 1/2/3/4-card redraws all assuming no replacement  
* AdditionalCoding_v002 assesses the 5-card redraws assuming no replacement  
* AdditionalCoding_v002 assesses the combined impact of 1/2/3/4/5-card redraws all assuming no replacement  
* AdditionalCoding_v003 initialized to look at improvements to speed and readability  
* AdditionalCoding_v003 speed increased for initial set-up components  
  
### Expansions week of 12-SEP-2016  
* AdditionalCoding_v003 tests the indexing and combinatorics set-up  
* AdditionalCoding_v003 tests the no replacement hands  
* AdditionalCoding_v003 creates weighted non-duplicates for Quads, Full Houses, and Trips  
* AdditionalCoding_v003 creates weighted non-duplicates for Two Pair  
* AdditionalCoding_v003 creates weighted non-duplicates for One Pair  
* AdditionalCoding_v003 creates weighted non-duplicates for No Pair  
* AdditionalCoding_v003 integrates and summarized weighted non-duplicated hands (flushes not yet working right)  
* AdditionalCoding_v003 integrates and summarizes weighted non-duplicated hands (flushes fixed)  

### Expansions week of 19-SEP-2016  
* AdditionalCoding_v003 investigates optimal holds based on non-duplicated data  
* AdditionalCoding_v003 adjusts hand valuations  
* AdditionalCoding_v003 explores initial matrix creation  
* AdditionalCoding_v003 explores initial matrix classification  
* AdditionalCoding_v003 explores initial hand type classification  
* AdditionalCoding_v003 explores array creation  
* AdditionalCoding_v003 pre-sets the indices for the arrays  

### Expansions week of 26-SEP-2016  
* AdditionalCoding_v004 sets up the 11-step process  
* AdditionalCoding_v004 creates indices/arrays for array5 and array4  
* AdditionalCoding_v004 creates indices/arrays for array3  
* AdditionalCoding_v004 creates indices/arrays for array2 and array1 and array0  
* AdditionalCoding_v004 creates ev0-ev5 for expected values by index  
* AdditionalCoding_v004 creates weighted non-duplicate hands for assessing drawing potential  
* AdditionalCoding_v004 creates weighted non-duplicate hands for draw-0 and draw-1    
* AdditionalCoding_v004 creates weighted non-duplicate hands for draw-2    
  
### Expansions week of 03-OCT-2016  
* AdditionalCoding_v004 creates weighted non-duplicate hands for draw-3    
* AdditionalCoding_v004 creates weighted non-duplicate hands for draw-4    
* AdditionalCoding_v004 creates weighted non-duplicate hands for draw-5    
* AdditionalCoding_v004 calculates the best holds as well as the overall game EV    
* AdditionalCoding_v004 calculates the best holds and EV for dealt RF/SF/Quad/FH    
* AdditionalCoding_v004 calculates the best holds and EV for dealt Flush/Straight    

### Expansions week of 10-OCT-2016  
* AdditionalCoding_v004 calculates the best holds and EV for dealt Trips/Two Pair   
* AdditionalCoding_v004 calculates the best holds and EV for dealt Paying Pair   
* AdditionalCoding_v004 calculates the best holds and EV for dealt Nothing   
* AdditionalCoding_v004 calculates timing by component   
* AdditionalCoding_v004 improves creation time for array0 (shaves 25% or ~20 seconds off original run time)   
* DataCamp_Insights_v001 captures initial notes from "Data Manipulation with xts and zoo"  
* DataCamp_Insights_v001 captures Module 2 notes from "Data Manipulation with xts and zoo"  

### Expansions week of 17-OCT-2016  
* AdditionalCoding_v004 describes caching plan and next steps   
* AdditionalCoding_v005 created to attempt better caching for reduced run times   
* AdditionalCoding_v005 creates indices for the draw2/keep3 hands   
* AdditionalCoding_v005 creates function for the draw-x hands, stores indices, and applies hand-to-scores     
* AdditionalCoding_v005 creates EV for all possible holds assuming the redraw can return the discards     
* AdditionalCoding_v005 creates EV for hold-4 assuming the redraw canNOT return the discards     
* AdditionalCoding_v005 creates EV for hold-3 assuming the redraw canNOT return the discards     

### Expansions week of 24-OCT-2016  
* AdditionalCoding_v005 creates EV for hold-2 assuming the redraw canNOT return the discards  
* AdditionalCoding_v005 creates EV for hold-1/hold-0 assuming the redraw canNOT return the discards  
* AdditionalCoding_v005 calculates timing implications and opportunities to optimize  
* AdditionalCoding_v005 creates non-duplication and weighting  
* AdditionalCoding_v005 runs optimal holds and game summary statistics for the non-duplicated and weighted hands  
* DataCamp_Insights_v001 captures Module 3 notes from "Data Manipulation with xts and zoo"  
* DataCamp_Insights_v001 captures Module 4 notes from "Data Manipulation with xts and zoo"  

### Expansions week of 31-OCT-2016  
* AdditionalCoding_v005 creates index-match to help with lookup readability  
* DataCamp_Insights_v001 captures Module 5 notes from "Data Manipulation with xts and zoo"  
* DataCamp_Insights_v001 captures ggplot2 part3 Refresher and Box Plots  
* DataCamp_Insights_v001 captures ggplot2 part3 Density Plots  
* DataCamp_Insights_v001 captures ggplot2 part3 Multiple Groups/Variables  
* AdditionalCoding_v005 caches preparation and simulates only the small data (new run time ~10 seconds)  
* AdditionalCoding_v006 created to include only relevant components of "small data" runs  

### Expansions week of 07-NOV-2016  
* AdditionalCoding_v006 converts scoring and analysis to functional form  
* AdditionalCoding_v006 simulates using several input tables  
* AdditionalCoding_v006 adds function to apply one set of holds against another set of EV  
* AdditionalCoding_v006 reduces temporary file memory storage through additional functions  
* AdditionalCoding_v006 assesses JB 96, BP 85, and DDB 96  
* AdditionalCoding_v006 assesses TDB 97 and TDB 96  
* AdditionalCoding_v006 assesses using DDB 96 strategy on JB and TDB  

### Expansions week of 14-NOV-2016  
* AdditionalCoding_v006 assesses BPD 96 using JB 96 strategy  
* AdditionalCoding_v006 assesses variances on the deal for JB 96, JB 85, BP 85, DDB 96, TDB 97, TDB 96, and BPD 96    
* DataCamp_Insights_v001 captures ggplot2 part3 Large Data (Observations, Variables)  
* AdditionalCoding_v006 compares holds across games and displays differences    
* AdditionalCoding_v006 compares holds across JB 96, JB 85, and BP 85    
* AdditionalCoding_v006 compares holds across JB 96, DDB 96, and BPD 96    
* AdditionalCoding_v006 compares holds across DDB 96 and TDB 96    

### Expansions week of 21-NOV-2016  
* AdditionalCoding_v006 simulates deal-only EV for JB 96 and BP 85    
* AdditionalCoding_v006 reports percentile deal-only outcomes at 10,000 hands    
* AdditionalCoding_v006 adds flexibility to change number of deals simulated    
* AdditionalCoding_v006 reports DDB 96 percentiles (EV of deal-only) vs. number of hands    
* AdditionalCoding_v006 allows functional coding for calculating EV of deal-only percentiles    
* AdditionalCoding_v006 caches a few longer-running components and sets several random seeds    
* AdditionalCoding_v006 assesses distributions for JB 96, BP 85, DDB 96, BPD 96, and TDB 96    

### Expansions week of 28-NOV-2016  
* AdditionalCoding_v006 fixes duplicate simGame functions  
* AdditionalCoding_v006 begins exploring variance of the draw  
* AdditionalCoding_v006 continues exploring variance of the draw  
* AdditionalCoding_v006 continues exploring variance of the draw (4-card holds)  
* AdditionalCoding_v006 continues exploring variance of the draw (3/2/1-card holds)  
* AdditionalCoding_v006 continues exploring variance of the draw (0-card holds, results for JB 96, BP 85, TDB 96)  
* AdditionalCoding_v006 general code clean-up  
  
### Expansions week of 05-DEC-2016  
* AdditionalCoding_v006 explores mean and variance for JB 96, BP 85, BPD 96, DDB 96, TDB 96    
* AdditionalCoding_v006 explores mean and variance for starting hands of JB 96    
* AdditionalCoding_v006 adds functional form for mean and variance for starting hands  
* AdditionalCoding_v006 further explores JB 96, BP 85, BPD 96, DDB 96, TDB 96   
* AdditionalCoding_v006 begins to assess hand "flavors" for N-play   
* AdditionalCoding_v006 continues to assess hand "flavors" for N-play   
* AdditionalCoding_v006 creates summary tables for JB 96, BP 85, BPD 96, DDB 96, and TDB 96   

### Expansions week of 12-DEC-2016  
* AdditionalCoding_v006 begins to assess 3-play    
* AdditionalCoding_v006 vectorizes inner loop for N-play and assesses all games for n=1, 3    
* AdditionalCoding_v006 partially vectorizes outer loop for N-play and assesses all games for n=1, 3    
* AdditionalCoding_v006 further adapts methodology for N-play outcomes for n=1, 3    
* AdditionalCoding_v006 attempts arrays for assessing N-play outcomes for n=5    
* AdditionalCoding_v006 pre-multiplies frequencies to significantly speed up N-play outcome assessments for n=5    
* AdditionalCoding_v006 creates initial N-play outcome assessments for n=10    

### Expansions week of 19-DEC-2016  
* AdditionalCoding_v006 vectorizes solution for driving 5-play to 10-play  
* AdditionalCoding_v006 assesses 10-play percentiles for 16,000 hands  
* AdditionalCoding_v006 assesses 5-play percentiles for 16,000 hands  
* AdditionalCoding_v006 vectorizes solution for doubling hands (creating 2-play and 4-play)  
* AdditionalCoding_v006 vectorizes combining n-play and m-play while maintaining "by flavor" (up through 5-play)  
* AdditionalCoding_v006 cleans rare hands from matrices and then propagates "pseudo-complete" 6-10 play hands  
* AdditionalCoding_v006 implements the "make own" mean approach for very-low-odds hands  
  
### Expansions week of 26-DEC-2016  
* AdditionalCoding_v006 allows for mxn propagation in a much more memory-friendly manner  
* AdditionalCoding_v006 expands to 10/15 play for JB 96, BP 85, and TDB 96  
* AdditionalCoding_v006 experiments with propagation methodology  
* AdditionalCoding_v006 experiments with the microbenchmark library  
* AdditionalCoding_v006 experiments with two sapply approaches for propagation  
* AdditionalCoding_v006 caches for run-time improvement  
* AdditionalCoding_v006 runs the JB 95 pay table to generate all key N-play data (1/3/5/10)  

### Expansions week of 02-JAN-2017  
* AdditionalCoding_v006 includes function genGame() to convert pay tables to key files and statistics; run for JB 95 and BP 75  
* AdditionalCoding_v006 assesses combinations of nPlay and nDeal for JB 95  
* AdditionalCoding_v006 creates functional form for game simulation and applies to JB 95, BP 75, and DDB 96  
* AdditionalCoding_v006 assesses all-time minima for 5-play at 8k hands (JB 95, DDB 96)  
* AdditionalCoding_v006 assesses risk-of-ruin for 5-play JB 95 (8k, 2k deals)  
* AdditionalCoding_v006 assesses risk-of-ruin for 10-play JB 95 (8k, 2k deals)  
* AdditionalCoding_v006 converts to functional form for assessing minima, risk-of-ruin, and final results  
  
### Expansions week of 09-JAN-2017  
* AdditionalCoding_v006 assesses survival curves for JB 95 5-play by starting units  
* AdditionalCoding_v006 creates functional form for survival curves and assesses JB 95 10/5/3/1-play  
* AdditionalCoding_v006 assesses survival curves for BP 75 and DDB 96 (10/5/3/1-play)  
* AdditionalCoding_v006 makes initial integration of STP (JB 95 5-play)  
* AdditionalCoding_v006 assesses "very-low" (JB 85, JB 75, BP 65, DDB 95, DDB 85) games for 12k deals of 10-play  
* AdditionalCoding_v006 assesses several variants of 12k deals of JB and DDB  
* AdditionalCoding_v006 compares multiple game types given a common target and starting conditions  
  
### Expansions week of 16-JAN-2017  
* AdditionalCoding_v006 compares a higher deal target for multiple games with the same starting conditions  
* DataCamp_Insights_v001 captures ggplot2 part3 Choropleths (Maps and Animations)  
* AdditionalCoding_v006 compares a very high deal target for multiple games with the same starting conditions  
* AdditionalCoding_v006 calculates percentiles for units required by # deals  
* AdditionalCoding_v006 assesses 10-p DDB 95 STP  
* AdditionalCoding_v006 fixes legends for grUnitsDeals()  
* AdditionalCoding_v006 assesses 10-p BP 75 STP  
  
### Expansions week of 23-JAN-2017  
* AdditionalCoding_v006 assesses 1-p for JB 95, BP 75, DDB 95, and DDB 96  
* DataCamp_Insights_v001 captures ggplot2 part4 ggplot2 internals (first two portions)  
* DataCamp_Insights_v001 captures ggplot2 part4 ggplot2 internals (remaining two portions)  
* DataCamp_Insights_v001 captures ggplot2 part5 Munging and Visualization (bag plot)  
* DataCamp_Insights_v001 captures ggplot2 part5 Munging and Visualization (case studies)  
* AdditionalCoding_v006 initial pass at replicating grUnitsDeals() using ggplot2  
* AdditionalCoding_v006 replicates legend for grUnitsDeals() using ggplot2/grid  
  
### Expansions week of 30-JAN-2017  
* AdditionalCoding_v006 initial pass at grUnitsDealsGG() as ggplot2/grid version of grUnitsDeals()  
* AdditionalCoding_v006 modifies grUnitsDealsGG() to be slightly more flexible  
* AdditionalCoding_v006 explores/refines grid.text() and grid.rect() in grUnitsDealsGG()  
* AdditionalCoding_v006 explores fonts (extrafont, fontfamily, windowsFonts, etc.) and additional games  
* AdditionalCoding_v006 combines two games in to a single overall minimum/results  
* AdditionalCoding_v006 creates function cmbTwoGames() for combining two games  
* AdditionalCoding_v006 runs cmbTwoGames() using random seeds to hold the first 24k deals constant across scenarios  
  
### Expansions week of 06-FEB-2017  
* DataCamp_Insights_v001 captures Data Visualization in R - Chapter 1 (Overview)  
* DataCamp_Insights_v001 captures Data Visualization in R - Chapter 2 (Plot Types)  
* DataCamp_Insights_v001 captures Data Visualization in R - Chapter 3 (Adding Details) and Chapter 4 (Too Much)  
* DataCamp_Insights_v001 captures Data Visualization in R - Chapter 5 (Customization)  
* DataCamp_Insights_v001 captures Geospatial Data - Chapter 1 (Basic Mapping) and Chapter 2 (Point and Polygon Data)  
* DataCamp_Insights_v001 creates a dummy countries_spdf for a few examples from Chapter 1  
* DataCamp_Insights_v001 attempts orphaned holes fix with maptools::checkPolygonsHoles()  
    
### Expansions week of 13-FEB-2017  
* DataCamp_Insights_v001 captures Geospatial Data - Chapter 3 (Raster Data and Color)  
* DataCamp_Insights_v001 captures Geospatial Data - Chapter 4 (Data Import and Projections)  
* Cleaned DataCamp_Insights_v001, then split in to DataCamp_Visualization_v002 and DataCamp_Insights_v002 (components other than Visualization)  
* Created DataCamp_ImportClean_v002 and removed those sections from DataCamp_Insights_v002   
* DataCamp_Insights_v002 captures Object Oriented Programming in R - Chapter 1 (Introduction) and Chapter 2 (Using S3)  
* DataCamp_Insights_v002 captures Object Oriented Programming in R - Chapter 3 (Using R6)  
* DataCamp_Insights_v002 captures Object Oriented Programming in R - Chapter 4 (R6 Inheritance) and Chapter 5 (Advanced R6 Usage)  
  
### Expansions week of 20-FEB-2017  
* DataCamp_Insights_v002 captures Joining Data with dplyr - Chapter 1 (Mutating Joins)  
* DataCamp_Insights_v002 captures Joining Data with dplyr - Chapter 2 (Filtering Joins, Set Operations) and Chapter 3 (Assembling Data)  
* DataCamp_Insights_v002 captures Joining Data with dplyr - Chapter 4 (Advanced Joining)  
* DataCamp_Insights_v002 captures Joining Data with dplyr - Chapter 5 (Case Study)  
* DataCamp_Insights_v002 captures Exploratory Data Analysis: Case Study - Chapter 1 (Data Cleaning) and Chapter 2 (Visualization)  
* DataCamp_Insights_v002 captures Exploratory Data Analysis: Case Study - Chapter 3 (Tidy Modeling with Broom)  
* DataCamp_Insights_v002 captures Exploratory Data Analysis: Case Study - Chapter 4 (Joining and Tidying)  
  
### Expansions week of 27-FEB-2017  
* DataCamp_Insights_v002 captures Manipulating Time Series Data: Case Study - Chapter 1 (Flight Data)  
* DataCamp_Insights_v002 captures Manipulating Time Series Data: Case Study - Chapter 2 (Weather Data), Chapter 3 (Economic Data), and Chapter 4 (Sports Data)  
* DataCamp_Insights_v002 captures Exploring Pitch Data in R: Chapter 1 (Pitch Velocities) and Chapter 2 (Pitch Types)  
* DataCamp_Insights_v002 captures Exploring Pitch Data in R: Chapter 3 (Pitch Locations) and Chapter 4 (Batted Ball Outcomes)  
* DataCamp_Insights_v002 captures Introduction to Data: Chapter 1 (Language) and Chapter 2 (Study Types and Cautions)  
* DataCamp_Insights_v002 captures Introduction to Data: Chapter 3 (Sampling Strategies and Experimental Design) and Chapter 4 (Case Study)  
* DataCamp_Insights_v002 captures Exploratory Data Analysis: Chapter 1 (Categorical Data) and Chapter 2 (Numerical Data)  
  
### Expansions week of 06-MAR-2017  
* DataCamp_Insights_v002 captures Exploratory Data Analysis: Chapter 3 (Numerical Studies) and Chapter 4 (Case Study)  
* DataCamp_Insights_v002 captures Foundations of Inference: Chapter 1 (Ideas of Inference) and Chapter 2 (Randomization Studies)  
* DataCamp_Insights_v002 captures Foundations of Inference: Chapter 3 (Hypothesis Testing Errors)  
* DataCamp_Insights_v002 captures Foundations of Inference: Chapter 4 (Confidence Intervals)  
* DataCamp_Insights_v002 captures Correlation and Regression: Chapter 1 (Correlation and Regression)  
* DataCamp_Insights_v002 captures Correlation and Regression: Chapter 2 (Correlation)  
* DataCamp_Insights_v002 captures Correlation and Regression: Chapter 3 (Simple Linear Regression)  
  
### Expansions week of 13-MAR-2017  
* DataCamp_Insights_v002 captures Correlation and Regression: Chapter 4 (Interpreting Regression Models)  
* DataCamp_Insights_v002 captures Correlation and Regression: Chapter 5 (Model Fit)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part I): Chapter 1 (What is Statistical Modeling?)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part I): Chapter 2 (Designing and Training Models)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part I): Chapter 3 (Assessing Prediction Performance)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part I): Chapter 4 (Exploring Data with Models)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part I): Chapter 5 (Covariates and Effect Sizes)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part II): Chapter 1 (Effect Size and Interaction) 

### Expansions week of 20-MAR-2017  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part II): Chapter 2 (Total and Partial Change)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part II): Chapter 3 (Sampling Variability)  
* DataCamp_Insights_v002 captures Statistical Modeling in R (Part II): Chapter 4 (Variables Working Together)  
* DataCamp_Insights_v002 captures Introduction to Time Series Analysis: Chapter 1 (Exploratory Time Series Data Analysis)  
* DataCamp_Insights_v002 captures Introduction to Time Series Analysis: Chapter 2 (Predicting the Future)  
* DataCamp_Insights_v002 captures Introduction to Time Series Analysis: Chapter 3 (Correlation Analysis)  
* DataCamp_Insights_v002 captures Introduction to Time Series Analysis: Chapter 4 (Autoregression)  
  
### Expansions week of 27-MAR-2017  
* DataCamp_Insights_v002 captures Introduction to Time Series Analysis: Chapter 5 (Simple Moving Average)  
* DataCamp_Insights_v002 captures ARIMA Modeling with R: Chapter 1 (Time Series Data and Models)  
* DataCamp_Insights_v002 captures ARIMA Modeling with R: Chapter 2 (Fitting ARMA Models)  
* DataCamp_Insights_v002 captures ARIMA Modeling with R: Chapter 3 (ARIMA Models)  
* DataCamp_Insights_v002 captures ARIMA Modeling with R: Chapter 4 (Seasonal ARIMA)  
* DataCamp_Insights_v002 captures Beginning Bayes in R: Chapter 1 (Introduction to Bayesian Thinking)  
* DataCamp_Insights_v002 captures Beginning Bayes in R: Chapter 2 (Binomial Probability)  
  
### Expansions week of 03-APR-2017  
* DataCamp_Insights_v002 captures Beginning Bayes in R: Chapter 3 (Normal Mean)  
* DataCamp_Insights_v002 captures Beginning Bayes in R: Chapter 4 (Bayesian Comparisons)  
* DataCamp_Insights_v002 captures Introduction to Machine Learning: Chapter 1 (What is Machine Learning?)  
* DataCamp_Insights_v002 captures Introduction to Machine Learning: Chapter 2 (Performance Measures)  
* DataCamp_Insights_v002 captures Introduction to Machine Learning: Chapter 3 (Classification)  
* DataCamp_Insights_v002 captures Introduction to Machine Learning: Chapter 4 (Regression)  
* DataCamp_Insights_v002 captures Introduction to Machine Learning: Chapter 5 (Clustering)  
  
### Expansions week of 10-APR-2017  
* DataCamp_Insights_v002 captures Unsupervised Learning in R: Chapter 1 (Unsupervised Learning)  
* DataCamp_Insights_v002 captures Unsupervised Learning in R: Chapter 2 (Hierarchical Clustering)  
* DataCamp_Insights_v002 captures Unsupervised Learning in R: Chapter 3 (Dimensionality Reduction with PCA)  
* DataCamp_Insights_v002 captures Unsupervised Learning in R: Chapter 4 (Case Study)  
* DataCamp_Insights_v002 captures Machine Learning Toolbox: Chapter 1 (Regression Models)  
* DataCamp_Insights_v002 captures Machine Learning Toolbox: Chapter 2 (Classification Models)  
* DataCamp_Insights_v002 captures Machine Learning Toolbox: Chapter 3 (Tuning Model Parameters)  
  
### Expansions week of 17-APR-2017  
* DataCamp_Insights_v002 captures Machine Learning Toolbox: Chapter 4 (Pre-Processing Data)  
* DataCamp_Insights_v002 captures Machine Learning Toolbox: Chapter 5 (Case Study)  
* DataCamp_Insights_v002 captures RStudio IDE - Part I: Chapter 1 (Orientation)  
* DataCamp_Insights_v002 captures RStudio IDE - Part I: Chapter 2 (Programming)  
* DataCamp_Insights_v002 captures RStudio IDE - Part I: Chapter 3 (Packages)  
* Cleaned DataCamp_Insights_v002 with updated introductory bullets for the contents  
* DataCamp_Insights_v002 captures RStudio IDE - Part II: Chapter 1 (Packages)  

### Expansions week of 24-APR-2017  
* DataCamp_Insights_v002 captures RStudio IDE - Part II: Chapter 2 (Version Control)  
* DataCamp_Insights_v002 captures RStudio IDE - Part II: Chapter 3 (Reporting)  
* Created stand-alone, archived DataCamp_DataManipulation_v002 and DataCamp_Statistics_v002 from DataCamp_Insights_v002  
* Created DataCamp_Insights_v003 (contains portions of DataCamp_Insights_v002 other than Data Manipulation and Statistics)  
* DataCamp_Insights_v003 captures Reporting with R Markdown: Chapter 1 (Authoring R Markdown Reports)  
* DataCamp_Insights_v003 captures in-line R usage example from Reporting with R Markdown: Chapter 1 (Authoring R Markdown Reports)  
* DataCamp_Insights_v003 captures Reporting with R Markdown: Chapter 2 (Embedding Code)  
  
### Expansions week of 01-MAY-2017  
* DataCamp_Insights_v003 captures in-line R usage example from Reporting with R Markdown: Chapter 2 (Embedding Code)  
* DataCamp_Insights_v003 captures additional in-line R usage example from Reporting with R Markdown: Chapter 2 (Embedding Code)  
* DataCamp_Insights_v003 captures Reporting with R Markdown: Chapter 3 (Compiling Reports)  
* DataCamp_Insights_v003 captures Reporting with R Markdown: Chapter 4 (Configuring R Markdown)  
* Now using R 3.3.0 which allows for loading packages qdap and slam  
* DataCamp_Insights_v003 captures Text Mining: Bag of Words - Chapter 1 (Jumping In)  
* DataCamp_Insights_v003 includes coffee tweets examples from Text Mining: Bag of Words - Chapter 1 (Jumping In)  
* DataCamp_Insights_v003 captures Text Mining: Bag of Words - Chapter 2 (Word Clouds and Visuals)  
  
### Expansions week of 08-MAY-2017  
* DataCamp_Insights_v003 captures chardonnay tweets exampled from Text Mining: Bag of Words - Chapter 2 (Word Clouds and Visuals)  
* DataCamp_Insights_v003 captures Text Mining: Bag of Words - Chapter 3 (Additional Text Mining Skills - library tm)  
* DataCamp_Insights_v003 captures Text Mining: Bag of Words - Chapter 4 (Case Study)  
* DataCamp_PythonNotes_v001 created to test running simple Python code within an R Markdown document  
* DataCamp_PythonNotes_v001 captures Intro to Python for Data Science - Chapter 1 (Python Basics)  
* DataCamp_PythonNotes_v001 captures Intro to Python for Data Science - Chapter 2 (Lists)  
* DataCamp_PythonNotes_v001 captures Intro to Python for Data Science - Chapter 3 (Functions and Packages)  
* DataCamp_PythonNotes_v001 captures Intro to Python for Data Science - Chapter 4 (Numpy)  

### Expansions week of 15-MAY-2017  
* DataCamp_PythonNotes_v001 captures Intermediate Python for Data Science - Chapter 1 (Matplotlib for Data Visualization)  
* DataCamp_PythonNotes_v001 explores saving PNG using matplotlib.pyplot.savefig() and displaying them in an R Markdown document  
* DataCamp_PythonNotes_v001 captures Intermediate Python for Data Science - Chapter 2 (Dictionaries and Pandas)  
* DataCamp_PythonNotes_v001 captures Intermediate Python for Data Science - Chapter 3 (Logic, Control Flow, and Filtering)  
* DataCamp_PythonNotes_v001 captures Intermediate Python for Data Science - Chapter 4 (Loops)  
* DataCamp_PythonNotes_v001 captures Intermediate Python for Data Science - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part I) - Chapter 1 (Writing Functions)  
  
### Expansions week of 22-MAY-2017  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part I) - Chapter 2 (Functions: Default and Variable-Length Arguments)  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part I) - Chapter 3 (Lambda Functions and Error Handling)  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part II) - Chapter 1 (Iterators and Iterables)  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part II) - Chapter 2 (List Comprehensions and Generators)  
* DataCamp_PythonNotes_v001 captures Python Data Science Toolbox (Part II) - Chapter 3 (Case Study)  
* DataCamp_PythonNotes_v001 includes graphs for Python Data Science Toolbox (Part II) - Chapter 3 (Case Study)  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part I) - Chapter 1 (Introduction to Networks)  

### Expansions week of 29-MAY-2017  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part I) - Chapter 2 (Important Nodes)  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part I) - Chapter 3 (Structures)  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part I) - Chapter 4 (Case Study)  
* DataCamp_PythonNotes_v001 captures plots for Network Analysis in Python (Part I)  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part I) - Chapter 1 (Introduction and Flat Files)  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part I) - Chapter 2 (Importing Data from Other File Types)  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part I) - Chapter 3 (Relational Databases)  
    
### Expansions week of 05-JUN-2017  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part II) - Chapter 1 (Importing Data from the Internet)  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part II) - Chapter 2 (Interacting with API)  
* DataCamp_PythonNotes_v001 captures Importing Data in Python (Part II) - Chapter 3 (Twitter API)  
* DataCamp_PythonNotes_v001 captures Cleaning Data in Python - Chapter 1 (Exploring Your Data)  
* DataCamp_PythonNotes_v001 captures Cleaning Data in Python - Chapter 2 (Tidying Data for Analysis)  
* DataCamp_PythonNotes_v001 captures Cleaning Data in Python - Chapter 3 (Combining Data for Analysis)  
* DataCamp_PythonNotes_v001 captures Cleaning Data in Python - Chapter 4 (Cleaning Data for Analysis)  
    
### Expansions week of 12-JUN-2017  
* DataCamp_PythonNotes_v001 captures Cleaning Data in Python - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v001 captures pandas Foundations - Chapter 1 (Data Ingestion and Inspection)  
* DataCamp_PythonNotes_v001 includes all graphs and captures KAUS METAR data for 2010-08  
* DataCamp_PythonNotes_v001 captures pandas Foundations - Chapter 2 (Exploratory Data Analysis)  
* DataCamp_PythonNotes_v001 captures graphs and additional examples for Chapter 2  
* DataCamp_PythonNotes_v001 captures weather component for pandas Foundations - Chapter 3 (Time Series in pandas)  
* DataCamp_PythonNotes_v001 captures graphs for pandas Foundations - Chapter 3 (Time Series in pandas)  
  
### Expansions week of 19-JUN-2017  
* DataCamp_PythonNotes_v001 captures flights time-series for pandas Foundations - Chapter 3 (Time Series in pandas)  
* DataCamp_PythonNotes_v001 captures 2011 component for pandas Foundations - Chapter 4 (Case Study - Sunlight in Austin)  
* DataCamp_PythonNotes_v001 captures graphs for pandas Foundations - Chapter 4 (Case Study - Sunlight in Austin)  
* DataCamp_PythonNotes_v001 captures Manipulating DataFrames with pandas - Chapter 1 (Extract and Transform Data)  
* DataCamp_PythonNotes_v001 captures Manipulating DataFrames with pandas - Chapter 2 (Advanced Indexing)  
* DataCamp_PythonNotes_v001 captures Manipulating DataFrames with pandas - Chapter 3 (Rearrange and Reshape Data)  
* DataCamp_PythonNotes_v001 captures Manipulating DataFrames with pandas - Chapter 4 (Grouping Data)  
  
### Expansions week of 26-JUN-2017  
* DataCamp_PythonNotes_v001 captures Manipulating DataFrames with pandas - Chapter 5 (Case Study - Summer Olympics Medals)  
* DataCamp_PythonNotes_v001 captures Merging DataFrames with pandas - Chapter 1 (Preparing Data)  
* DataCamp_PythonNotes_v001 captures additional examples from Merging DataFrames with pandas - Chapter 1 (Preparing Data)  
* DataCamp_PythonNotes_v001 captures Merging DataFrames with pandas - Chapter 2 (Concatenating Data)  
* DataCamp_PythonNotes_v001 captures Merging DataFrames with pandas - Chapter 3 (Merging Data)  
* DataCamp_PythonNotes_v001 captures Merging DataFrames with pandas - Chapter 4 (Case Study)  
* DataCamp_PythonNotes_v001 adds missing plots  
  
### Expansions week of 03-JUL-2017  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - Chapter 1 (Basics of Relational Databases)  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - Chapter 2 (Filtering, Ordering, etc.)  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - Chapter 3 (Advanced SQL Alchemy)  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - Chapter 4 (Create and Manipulate Databases)  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v001 captures Introduction to Databases in Python - added graphs  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part II) - Chapter 1 (Bipartite Graphs and Recommendation Systems)    

### Expansions week of 10-JUL-2017  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part II) - Chapter 2 (Graph Projections)  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part II) - Chapter 3 (Comparing Graphs and Time Dynamics)  
* DataCamp_PythonNotes_v001 captures Network Analysis in Python (Part II) - Chapter 4 (Case Study)  
* DataCamp_PythonNotes_v001 captures graphs for Network Analysis in Python (Part II)  
* DataCamp_PythonNotes_v001 includes outline and updated module summary ordering  
* DataCamp_PythonNotes_v001 captures Python Data Types for Data Science - Chapter 1 (Fundamental Data Types)  
* DataCamp_PythonNotes_v001 captures Python Data Types for Data Science - Chapter 2 (Dictionaries)  
  
### Expansions week of 17-JUL-2017  
* DataCamp_PythonNotes_v001 captures Python Data Types for Data Science - Chapter 3 (Collections Module)  
* DataCamp_PythonNotes_v001 captures Python Data Types for Data Science - Chapter 4 (Handling Dates and Times)  
* DataCamp_PythonNotes_v001 captures Python Data Types for Data Science - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (rides per month, rides by daytype)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (rides by station and daytype)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (relative popularity by station and daytype)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (consistency and inconsistency by station and daytype)  
  
### Expansions week of 24-JUL-2017  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (seasonality by station)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (updated axis labels, titles, legends)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (weekday patterns by day of week)  
* DataCamp_PythonNotes_v001 captures additional CTA data exploration (saved plots as figures)  
* DataCamp_PythonNotes_v001 captures additional Chicago crime data exploration (trends by day and month, types by district)  
* DataCamp_PythonNotes_v001 captures additional Chicago crime data exploration (clearance rate and # cleared by crime type)  
* DataCamp_PythonNotes_v001 captures additional Chicago crime data exploration (crime by location description and district)  
  
### Expansions week of 31-JUL-2017  
* DataCamp_PythonNotes_v001 captures additional Chicago crime data exploration (saved plots as figures)  
* DataCamp_PythonNotes_v001 saved for a final time  
* DataCamp_Python_ImportClean_v002 created as a stand-alone version of import and clean data  
* DataCamp_Python_Programming_v002 created as a stand-alone version of programming  
* DataCamp_PythonNotes_v002 created for additional usage  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 1 (Data Ingestion and Inspection)  
* DataCamp_PythonNotes_v002 - plots as figures for Introduction to Python Visualization - Chapter 1 (Data Ingestion and Inspection)  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 2 (Plotting 2D Arrays - Raster Data)  
* DataCamp_PythonNotes_v002 - uses Anaconda3 Python engine in the most recent chunk for image reading and saving  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 3 (Seaborn)  
  
### Expansions week of 07-AUG-2017  
* DataCamp_PythonNotes_v002 - plots as figures for Introduction to Python Visualization - Chapter 3 (Seaborn)  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 4 (Time Series) - text notes  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 4 (Time Series) - stock plots  
* DataCamp_PythonNotes_v002 captures Introduction to Python Visualization - Chapter 4 (Time Series) - image processing  
* DataCamp_PythonNotes_v002 - plots as figures for Introduction to Python Visualization - Chapter 4 (Time Series)  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 1 (Basic Plotting with Bokeh) - text notes  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 1 (Basic Plotting with Bokeh) - coding  
  
### Expansions week of 14-AUG-2017  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 2 (Layouts, Annotations, Interactions) - text notes  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 2 (Layouts, Annotations, Interactions) - coding  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 3 (High-Level Charts)  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 4 (Building Interactivity)  
* DataCamp_PythonNotes_v002 captures Interactive Data Visualization with Bokeh - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - Chapter 1 (Graphical EDA)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - Chapter 2 (Quantitative EDA)  
  
### Expansions week of 21-AUG-2017  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - Chapter 3 (Discrete Variables)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - Chapter 4 (Continuous Variables)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - plots as figures for Chapters 1/2  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part I) - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - Chapter 1 (Parameter Estimation by Optimization)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - Chapter 2 (Bootstrap Confidence Intervals)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - plots as figures for Chapters 1/2  
  
### Expansions week of 28-AUG-2017  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - Chapter 3 (Hypothesis Testing)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - Chapter 4 (Hypothesis Testing Examples)  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v002 captures Statistical Thinking in Python (Part II) - Chapter 5 (Case Study)  
* DataCamp_PythonNotes_v002 updated for accurate outline and introduction  
* DataCamp_Python_DataManipulation_v003 created as a stand-alone version of data manipulation  
* DataCamp_Python_Visualization_v003 created as a stand-alone version of visualization  
* DataCamp_PythonNotes_v003 created for additional usage  
  
### Expansions week of 04-SEP-2017  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - Chapter 1 (Classification)  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - Chapter 2 (Regression)  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - plots as figures for Chapters 1/2  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - Chapter 3 (Model Fine-Tuning)  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - Chapter 4 (Pre-Processing and Pipelines)  
* DataCamp_PythonNotes_v003 captures Supervised Learning with scikit-learn - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - Chapter 1 (Clustering for Dataset Exploration)  
  
### Expansions week of 11-SEP-2017  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - Chapter 2 (Visualize with Hierarchical Clustering and t-SNE)  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - plots as figures for Chapters 1/2  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - Chapter 3 (Decorrelating Data and Dimension Reduction)  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - Chapter 4 (Discovering Interpretable Features)  
* DataCamp_PythonNotes_v003 captures Unsupervised Learning in Python - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 1 (Basics of Deep Learning and Neural Networks)  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 2 (Optimizing with Backward Propagation)  
  
### Expansions week of 18-SEP-2017  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - plots as figures for Chapters 1/2  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 3 (Building Deep Learning Modules)  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 4 (Fine-Tuning keras Modules)  
* DataCamp_PythonNotes_v003 captures Machine Learning: School Budgets - Chapter 1 (Exploring Raw Data)  
* DataCamp_PythonNotes_v003 captures Machine Learning: School Budgets - Chapter 2 (Create Simple First Model)  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 3 (Building Deep Learning Modules) with keras installed  
* DataCamp_PythonNotes_v003 captures Machine Learning: School Budgets - Chapter 3 (Improving Models)  
* DataCamp_PythonNotes_v003 captures Machine Learning: School Budgets - Chapter 4 (Learning from Experts)  
  
### Expansions week of 25-SEP-2017  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - Chapter 4 (Fine-Tuning keras Modules) with keras installed  
* DataCamp_PythonNotes_v003 captures Deep Learning in Python - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - Chapter 1 (Regular Expressions and Word Tokenization)  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - Chapter 2 (Simple Topic Identification)  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - plots as figures for Chapters 1/2  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - Chapter 3 (Named Entity Recognition)  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - notes for Chapter 4 (Fake News Classifier)  
  
### Expansions week of 02-OCT-2017  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - sample data for Chapter 4 (Fake News Classifier)  
* DataCamp_PythonNotes_v003 captures NLP Fundamentals in Python - plots as figures for Chapters 3/4  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - notes for Chapter 1 (Fish Sleep and Bacteria Growth)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - code for Chapter 1 (Fish Sleep and Bacteria Growth)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - plots for Chapter 1 (Fish Sleep and Bacteria Growth)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - notes for Chapter 2 (2015 FINA Results)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - first half of code for Chapter 2 (2015 FINA Results)  
  
### Expansions week of 09-OCT-2017  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - remainder of code for Chapter 2 (2015 FINA Results)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - plots as figures for Chapter 2 (2015 FINA Results)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - notes for Chapter 3 (Current Controversy - 2013 FINA)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - first code chunk for Chapter 3 (Current Controversy - 2013 FINA)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - second code chunk for Chapter 3 (Current Controversy - 2013 FINA)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - plots as figures for Chapter 3 (Current Controversy - 2013 FINA)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - notes for Chapter 4 (Statistical Seismology and the Parkfield Experiment)  
  
### Expansions week of 16-OCT-2017  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - first code chunk for Chapter 4 (Statistical Seismology and the Parkfield Experiment)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - second code chunk for Chapter 4 (Statistical Seismology and the Parkfield Experiment)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - plots as figures for Chapter 4 (Statistical Seismology and the Parkfield Experiment)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - notes for Chapter 5 (Earthquakes and Oil Mining in Oklahoma)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - first code chunk for Chapter 5 (Earthquakes and Oil Mining in Oklahoma)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - second code chunk for Chapter 5 (Earthquakes and Oil Mining in Oklahoma)  
* DataCamp_PythonNotes_v003 captures Case Studies in Statistical Thinking - plots as figures for Chapter 5 (Earthquakes and Oil Mining in Oklahoma)  
  
### Expansions week of 23-OCT-2017  
* DataCamp_Insights_v003 captures R for SAS - Chapter 1 (Introduction)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 2 (Installing and Maintaining R)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 3 (Help and Documentation)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 4 (R Studio Basics)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 5 (Programming Language Basics)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 6 (Data Structures)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 7 (Managing Files and Workspace)  
  
### Expansions week of 30-OCT-2017  
* DataCamp_Insights_v003 captures R for SAS - Chapter 8 (Controlling Functions)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 9 (Data Acquisition)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 10 (Missing Values)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 11 (Selecting Variables)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 12 (Selecting Observations)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 13 (Selecting Variables and Observations)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 14 (Transformations)  
  
### Expansions week of 06-NOV-2017  
* DataCamp_Insights_v003 captures R for SAS - Chapter 15 (Graphics)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 16 (Writing Functions)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 17 (Basic Statistics)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 18 (Correlation and Regression)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 19 (Comparing Groups)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 20 (High Quality Output)  
* DataCamp_Insights_v003 captures R for SAS - Chapter 21 (Ways to Run R)  

### Expansions week of 13-NOV-2017  
* DataCamp_Insights_v003 captures R for SAS - added datasets for Chapter 17 (Basic Statistics)  
* DataCamp_Insights_v003 captures R for SAS - added datasets for Chapter 18 (Correlation and Regression)  
* DataCamp_Insights_v003 captures R for SAS - added datasets for Chapter 19 (Comparing Groups)  
* AdditionalCoding_HCF_v001 created to start looking at a card game (High Card Flush)  
* AdditionalCoding_HCF_v001 makes a simplifying first order approximation to reduce calculations by ~450x  
* AdditionalCoding_HCF_v001 creates all the potential sub-hands of length 1, 2, 3, 4, 5, 6, and 7  
* AdditionalCoding_HCF_v001 creates ranks for the main game for all the potential sub-hands  

### Expansions week of 20-NOV-2017  
* AdditionalCoding_HCF_v001 creates scores for the straight flush side bet for all the potential sub-hands  
* AdditionalCoding_HCF_v001 creates a dummy hand for assessing impact on other possible hands  
* AdditionalCoding_HCF_v001 runs pre-work for cross-hand assessment  
* AdditionalCoding_HCF_v001 creates routine for calculating number of potential hands    
* AdditionalCoding_HCF_v001 runs routine on dummy hand    
* AdditionalCoding_HCF_v001 compares likelihoods of other hand categories based on dummy hand  
* AdditionalCoding_HCF_v001 makes initial assessment of qualification rules  
  
### Expansions week of 27-NOV-2017  
* AdditionalCoding_HCF_v001 compares likelihoods of other hand categories based on multiple dummy hands  
* AdditionalCoding_HCF_v001 compares likelihoods of other hand categories based on additional dummy hands  
* AdditionalCoding_HCF_v001 creates card deck and random draw  
* AdditionalCoding_HCF_v001 creates multiple random draws  
* AdditionalCoding_HCF_v001 scores and ranks a selection of hands  
* AdditionalCoding_HCF_v001 plays out a selection of hand pairs  
* AdditionalCoding_HCF_v001 plays out 10,000 hand pairs  
  
### Expansions week of 04-DEC-2017  
* AdditionalCoding_HCF_v001 plays out 50,000 hand pairs  
* AdditionalCoding_HCF_v001 plays out 100,000 hand pairs  
* AdditionalCoding_HCF_v001 includes proc.time() benchmarking  
* AdditionalCoding_HCF_v001 plays out 500,000 hand pairs  
* AdditionalCoding_HCF_v001 fixes numSF() error and re-plays out 500,000 hand pairs  
* AdditionalCoding_HCF_v001 first pass at alternate hand drawing and scoring methodology  
* AdditionalCoding_HCF_v001 refines alternate hand drawing and scoring methodology  
  
### Expansions week of 11-DEC-2017  
* AdditionalCoding_HCF_v001 runs alternate methodology for 500,000 hand pairs  
* AdditionalCoding_HCF_v001 runs alternate methodology for 5 permutations of 1,000,000 hand pairs  
* AdditionalCoding_HCF_v001 optimizes suit drawing component by ~100x    
* AdditionalCoding_HCF_v001 optimizes hand playing component by ~20x    
* AdditionalCoding_HCF_v001 optimizes hand scoring component by ~5x  
* AdditionalCoding_HCF_v001 adds split/partition capability for hand scoring component  
* AdditionalCoding_HCF_v001 includes initial prep for cross-hand eliminations  
  
### Expansions week of 18-DEC-2017  
* AdditionalCoding_HCF_v001 further optimizes hand scoring component  
* AdditionalCoding_HCF_v001 doubles number of hands played  
* AdditionalCoding_HCF_v001 codifies former hard-coding for suit permutations  
* DataCamp_Insights_v003 captures Introduction to Tidyverse - Chapter 1 (Data Wrangling)  
* DataCamp_Insights_v003 captures Introduction to Tidyverse - Chapter 2 (Data Visualization)  
* DataCamp_Insights_v003 captures Introduction to Tidyverse - Chapter 3 (Grouping and Summarizing)  
* DataCamp_Insights_v003 captures Introduction to Tidyverse - Chapter 4 (Types of Visualizations)  

### Expansions week of 25-DEC-2017  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 1 (Introduction and Shiny Basics) - notes  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 1 (Introduction and Shiny Basics) - code for Shiny App #1  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 1 (Introduction and Shiny Basics) - code for Shiny App #2  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 1 (Introduction and Shiny Basics) - code for Shiny App #3  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - notes  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.1  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.2  

### Expansions week of 01-JAN-2018  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.3  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.4  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.5  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.6  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.7  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.8  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.9  
  
### Expansions week of 08-JAN-2018  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.10  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 2 (Inputs, Outputs, Rendering) - code for Shiny App #2.11  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - notes  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.1  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.2  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.3  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.4  
  
### Expansions week of 15-JAN-2018  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.5  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.6  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 3 (Reactive Programming) - code for Shiny App #3.7  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - notes  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.1  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.2  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.3  
  
### Expansions week of 22-JAN-2018  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.4  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.5  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.6  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.7  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.8  
* DataCamp_Insights_v003 captures Building Web Applications in R with Shiny - Chapter 4 (Customizing Appearance) - code for Shiny App #4.9  
* DataCamp_Insights_v003 captures Writing Efficient R Code - Chapter 1 (Art of Benchmarking)  
  
### Expansions week of 29-JAN-2018  
* DataCamp_Insights_v003 captures Writing Efficient R Code - Chapter 2 (Fine Tuning: Efficient Base R)  
* DataCamp_Insights_v003 captures Writing Efficient R Code - Chapter 3 (Diagnosing Problems: Code Profiling)  
* DataCamp_Insights_v003 captures Writing Efficient R Code - Chapter 4 (Turbo-Charged Code: Parallel Programming)  
* DataCamp_Insights_v003 captures String Manipulation in R with stringr - Chapter 1 (String Basics)  
* DataCamp_Insights_v003 captures String Manipulation in R with stringr - Chapter 2 (Introduction to stringr)  
* DataCamp_Insights_v003 captures String Manipulation in R with stringr - Chapter 3 (Pattern Matching with Regualar Expressions)  
* DataCamp_Insights_v003 captures String Manipulation in R with stringr - Chapter 4 (Advanced Mapping and Manipulation)  
  
### Expansions week of 05-FEB-2018  
* DataCamp_Insights_v003 captures String Manipulation in R with stringr - Chapter 5 (Case Studies)  
* DataCamp_Insights_v003 captures Working with Dates and Times in R - Chapter 1 (Dates and Times in R)  
* DataCamp_Insights_v003 captures Working with Dates and Times in R - Chapter 2 (Parsing and Manipulating Dates with lubridate)  
* DataCamp_Insights_v003 captures Working with Dates and Times in R - Chapter 3 (Arithmetic with Dates and Times)  
* DataCamp_Insights_v003 captures Working with Dates and Times in R - Chapter 4 (Problems in Practice)  
* DataCamp_Insights_v003 captures Scalable Data Processing in R - Chapter 1 (Working with Increasingly Large Datasets)  
* Split DataCamp_Insights_v003 so new components can go in DataCamp_Insights_v003_a to stay under DLL limit  

### Expansions week of 12-FEB-2018  
* DataCamp_Insights_v003_a captures Scalable Data Processing in R - Chapter 2 (Processing and Analyzing Data with bigmemory)  
* DataCamp_Insights_v003_a captures Scalable Data Processing in R - Chapter 3 (Working with iotools)  
* DataCamp_Insights_v003_a captures Scalable Data Processing in R - Chapter 4 (Case Study: Preliminary Analysis of Housing Data)  
* DataCamp_Insights_v003_a captures Working with Web Data in R - Chapter 1 (Downloading Files and Using API Clients)  
* DataCamp_Insights_v003_a captures Working with Web Data in R - Chapter 2 (Using httr to Interact with API Directly)  
* DataCamp_Insights_v003_a captures Working with Web Data in R - Chapter 3 (Handling JSON and XML)  
* DataCamp_Insights_v003_a captures Working with Web Data in R - Chapter 4 (Web Scraping with XPATH)  
  
### Expansions week of 19-FEB-2018  
* DataCamp_Insights_v003_a captures Working with Web Data in R - Chapter 5 (CSS Web Scraping and Final Case Study)  
* DataCamp_Insights_v003_a captures Data Visualization in R with lattice - Chapter 1 (Basic Plotting with lattice)  
* DataCamp_Insights_v003_a captures Data Visualization in R with lattice - Chapter 2 (Conditioning and the Formula Interface)  
* DataCamp_Insights_v003_a captures Data Visualization in R with lattice - Chapter 3 (Controlling Scales and Graphical Parameters)  
* DataCamp_Insights_v003_a captures Data Visualization in R with lattice - Chapter 4 (Customizing Plots Using Panel Functions)  
* DataCamp_Insights_v003_a captures Data Visualization in R with lattice - Chapter 5 (Extensions and the lattice Ecosystem)  
* DataCamp_Insights_v003_a captures Visualizing Time Series Data in R - Chapter 1 (R Time Series Visualization Tools)  
  
### Expansions week of 26-FEB-2018  
* DataCamp_Insights_v003_a captures Visualizing Time Series Data in R - Chapter 2 (Univariate Time Series)  
* DataCamp_Insights_v003_a captures Visualizing Time Series Data in R - Chapter 3 (Multivariate Time Series)  
* DataCamp_Insights_v003_a captures Visualizing Time Series Data in R - Chapter 4 (Case Study: Stock Picking for Portfolios)  
* DataCamp_Insights_v003_a captures Communicating with the Tidyverse - Chapter 1 (Custom ggplot2 Themes)  
* DataCamp_Insights_v003_a captures Communicating with the Tidyverse - Chapter 2 (Creating Custom and Unique Visualization)  
* DataCamp_Insights_v003_a captures Communicating with the Tidyverse - Chapter 3 (Introduction to R Markdown)  
* DataCamp_Insights_v003_a captures Communicating with the Tidyverse - Chapter 4 (Customizing R Markdown Reports)  
  
### Expansions week of 05-MAR-2018  
* DataCamp_Insights_v003_a captures Foundations of Probability in R - Chapter 1 (Binomial Distribution)  
* DataCamp_Insights_v003_a captures Foundations of Probability in R - Chapter 2 (Laws of Probability)  
* DataCamp_Insights_v003_a captures Foundations of Probability in R - Chapter 3 (Bayesian Statistics)  
* DataCamp_Insights_v003_a captures Foundations of Probability in R - Chapter 4 (Related Distributions)  
* DataCamp_Insights_v003_a captures Inference for Numerical Data - Chapter 1 (Bootstrapping for Parameter Estimates)  
* DataCamp_Insights_v003_a captures Inference for Numerical Data - Chapter 2 (Introducing the t-distribution)  
* DataCamp_Insights_v003_a captures Inference for Numerical Data - Chapter 3 (Inference for Difference in Two Parameters)  
  
### Expansions week of 12-MAR-2018  
* DataCamp_Insights_v003_a captures Inference for Numerical Data - Chapter 4 (Comparing Many Means)  
* DataCamp_Insights_v003_a captures Introduction to Statistics with R: Correlation and Linear Regression - Chapter 1 (Introduction to Correlation Coefficients)  
* DataCamp_Insights_v003_a captures Introduction to Statistics with R: Correlation and Linear Regression - Chapter 2 (Introduction to Linear Regression)  
* DataCamp_Insights_v003_a captures Introduction to Statistics with R: Correlation and Linear Regression - Chapter 3 (Linear Regression cont.)  
* DataCamp_Insights_v003_a captures Inference for Linear Regression - Chapter 1 (Inferential Ideas)  
* DataCamp_Insights_v003_a captures Inference for Linear Regression - Chapter 2 (Simulation Based Inference for Slope)  
* DataCamp_Insights_v003_a captures Inference for Linear Regression - Chapter 3 (t-Based Inference for Slope)  
  
### Expansions week of 19-MAR-2018  
* DataCamp_Insights_v003_a captures Inference for Linear Regression - Chapter 4 (Technical Conditions in Linear Regression)  
* DataCamp_Insights_v003_a captures Inference for Linear Regression - Chapter 5 (Building on Inference in Simple Regression)  
* DataCamp_Insights_v003_a captures Multiple and Logistic Regression - Chapter 1 (Parallel Slopes)  
* DataCamp_Insights_v003_a captures Multiple and Logistic Regression - Chapter 2 (Evaluating and Extending Parallel Slopes)  
* DataCamp_Insights_v003_a captures Multiple and Logistic Regression - Chapter 3 (Multiple Regression)  
* DataCamp_Insights_v003_a captures Multiple and Logistic Regression - Chapter 4 (Logistic Regression)  
* DataCamp_Insights_v003_a captures Multiple and Logistic Regression - Chapter 5 (Case Study)  
  
### Expansions week of 26-MAR-2018  
* DataCamp_Insights_v003_a captures Forecasting Using R - Chapter 1 (Exploring and Visualizing Time Series in R)  
* DataCamp_Insights_v003_a captures Forecasting Using R - Chapter 2 (Benchmark Methods and Forecast Accuracy)  
* DataCamp_Insights_v003_a captures Forecasting Using R - Chapter 3 (Exponential Smoothing)  
* DataCamp_Insights_v003_a captures Forecasting Using R - Chapter 4 (Forecasting with ARIMA Models)  
* DataCamp_Insights_v003_a captures Forecasting Using R - Chapter 5 (Advanced Methods)  
* DataCamp_Insights_v003_a captures Network Analysis in R - Chapter 1 (Introduction to Networks)  
* DataCamp_Insights_v003_a captures Network Analysis in R - Chapter 2 (Identifying Important Vertices in a Network)  
  
### Expansions week of 02-APR-2018  
* DataCamp_Insights_v003_a captures Network Analysis in R - Chapter 3 (Characterizing Network Structures)  
* DataCamp_Insights_v003_a captures Network Analysis in R - Chapter 4 (Identifying Special Relationships)  
* DataCamp_Insights_v003_a captures Spatial Statistics in R - Chapter 1 (Introduction)  
* DataCamp_Insights_v003_a captures Spatial Statistics in R - Chapter 2 (Point Pattern Analysis)  
* DataCamp_Insights_v003_a captures Spatial Statistics in R - Chapter 3 (Areal Statistics)  
* DataCamp_Insights_v003_a captures Spatial Statistics in R - Chapter 4 (Geostatistics)  
* Split DataCamp_Insights_v003_a so new components can go in DataCamp_Insights_v003_b to stay under DLL limit  
* DataCamp_Insights_v003_a captures everything prior to Spatial Statistics in R  
* DataCamp_Insights_v003_b captures everything starting with Spatial Statistics in R  
* DataCamp_Insights_v003_b captures Spatial Analysis in R with sf and raster - Chapter 1 (Vector and Raster Spatial Data in R)  
  
### Expansions week of 09-APR-2018  
* DataCamp_Insights_v003_b captures Spatial Analysis in R with sf and raster - Chapter 2 (Preparing Layers for Spatial Analysis)  
* DataCamp_Insights_v003_b captures Spatial Analysis in R with sf and raster - Chapter 3 (Conducting Spatial Analysis)  
* DataCamp_Insights_v003_b captures Spatial Analysis in R with sf and raster - Chapter 4 (Combine Skills in Mini-Analysis)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R - Chapter 1 (Fast and Dirty - Polarity Scoring)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R - Chapter 2 (Sentiment Analysis the tidytext Way)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R - Chapter 3 (Visualizing Sentiment)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R - Chapter 4 (Case Study: Airbnb)  
  
### Expansions week of 16-APR-2018  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R: The Tidy Way - Chapter 1 (Tweets Across the United States)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R: The Tidy Way - Chapter 2 (Shakespeare Sentiments)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R: The Tidy Way - Chapter 3 (Analyzing TV News)  
* DataCamp_Insights_v003_b captures Sentiment Analysis in R: The Tidy Way - Chapter 4 (Happy Songs)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Regression - Chapter 1 (What is Regression)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Regression - Chapter 2 (Training and Evaluating Regression Models)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Regression - Chapter 3 (Issues to Consider)  
  
### Expansions week of 23-APR-2018  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Regression - Chapter 4 (Dealing with Non-Linear Responses)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Regression - Chapter 5 (Tree Based Models)  
* DataCamp_Insights_v003_b captures Machine Learning with Tree-Based Models in R - Chapter 1 (Classification Trees)  
* DataCamp_Insights_v003_b captures Machine Learning with Tree-Based Models in R - Chapter 2 (Regression Trees)  
* DataCamp_Insights_v003_b captures Machine Learning with Tree-Based Models in R - Chapter 3 (Bagged Trees)  
* DataCamp_Insights_v003_b captures Machine Learning with Tree-Based Models in R - Chapter 4 (Random Forests)  
* DataCamp_Insights_v003_b captures Machine Learning with Tree-Based Models in R - Chapter 5 (Boosted Trees)  
  
### Expansions week of 30-APR-2018  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Classification - Chapter 1 (k-Nearest Neighbors kNN)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Classification - Chapter 2 (Naive Bayes)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Classification - Chapter 3 (Logistic Regression)  
* DataCamp_Insights_v003_b captures Supervised Learning in R: Classification - Chapter 4 (Classification Trees)  
* DataCamp_Insights_v003_b captures Introduction to R Using sparklyr - Chapter 1 (Starting Spark with dplyr)  
* DataCamp_Insights_v003_b captures Introduction to R Using sparklyr - Chapter 2 (Advanced dplyr)  
* DataCamp_Insights_v003_b captures Introduction to R Using sparklyr - Chapter 3 (Native Interfaces to Manipulate Spark DataFrames)  
  
### Expansions week of 07-MAY-2018  
* DataCamp_Insights_v003_b captures Introduction to R Using sparklyr - Chapter 4 (Case Study)  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 1 (Shiny Review) - notes  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 1 (Shiny Review) - code  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 2 (Making good plots with Shiny) - notes  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 2 (Making good plots with Shiny) - code  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 3 (Explore datasets interactively with Shiny) - notes  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 3 (Explore datasets interactively with Shiny) - code  
  
### Expansions week of 14-MAY-2018  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 4 (Shiny Word Clouds) - notes  
* DataCamp_Insights_v003_b captures Building Web Applications in R with Shiny: Case Studies - Chapter 4 (Shiny Word Clouds) - code  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Moderation and Mediation - Chapter 1 (Moderation)  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Moderation and Mediation - Chapter 2 (Introduction to Centering Predictors)  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Moderation and Mediation - Chapter 3 (Intro to Mediation)  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Multiple Regression - Chapter 1 (Introduction to Multiple Regression)  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Multiple Regression - Chapter 2 (Intuition Behind Estimation of Multiple Regression Coefficients)  
  
### Expansions week of 21-MAY-2018  
* DataCamp_Insights_v003_b captures Introduction to Statistics with R: Multiple Regression - Chapter 3 (Dummy Coding)  
* DataCamp_Insights_v003_b captures Cluster Analysis in R - Chapter 1 (Calculating Distance Between Objects)  
* DataCamp_Insights_v003_b captures Cluster Analysis in R - Chapter 2 (Hierarchical Clustering)  
* DataCamp_Insights_v003_b captures Cluster Analysis in R - Chapter 3 (K-Means Clustering)  
* DataCamp_Insights_v003_b captures Cluster Analysis in R - Chapter 4 (Case Study: National Occupation Mean Wage)  
* DataCamp_Insights_v003_b captures Building Dashboards with shinydashboard - Chapter 1 (Building Static Dashboards)  
* DataCamp_Insights_v003_b captures Building Dashboards with shinydashboard - Chapter 2 (Building Dynamic Dashboards)  
  
### Expansions week of 28-MAY-2018  
* DataCamp_Insights_v003_b captures Building Dashboards with shinydashboard - Chapter 3 (Customizing Style)  
* DataCamp_Insights_v003_b captures Building Dashboards with shinydashboard - Chapter 4 (Case Study)  
* Split DataCamp_Insights_v003_b so new components can go in DataCamp_Insights_v003_c to stay under DLL limit  
* DataCamp_Insights_v003_b captures everything prior to Hierarchical and Mixed Effects Models  
* DataCamp_Insights_v003_c captures Hierarchical and Mixed Effects Models - Chapter 1 (Overview and Introduction)  
* DataCamp_Insights_v003_c captures Hierarchical and Mixed Effects Models - Chapter 2 (Linear Mixed Effect Models)  
* DataCamp_Insights_v003_c captures Hierarchical and Mixed Effects Models - Chapter 3 (Generalized Linear Mixed Effect Models)  
* DataCamp_Insights_v003_c captures Hierarchical and Mixed Effects Models - Chapter 4 (Repeated Measures)  
* DataCamp_Insights_v003_c captures Forecasting Product Demand in R - Chapter 1 (Forecasting Demand with Time Series)  
  
### Expansions week of 04-JUN-2018  
* DataCamp_Insights_v003_c captures Forecasting Product Demand in R - Chapter 2 (Components of Demand)  
* DataCamp_Insights_v003_c captures Forecasting Product Demand in R - Chapter 3 (Blending Regression with Time Series)  
* DataCamp_Insights_v003_c captures Forecasting Product Demand in R - Chapter 4 (Hierarchical Forecasting)  
* DataCamp_Insights_v003_c captures HR Analytics in R - Chapter 1 (Identifying Best Recruiting Sources)  
* DataCamp_Insights_v003_c captures HR Analytics in R - Chapter 2 (Drivers of Low Engagement)  
* DataCamp_Insights_v003_c captures HR Analytics in R - Chapter 3 (New Hire Pay)  
* DataCamp_Insights_v003_c captures HR Analytics in R - Chapter 4 (Performance Rating Consistency)  
  
### Expansions week of 11-JUN-2018  
* DataCamp_Insights_v003_c captures HR Analytics in R - Chapter 5 (Employee Safety Data)  
* DataCamp_Insights_v003_c captures Supervised Learning in R: Case Studies - Chapter 1 (Cars Data)  
* DataCamp_Insights_v003_c captures Supervised Learning in R: Case Studies - Chapter 2 (Stack Overflow Developer Data)  
* DataCamp_Insights_v003_c captures Supervised Learning in R: Case Studies - Chapter 3 (Voting)  
* DataCamp_Insights_v003_c captures Supervised Learning in R: Case Studies - Chapter 4 (Nuns)  
* DataCamp_Insights_v003_c captures Business Process Analytics in R - Chapter 1 (Introduction to Process Analysis)  
* DataCamp_Insights_v003_c captures Business Process Analytics in R - Chapter 2 (Analysis Techniques) - notes  
  
### Expansions week of 18-JUN-2018  
* DataCamp_Insights_v003_c captures Business Process Analytics in R - Chapter 2 (Analysis Techniques) - code  
* DataCamp_Insights_v003_c captures Business Process Analytics in R - Chapter 3 (Event Data Processing)  
* DataCamp_Insights_v003_c captures Business Process Analytics in R - Chapter 4 (Case Study)  
* DataCamp_Insights_v003_c captures Network Science in R - A Tidy Approach - Chapter 1 (Hubs of the Network)  
* DataCamp_Insights_v003_c captures Network Science in R - A Tidy Approach - Chapter 2 (Weakness and Strength)  
* DataCamp_Insights_v003_c captures Network Science in R - A Tidy Approach - Chapter 3 (Connection Patterns)  
* DataCamp_Insights_v003_c captures Network Science in R - A Tidy Approach - Chapter 4 (Similarity Clusters)  
  
### Expansions week of 25-JUN-2018  
* DataCamp_Insights_v003_c captures Data Privacy and Anonymization in R - Chapter 1 (Introduction to Data Privacy)  
* DataCamp_Insights_v003_c captures Data Privacy and Anonymization in R - Chapter 2 (Introduction to Differential Privacy)  
* DataCamp_Insights_v003_c captures Data Privacy and Anonymization in R - Chapter 3 (Differentially Private Properties)  
* DataCamp_Insights_v003_c captures Data Privacy and Anonymization in R - Chapter 4 (Differentially Private Data Synthesis)  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 1 (Modeling Customer Lifetime Value with Linear Regression)  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 2 (Logistic Regression for Churn Prevention)  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 3 (Modeling Time to Reorder with Survival Analysis) - notes  
  
### Expansions week of 02-JUL-2018  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 3 (Modeling Time to Reorder with Survival Analysis) - code  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 4 (Reducing Dimensionality with Principal Component Analysis) - notes  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Statistical Modeling - Chapter 4 (Reducing Dimensionality with Principal Component Analysis) - code  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 1 (Setting Up Interactive Web Maps)  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 2 (Plotting Points) - notes  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 3 (Groups, Layers, Extras) - notes  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 2 (Plotting Points) - code  
  
### Expansions week of 09-JUL-2018  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 3 (Groups, Layers, Extras) - code  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 4 (Plotting Polygons) - notes  
* DataCamp_Insights_v003_c captures Interactive Maps with leaflet in R - Chapter 4 (Plotting Polygons) - code  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 1 (Introduction)  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 2 (Support Vector Classifiers - Linear Kernels) - notes  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 2 (Support Vector Classifiers - Linear Kernels) - code  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 3 (Polynomial Kernels) - notes  
  
### Expansions week of 16-JUL-2018  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 3 (Polynomial Kernels) - code  
* DataCamp_Insights_v003_c captures Support Vector Machines in R - Chapter 4 (Radial Basis Kernel Functions)  
* DataCamp_Insights_v003_c captures Experimental Design in R - Chapter 1 (Introduction to Experimental Design)  
* DataCamp_Insights_v003_c captures Experimental Design in R - Chapter 2 (Basic Experiments)  
* DataCamp_Insights_v003_c captures Experimental Design in R - Chapter 3 (Randomized Complete and Balanced Incomplete Block Design)  
* DataCamp_Insights_v003_c captures Experimental Design in R - Ch. 4 (Latin Squares, Graeco-Latin Squares, Factorial Experiments)  
* DataCamp_Insights_v003_c captures Structural Equation Modeling with lavaan in R - Chapter 1 (One-Factor Models) - notes  
  
### Expansions week of 23-JUL-2018  
* DataCamp_Insights_v003_c captures Structural Equation Modeling with lavaan in R - Chapter 1 (One-Factor Models) - code  
* DataCamp_Insights_v003_c captures Structural Equation Modeling with lavaan in R - Chapter 2 (Multi-Factor Models)  
* DataCamp_Insights_v003_c captures Structural Equation Modeling with lavaan in R - Chapter 3 (Troubleshooting Model Errors and Diagrams)  
* DataCamp_Insights_v003_c captures Structural Equation Modeling with lavaan in R - Chapter 4 (Full Example and Extension)  
* DataCamp_Insights_v003_c captures Working with Data in the Tidyverse - Chapter 1 (Explore Data)  
* DataCamp_Insights_v003_c captures Working with Data in the Tidyverse - Chapter 2 (Tame Data)  
* DataCamp_Insights_v003_c captures Working with Data in the Tidyverse - Chapter 3 (Tidy Data)  
  
### Expansions week of 30-JUL-2018  
* DataCamp_Insights_v003_c captures Working with Data in the Tidyverse - Chapter 4 (Transform Data)  
* DataCamp_Insights_v003_c captures Modeling Data in the Tidyverse - Chapter 1 (Introduction to Modeling)  
* DataCamp_Insights_v003_c captures Modeling Data in the Tidyverse - Chapter 2 (Modeling with Regression)  
* DataCamp_Insights_v003_c captures Modeling Data in the Tidyverse - Chapter 3 (Modeling with Multiple Regression)  
* DataCamp_Insights_v003_c captures Modeling Data in the Tidyverse - Chapter 4 (Model Selection and Assessment) - notes  
* DataCamp_Insights_v003_c captures Modeling Data in the Tidyverse - Chapter 4 (Model Selection and Assessment) - code  
* DataCamp_Insights_v003_c captures Analyzing Survey Data in R - Chapter 1 (Introduction to Survey Data) - notes  
  
### Expansions week of 06-AUG-2018  
* DataCamp_Insights_v003_c captures Analyzing Survey Data in R - Chapter 1 (Introduction to Survey Data) - code  
* DataCamp_Insights_v003_c captures Analyzing Survey Data in R - Chapter 2 (Exploring Categorical Data)  
* DataCamp_Insights_v003_c captures Analyzing Survey Data in R - Chapter 3 (Exploring Quantitative Data)  
* DataCamp_Insights_v003_c captures Analyzing Survey Data in R - Chapter 4 (Modeling Quantitative Data)  
* DataCamp_Insights_v003_c captures Inference for Categorical Data - Chapter 1 (Inference for a Single Parameter)  
* DataCamp_Insights_v003_c captures Inference for Categorical Data - Chapter 2 (Proportions - Testing and Power)  
* DataCamp_Insights_v003_c captures Inference for Categorical Data - Chapter 3 (Comparing Many Parameters - Independence)  
  
### Expansions week of 13-AUG-2018  
* DataCamp_Insights_v003_c captures Inference for Categorical Data - Chapter 4 (Comparing Many Parameters - Goodness of Fit)  
* DataCamp_Insights_v003_c captures Building Dashboards with flexdashboard - Chapter 1 (Dashboard Layouts)  
* DataCamp_Insights_v003_c captures Building Dashboards with flexdashboard - Chapter 2 (Data Visualization for Dashboards)  
* DataCamp_Insights_v003_c captures Building Dashboards with flexdashboard - Chapter 3 (Dashboard Components)  
* DataCamp_Insights_v003_c captures Building Dashboards with flexdashboard - Chapter 4 (Adding Interactivity with Shiny)  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 1 (Exploring Graphs Through Time)  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 2 (Talk About R on Twitter) - notes  
  
### Expansions week of 20-AUG-2018  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 2 (Talk About R on Twitter) - code  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 3 (Bike Sharing in Chicago) - notes  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 3 (Bike Sharing in Chicago) - code  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 4 (Other Ways to Visualize Graph Data) - notes  
* DataCamp_Insights_v003_c captures Network Analysis in R: Case Studies - Chapter 4 (Other Ways to Visualize Graph Data) - code  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 1 (What is Bayesian Analysis?) - notes  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 1 (What is Bayesian Analysis?) - code  
  
### Expansions week of 27-AUG-2018  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 2 (How Does Bayesian Inference Work?) - notes  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 2 (How Does Bayesian Inference Work?) - code  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 3 (Why Use Bayesian Data Analysis?) - notes  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 3 (Why Use Bayesian Data Analysis?) - code  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 4 (Bayesian Inference with Bayes' Theorem) - notes  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 4 (Bayesian Inference with Bayes' Theorem) - code  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 5 (More Parameters, Data, and Bayes) - notes  
  
### Expansions week of 03-SEP-2018  
* DataCamp_Insights_v003_c captures Fundamentals of Bayesian Analysis in R - Chapter 5 (More Parameters, Data, and Bayes) - code  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 1 (Introduction to Factor Variables) - notes  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 1 (Introduction to Factor Variables) - code  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 2 (Manipulating Factor Variables) - notes  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 2 (Manipulating Factor Variables) - code  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 3 (Creating Factor Variables) - notes  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 4 (Case Study on Flight Etiquette) - notes  
  
### Expansions week of 10-SEP-2018  
* DataCamp_Insights_v003_c captures Bayesian Modeling with RJAGS - Chapter 1 (Introduction to Bayesian Modeling) - notes  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 3 (Creating Factor Variables) - code  
* DataCamp_Insights_v003_c captures Bayesian Modeling with RJAGS - Chapter 2 (Bayesian Models and Markov Chains) - notes  
* DataCamp_Insights_v003_c captures Bayesian Modeling with RJAGS - Chapter 3 (Bayesian Inference and Prediction) - notes  
* DataCamp_Insights_v003_c captures Bayesian Modeling with RJAGS - Chapter 4 (Multivariate and Generalized Linear Models) - notes  
* DataCamp_Insights_v003_c captures Categorical Data in the Tidyverse - Chapter 4 (Case Study on Flight Etiquette) - code  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 1 (Can I Run My Application in Parallel?) - notes  
  
### Expansions week of 17-SEP-2018  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 1 (Can I Run My Application in Parallel?) - code  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 2 (The parallel package) - notes  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 2 (The parallel package) - code  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 3 (foreach, future.apply, Load Balancing) - notes  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 4 (Random Numbers and Reproducibility) - notes  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 3 (foreach, future.apply, Load Balancing) - code  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Choice Modeling - Chapter 1 (Quickstart Guide) - notes  
  
### Expansions week of 24-SEP-2018  
* DataCamp_Insights_v003_c captures Parallel Programming in R - Chapter 4 (Random Numbers and Reproducibility) - code  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Choice Modeling - Chapter 2 (Managing and Summarizing Choice Data) - notes  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Choice Modeling - Chapter 3 (Building Choice Models) - notes  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Choice Modeling - Chapter 2 (Managing and Summarizing Choice Data) - code  
* DataCamp_Insights_v003_c captures Marketing Analytics in R: Choice Modeling - Chapter 4 (Hierarchical Choice Models) - notes  
* DataCamp_Insights_v003_c captures Single-Cell RNA-Seq Workflows in R - Chapter 1 (What is Single-Cell RNA Seq?) - notes  
* DataCamp_Insights_v003_c captures Single-Cell RNA-Seq Workflows in R - Chapter 2 (Quality Control and Normalization) - notes  
  
### Expansions week of 01-OCT-2018  
* DataCamp_Insights_v003_c captures Single-Cell RNA-Seq Workflows in R - Chapter 3 (Visualization and Dimensionality Reduction) - notes  
* DataCamp_Insights_v003_c captures Single-Cell RNA-Seq Workflows in R - Chapter 4 (Cell Clustering and Differential Expression Analysis) - notes  
* DataCamp_Insights_v003_c captures Differential Expression Analysis in R with limma - Chapter 1 (Differential Expression Analysis) - notes  
* DataCamp_Insights_v003_c captures Differential Expression Analysis in R with limma - Chapter 2 (Flexible Models for Common Study Designs) - notes  
* DataCamp_Insights_v003_c captures Differential Expression Analysis in R with limma - Chapter 3 (Pre-processing and Post-processing) - notes  
* DataCamp_Insights_v003_c captures Differential Expression Analysis in R with limma - Chapter 4 (Case Study: Effect of Doxorubicin Treatment) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with bokeh - Chapter 1 (rbokeh Introduction)  
  
### Expansions week of 08-OCT-2018  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with bokeh - Chapter 2 (rbokeh Aestehtic Attributes and Figure Options) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with bokeh - Chapter 3 (Data Manipulation for Visualization and More rbokeh Layers) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with bokeh - Chapter 4 (Grid Plots and Maps) - notes  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 1 (Mini Case Study in A/B Testing) - notes  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 1 (Mini Case Study in A/B Testing) - code  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 2 (Mini Case Study in A/B Testing - Part II) - notes  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 2 (Mini Case Study in A/B Testing - Part II) - code  
  
### Expansions week of 15-OCT-2018  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 3 (Experimental Design in A/B Testing) - notes  
* DataCamp_Insights_v003_c captures A/B Testing in R - Chapter 4 (Statistical Analyses in A/B Testing) - notes  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 1 (Introduction to Mixture Models) - notes  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 1 (Introduction to Mixture Models) - code  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 2 (Structure of Mixture Models and Parameter Estimation) - notes  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 2 (Structure of Mixture Models and Parameter Estimation) - code  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 3 (Mixture of Gaussians with flexmix) - notes  
  
### Expansions week of 22-OCT-2018  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 3 (Mixture of Gaussians with flexmix) - code  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 4 (Mixture Models Beyond Gaussians) - notes  
* DataCamp_Insights_v003_c captures Mixture Models in R - Chapter 4 (Mixture Models Beyond Gaussians) - code  
* DataCamp_Insights_v003_c captures Developing R Packages - Chapter 1 (The R Package Structure) - notes  
* DataCamp_Insights_v003_c captures Developing R Packages - Chapter 2 (Documenting Packages) - notes  
* DataCamp_Insights_v003_c captures Developing R Packages - Chapter 3 (Checking and Building Packages) - notes  
* DataCamp_Insights_v003_c captures Developing R Packages - Chapter 4 (Adding Unit Tests to R Packages) - notes  
  
### Expansions week of 29-OCT-2018  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 1 (Evaluating Your Measure with Factor Analysis) - notes  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 2 (Multidimensional EFA) - notes  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 3 (Confirmatory Factor Analysis) - notes  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 4 (Refining Your Measure and Model) - notes  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 1 (Evaluating Your Measure with Factor Analysis) - code  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 2 (Multidimensional EFA) - code  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 3 (Confirmatory Factor Analysis) - code  
  
### Expansions week of 05-NOV-2018  
* DataCamp_Insights_v003_c captures Factor Analysis in R - Chapter 4 (Refining Your Measure and Model) - code  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 1 (GLM - Extension of Regression Toolbox) - notes  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 2 (Logistic Regression) - notes  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 3 (Interpreting and Visualizing GLMs) - notes  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 4 (Multiple Regression with GLMs) - notes  
* DataCamp_Insights_v003_c captures Introduction to Bioconductor - Chapter 1 (What is Bioconductor?) - notes  
* DataCamp_Insights_v003_c captures Introduction to Bioconductor - Chapter 2 (Biostrings and When to use Them) - notes  
  
### Expansions week of 12-NOV-2018  
* DataCamp_Insights_v003_c captures Introduction to Bioconductor - Chapter 3 (IRanges and GenomicRanges) - notes  
* DataCamp_Insights_v003_c captures Introduction to Bioconductor - Chapter 4 (Introducing ShortRead) - notes  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 1 (GLM - Extension of Regression Toolbox) - code  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 2 (Logistic Regression) - code  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 3 (Interpreting and Visualizing GLMs) - code  
* DataCamp_Insights_v003_c captures Generalized Linear Models in R - Chapter 4 (Multiple Regression with GLMs) - code  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 1 (Intro to Generalized Additive Models) - notes  
  
### Expansions week of 19-NOV-2018  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 2 (Interpreting and Visualizing GAMs) - notes  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 3 (Spatial GAMs and Interactions) - notes  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 4 (Logistic GAM for Classification) - notes  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 1 (Intro to Generalized Additive Models) - code  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 2 (Interpreting and Visualizing GAMs) - code  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 3 (Spatial GAMs and Interactions) - code  
* DataCamp_Insights_v003_c captures Non-Linear Modeling in R with GAM - Chapter 4 (Logistic GAM for Classification) - code  
  
### Expansions week of 26-NOV-2018  
* DataCamp_Insights_v003_c captures Machine Learning in the Tidyverse - Chapter 1 (Foundations of Tidy Machine Learning) - notes  
* DataCamp_Insights_v003_c captures Machine Learning in the Tidyverse - Chapter 2 (Multiple Models with Broom) - notes  
* DataCamp_Insights_v003_c captures Machine Learning in the Tidyverse - Chapter 3 (Build, Tune, and Evaluate Regression Models) - notes  
* DataCamp_Insights_v003_c captures Machine Learning in the Tidyverse - Chapter 4 (Build, Tune, and Evaluate Classification Models) - notes  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 1 (Introductions, Networks, and Labeled Networks) - notes  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 2 (Homophily) - notes  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 3 (Network Featurization) - notes  
  
### Expansions week of 03-DEC-2018  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 4 (Putting it all Together) - notes  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 1 (Introductions, Networks, and Labeled Networks) - code  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 2 (Homophily) - code  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 3 (Network Featurization) - code  
* DataCamp_Insights_v003_c captures Predictive Analytics Using Networked Data in R - Chapter 4 (Putting it all Together) - code  
* DataCamp_Insights_v003_c captures Bayesian Regression with rstanarm - Chapter 1 (Introduction to Bayesian Linear Models) - notes  
* DataCamp_Insights_v003_c captures Bayesian Regression with rstanarm - Chapter 2 (Modifying a Bayesian Model) - notes  
  
### Expansions week of 10-DEC-2018  
* DataCamp_Insights_v003_c captures Bayesian Regression with rstanarm - Chapter 3 (Assessing Model Fit) - notes  
* DataCamp_Insights_v003_c captures Bayesian Regression with rstanarm - Chapter 4 (Presenting and Using Bayesian Regression) - notes  
* DataCamp_Insights_v003_c captures CnIP-seq Workflows in R - Chapter 1 (Introduction to ChIP-seq) - notes  
* DataCamp_Insights_v003_c captures CnIP-seq Workflows in R - Chapter 2 (Preparing ChIP-seq Data) - notes  
* DataCamp_Insights_v003_c captures CnIP-seq Workflows in R - Chapter 3 (Comparing ChIP-seq Samples) - notes  
* DataCamp_Insights_v003_c captures CnIP-seq Workflows in R - Chapter 4 (Peaks to Genes to Function) - notes  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 1 (Principles) - notes  
  
### Expansions week of 17-DEC-2018  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 2 (Trial Designs) - notes  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 3 (Sample Size and Power) - notes  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 4 (Statistical Analysis) - notes  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 1 (Principles) - code  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 2 (Trial Designs) - code  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 3 (Sample Size and Power) - code  
* DataCamp_Insights_v003_c captures Designing and Analyzing Clinical Trials in R - Chapter 4 (Statistical Analysis) - code  
  
### Expansions week of 24-DEC-2018  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 1 (Intro to Valuations) - notes  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 1 (Intro to Valuations) - code  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 2 (Key Financial Concepts) - notes  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 2 (Key Financial Concepts) - code  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 3 (Prioritizing Profitability) - notes  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 3 (Prioritizing Profitability) - code  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 4 (Understanding Outcomes) - notes  
  
### Expansions week of 31-DEC-2018  
* DataCamp_Insights_v003_c captures Financial Analytics in R - Chapter 4 (Understanding Outcomes) - code  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 1 (General Strategies for Visualizing Big Data) - notes  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 2 (ggplot2 and Trelliscope JS) - notes  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 3 (Trelliscope in the Tidyverse) - notes  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 4 (Case Study: Montreal BIXI Bike Data) - notes  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 1 (General Strategies for Visualizing Big Data) - code  
* DataCamp_Insights_v003_c captures Visualizing Big Data with Trelliscope - Chapter 4 (Case Study: Montreal BIXI Bike Data) - code  
  
### Expansions week of 07-JAN-2019  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 1 (Proportions of a Whole) - notes  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 2 (Point Data) - notes  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 3 (Single Distributions) - notes  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 4 (Comparing Distributions) - notes  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 1 (Proportions of a Whole) - code  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 2 (Point Data) - code  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 3 (Single Distributions) - code  
  
### Expansions week of 14-JAN-2019  
* DataCamp_Insights_v003_c captures Visualization Best Practices in R - Chapter 4 (Comparing Distributions) - code  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 1 (Introduction to Linear Algebra) - notes  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 2 (Matrix-Vector Equations) - notes  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 3 (Eigenvalues and Eigenvectors) - notes  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 4 (Principal Component Analysis) - notes  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 1 (Introduction to Linear Algebra) - code  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 2 (Matrix-Vector Equations) - code  
  
### Expansions week of 21-JAN-2019  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 3 (Eigenvalues and Eigenvectors) - code  
* DataCamp_Insights_v003_c captures Linear Algebra for Data Science in R - Chapter 4 (Principal Component Analysis) - code  
* DataCamp_Insights_v003_c captures HR Analytics in R: Predicting Employee Churn - Chapter 1 (Introduction) - notes  
* DataCamp_Insights_v003_c captures HR Analytics in R: Predicting Employee Churn - Chapter 2 (Feature Engineering) - notes  
* DataCamp_Insights_v003_c captures HR Analytics in R: Predicting Employee Churn - Chapter 3 (Predicting Turnover) - notes  
* DataCamp_Insights_v003_c captures HR Analytics in R: Predicting Employee Churn - Chapter 4 (Model Validation, Intervention, and ROI) - notes  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 1 (Rationale) - notes  
  
### Expansions week of 28-JAN-2019  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 2 (Wrangling and Tidying Missing Values) - notes  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 3 (Testing Missing Relationships) - notes  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 4 (Imputation) - notes  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 1 (Rationale) - code  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 2 (Wrangling and Tidying Missing Values) - code  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 3 (Testing Missing Relationships) - code  
* DataCamp_Insights_v003_c captures Dealing with Missing Data in R - Chapter 4 (Imputation) - code  
  
### Expansions week of 04-FEB-2019  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 1 (Presidential Job Approval Polls) - notes  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 2 (US House and Senate Polling) - notes  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 3 (Election Results and Political Demography) - notes  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 4 (Predicting the Future of Politics) - notes  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 1 (Presidential Job Approval Polls) - code  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 2 (US House and Senate Polling) - code  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 3 (Election Results and Political Demography) - code  
  
### Expansions week of 11-FEB-2019  
* DataCamp_Insights_v003_c captures Analyzing Election and Polling Data in R - Chapter 4 (Predicting the Future of Politics) - code  
* DataCamp_Insights_v003_c captures Analyzing US Census Data in R - Chapter 1 (Census Data with R in tidycensus) - notes  
* DataCamp_Insights_v003_c captures Analyzing US Census Data in R - Chapter 2 (Wrangling US Census Data) - notes  
* DataCamp_Insights_v003_c captures Analyzing US Census Data in R - Chapter 3 (US Census Geographic Data in R) - notes  
* DataCamp_Insights_v003_c captures Analyzing US Census Data in R - Chapter 4 (Mapping US Census Data) - notes  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Chapter 1 (Reading and Plotting Multivariate Data) - notes  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Ch 2 (Multivariate Normal Distribution) - notes  
  
### Expansions week of 18-FEB-2019  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Ch 3 (Other Multivariate Distributions) - notes  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Chapter 4 (Principal Component Analysis and Multidimensional Scaling) - notes  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Chapter 1 (Reading and Plotting Multivariate Data) - code  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Ch 2 (Multivariate Normal Distribution) - code  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Ch 3 (Other Multivariate Distributions) - code  
* DataCamp_Insights_v003_c captures Multivariate Probability Distributions in R - Chapter 4 (Principal Component Analysis and Multidimensional Scaling) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 1 (Programming with purrr) - notes  
  
### Expansions week of 25-FEB-2019  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 2 (Functional Programming from Theory to Practice) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 3 (Better Code with purrr) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 4 (Case Study) - notes  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 1 (Simplifying Iteration and Lists with purrr) - notes  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 2 (More Complex Iterations) - notes  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 3 (Troubleshooting Lists with purrr) - notes  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 4 (Problem Solving w/ purrr) - notes  
  
### Expansions week of 04-MAR-2019  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 1 (Programming with purrr) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 2 (Functional Programming from Theory to Practice) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 3 (Better Code with purrr) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 4 (Case Study) - code  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 1 (Simplifying Iteration and Lists with purrr) - code  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 2 (More Complex Iterations) - code  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 3 (Troubleshooting Lists with purrr) - code  
  
### Expansions week of 11-MAR-2019  
* DataCamp_Insights_v003_c captures Foundations of Functional Programming with purrr - Chapter 4 (Problem Solving w/ purrr) - code  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 1 (Join Multiple data.tables) - notes  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 2 (Joins Using data.table Syntax) - notes  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 3 (Diagnosing and Fixing Common Join Problems) - notes  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 4 (Concatenating and Reshaping data.table) - notes  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 1 (Introduction and Motivation) - notes  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 2 (Social Network Analysis) - notes  
  
### Expansions week of 18-MAR-2019  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 3 (Imbalanced Class Distributions) - notes  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 4 (Digit Analysis and Robust Statistics) - notes  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 1 (Principal Component Analysis) - notes  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 2 (Advanced PCA and Non-Negative Matrix Factorization) - notes  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 3 (Exploratory Factor Analysis) - notes  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 4 (Advanced EFA) - notes  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 1 (Join Multiple data.tables) - code  
  
### Expansions week of 25-MAR-2019  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 2 (Joins Using data.table Syntax) - code  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 3 (Diagnosing and Fixing Common Join Problems) - code  
* DataCamp_Insights_v003_c captures Foundations of Joining Data in R with data.table - Chapter 4 (Concatenating and Reshaping data.table) - code  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 1 (Introduction and Motivation) - code  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 2 (Social Network Analysis) - code  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 3 (Imbalanced Class Distributions) - code  
* DataCamp_Insights_v003_c captures Fraud Detection in R - Chapter 4 (Digit Analysis and Robust Statistics) - code  
  
### Expansions week of 01-APR-2019  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 1 (Statistical Outlier Detection) - notes  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 2 (Distance and Density Based Anomaly Detection) - notes  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 3 (Isolation Forest) - notes  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 4 (Comparing Performance) - notes  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 1 (Principal Component Analysis) - code  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 2 (Advanced PCA and Non-Negative Matrix Factorization) - code  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 3 (Exploratory Factor Analysis) - code  
  
### Expansions week of 08-APR-2019  
* DataCamp_Insights_v003_c captures Dimensionality Reduction in R - Chapter 4 (Advanced EFA) - notes  
* DataCamp_Insights_v003_c captures GARCH Models in R - Chapter 1 (Standard GARCH Model as the Workhorse) - notes  
* DataCamp_Insights_v003_c captures GARCH Models in R - Chapter 2 (Improvements of the Normal GARCH Model) - notes  
* DataCamp_Insights_v003_c captures GARCH Models in R - Chapter 3 (Performance Evaluation) - notes  
* DataCamp_Insights_v003_c captures GARCH Models in R - Chapter 4 (Applications) - notes  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 1 (Statistical Outlier Detection) - code  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 2 (Distance and Density Based Anomaly Detection) - code  
  
### Expansions week of 15-APR-2019  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 3 (Isolation Forest) - code  
* DataCamp_Insights_v003_c captures Anomaly Detection in R - Chapter 4 (Comparing Performance) - code  
* DataCamp_Insights_v003_c captures RNA-Seq Differential Expression Analysis - Chapter 1 (Introduction to RNA-Seq Theory and Workflow) - notes  
* DataCamp_Insights_v003_c captures RNA-Seq Differential Expression Analysis - Chapter 2 (Exploratory Data Analysis) - notes  
* DataCamp_Insights_v003_c captures RNA-Seq Differential Expression Analysis - Chapter 3 (Differential Expression Analysis with DESeq2) - notes  
* DataCamp_Insights_v003_c captures RNA-Seq Differential Expression Analysis - Chapter 4 (Exploration of Differential Expression Results) - notes  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 1 (What is Survival Analysis?) - notes  
  
### Expansions week of 22-APR-2019  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 2 (Estimation of Survival Curves) - notes  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 3 (Weibull Model) - notes  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 4 (Cox Model) - notes  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 1 (Building Response Models for Product Sales) - notes  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 2 (Extended Sales Response Modeling) - notes  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 3 (Response Models for Individual Demand) - notes  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 4 (Extended Demand Modeling) - notes  
  
### Expansions week of 29-APR-2019  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 1 (What is Survival Analysis?) - code  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 2 (Estimation of Survival Curves) - code  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 3 (Weibull Model) - code  
* DataCamp_Insights_v003_c captures Survival Analysis in R - Chapter 4 (Cox Model) - code  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 1 (Building Response Models for Product Sales) - code  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 2 (Extended Sales Response Modeling) - code  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 3 (Response Models for Individual Demand) - code  
  
### Expansions week of 06-MAY-2019  
* DataCamp_Insights_v003_c captures Building Reponse Models in R - Chapter 4 (Extended Demand Modeling) - code  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 1 (Review of data.table) - notes  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 2 (Getting Time Series Data into data.table) - notes  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 3 (Generating Lags, Differences, and Windowed Aggregations) - notes  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 4 (Case Study: Financial Data) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with plotly in R - Chapter 1 (Introduction to plotly) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with plotly in R - Chapter 2 (Styling and Customizing Graphics) - notes  
  
### Expansions week of 13-MAY-2019  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with plotly in R - Chapter 3 (Advanced Charts) - notes  
* DataCamp_Insights_v003_c captures Interactive Data Visualization with plotly in R - Chapter 4 (Case Study) - notes  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 1 (Introduction to Hyperparameters) - notes  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 2 (Hyperparameter Tuning with caret) - notes  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 3 (Hyperparameter Tuning with mlr) - notes  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 4 (Hyperparameter Tuning with h2o) - notes  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 1 (Review of data.table) - code  
  
### Expansions week of 20-MAY-2019  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 2 (Getting Time Series Data into data.table) - code  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 3 (Generating Lags, Differences, and Windowed Aggregations) - code  
* DataCamp_Insights_v003_c captures Time Series with data.table in R - Chapter 4 (Case Study: Financial Data) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 1 (Programming with purrr) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 2 (Functional Programming from Theory to Practice) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 3 (Better Code with purrr) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 4 (Case Study) - notes  
  
### Expansions week of 27-MAY-2019  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 1 (Introduction to Hyperparameters) - code  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 2 (Hyperparameter Tuning with caret) - code  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 3 (Hyperparameter Tuning with mlr) - code  
* DataCamp_Insights_v003_c captures Hyperparameter Tuning in R - Chapter 4 (Hyperparameter Tuning with h2o) - code  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 1 (Introduction to Longitudinal Data) - notes  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 2 (Modeling Continuous Longitudinal Outcomes) - notes  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 3 (Add Fixed Predictor Variables) - notes  
  
### Expansions week of 03-JUN-2019  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 4 (Modeling Longitudinal Dichotomous Outcomes) - notes  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 1 (Programming with purrr) - code  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 1 (Introduction to data.table) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 2 (Selecting and Computing on Columns) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 3 (Groupwise Operations) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 4 (Reference Semantics) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 5 (Importing and Exporting Data) - notes  
  
### Expansions week of 10-JUN-2019  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 2 (Functional Programming from Theory to Practice) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 3 (Better Code with purrr) - code  
* DataCamp_Insights_v003_c captures Intermediate Functional Programming with purrr - Chapter 4 (Case Study) - code  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 1 (Introduction and Classic Puzzles) - notes  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 2 (Games with Dice) - notes  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 3 (Inspired from the Web) - notes  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 4 (Poker) - notes  
  
### Expansions week of 17-JUN-2019  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 1 (Introduction to Longitudinal Data) - code  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 2 (Modeling Continuous Longitudinal Outcomes) - code  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 3 (Add Fixed Predictor Variables) - code  
* DataCamp_Insights_v003_c captures Longitudinal Analysis in R - Chapter 4 (Modeling Longitudinal Dichotomous Outcomes) - code  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 1 (Introduction to data.table) - code  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 2 (Selecting and Computing on Columns) - code  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 3 (Groupwise Operations) - code  
  
### Expansions week of 24-JUN-2019  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 4 (Reference Semantics) - code  
* DataCamp_Insights_v003_c captures Data Manipulation in R with data.table - Chapter 5 (Importing and Exporting Data) - code  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 1 (Introduction to Highcharter) - notes  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 2 (Highcharter for xts Data) - notes  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 3 (Highcharter for Wide tibble Data) - notes  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 4 (Highcharter for Tidy tibble Data) - notes  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 1 (Introduction) - notes  
  
### Expansions week of 01-JUL-2019  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 2 (Introduction to t-SNE) - notes  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 3 (Using t-SNE with Predictive Models) - notes  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 4 (Generalized Low-Rank Models) - notes   
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 1 (Introduction and Classic Puzzles) - code  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 2 (Games with Dice) - code  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 3 (Inspired from the Web) - code  
* DataCamp_Insights_v003_c captures Probability Puzzles in R - Chapter 4 (Poker) - code  
* DataCamp_Insights_v003_c captures Optimizing R Code with Rcpp - Chapter 1 (Introduction) - notes  
  
### Expansions week of 08-JUL-2019  
* DataCamp_Insights_v003_c captures Optimizing R Code with Rcpp - Chapter 2 (Functions and Control Flow) - notes  
* DataCamp_Insights_v003_c captures Optimizing R Code with Rcpp - Chapter 3 (Vector Classes) - notes  
* DataCamp_Insights_v003_c captures Optimizing R Code with Rcpp - Chapter 4 (Case Studies) - notes  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 1 (GLM) - notes  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 2 (Extending GLM) - notes  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 3 (Mixed Effects Models - Part I) - notes  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 4 (Mixed Effects Models - Part II) - notes  
  
### Expansions week of 15-JUL-2019  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 1 (Introduction to Highcharter) - code  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 2 (Highcharter for xts Data) - code  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 3 (Highcharter for Wide tibble Data) - code  
* DataCamp_Insights_v003_c captures Highcharter for Finance in R - Chapter 4 (Highcharter for Tidy tibble Data) - code  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 1 (Introduction) - code  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 2 (Introduction to t-SNE) - code  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 3 (Using t-SNE with Predictive Models) - code  
  
### Expansions week of 22-JUL-2019  
* DataCamp_Insights_v003_c captures Advanced Dimensionality Reduction in R - Chapter 4 (Generalized Low-Rank Models) - code   
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 1 (Introduction to the Workflow) - notes  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 2 (Word Clouds, Stop Words, Control Arguments) - notes  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Ch 3 (Named Entity Recognition as Unsupervised Classification) - notes  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 4 (Number of Topics) - notes  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 1 (GLM) - code  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 2 (Extending GLM) - code  
  
### Expansions week of 29-JUL-2019  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 3 (Mixed Effects Models - Part I) - code  
* DataCamp_Insights_v003_c captures Regression Modeling in R: Case Studies - Chapter 4 (Mixed Effects Models - Part II) - code  
* DataCamp_Insights_v003_c captures Intermediate Interactive Data Visualization with plotly in R - Chapter 1 (Introduction and Review of plotly) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Data Visualization with plotly in R - Chapter 2 (Animating Graphics) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Data Visualization with plotly in R - Chapter 3 (Linking Graphics) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Data Visualization with plotly in R - Chapter 4 (Case Study) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Defensive R Programming - Chapter 1 (Avoiding Conflict) - notes  
  
### Expansions week of 05-AUG-2019  
* DataCamp_Insights_v003_c captures Intermediate Interactive Defensive R Programming - Chapter 2 (Early Warning Systems) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Defensive R Programming - Chapter 3 (Preparing Defenses) - notes  
* DataCamp_Insights_v003_c captures Intermediate Interactive Defensive R Programming - Chapter 4 (Creating a Battle Plan) - notes  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 1 (Creating Features from Categorical Data) - notes  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 2 (Creating Features from Numeric Data) - notes  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 3 (Transforming Numerical Features) - notes  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 4 (Advanced Methods) - notes  
  
### Expansions week of 12-AUG-2019  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 1 (Introduction to the Workflow) - code  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 2 (Word Clouds, Stop Words, Control Arguments) - code  
* DataCamp_Insights_v003_c captures Topic Modeling in R - Chapter 3 (Named Entity Recognition as Unsupervised Classification) - code  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 1 (Wrangling Text) - notes  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 2 (Visualizing Text) - notes  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 3 (Sentiment Analysis) - notes  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 4 (Topic Modeling) - notes  
  
### Expansions week of 19-AUG-2019  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 1 (Prepare to Analyze Survey Data) - notes  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 2 (EFA and Survey Development) - notes  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 3 (CFA and Construct Validation) - notes  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 4 (Criterion Validity and Replication) - notes  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 1 (Creating Features from Categorical Data) - code  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 2 (Creating Features from Numeric Data) - code  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 3 (Transforming Numerical Features) - code  
  
### Expansions week of 26-AUG-2019  
* DataCamp_Insights_v003_c captures Feature Engineering in R - Chapter 4 (Advanced Methods) - code  
* DataCamp_Insights_v003_c captures Data Science for Managers - Chapter 1 (Introduction to Data Science) - notes  
* DataCamp_Insights_v003_c captures Data Science for Managers - Chapter 2 (Data Sources and Risks) - notes  
* DataCamp_Insights_v003_c captures Data Science for Managers - Chapter 3 (Analysis and Visualization) - notes  
* DataCamp_Insights_v003_c captures Data Science for Managers - Chapter 4 (Prediction) - notes  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 1 (Getting Started with R) - notes  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 2 (Data Wrangling) - notes  
  
### Expansions week of 02-SEP-2019  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 3 (Data Exploration) - notes  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 4 (Models and Presentation) - notes  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 1 (The Basics) - notes  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 2 (Vectors and Matrices) - notes  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 3 (Data Frames) - notes  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 4 (Factors) - notes  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 5 (Lists) - notes  
  
### Expansions week of 09-SEP-2019  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 1 (Dates) - notes  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 2 (If Statements and Operators) - notes  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 3 (Loops) - notes  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 4 (Functions) - notes  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 5 (Apply) - notes  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 1 (Introduction and Downloading Data) - notes  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 2 (Extracting and Transforming Data) - notes  
  
### Expansions week of 16-SEP-2019  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 3 (Data from Multiple Sources) - notes  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 4 (Aligning Data with Different Periodicities) - notes  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 5 (Importing Text Data; Adjusting for Corporate Actions) - notes  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 1 (Wrangling Text) - code  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 2 (Visualizing Text) - code  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 3 (Sentiment Analysis) - code  
* DataCamp_Insights_v003_c captures Introduction to Text Analysis in R - Chapter 4 (Topic Modeling) - code  
  
### Expansions week of 23-SEP-2019  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 1 (Preparing to Analyze Survey Data) - code  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 2 (EFA and Survey Development) - code  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Chapter 3 (CFA and Construct Validation) - code  
* DataCamp_Insights_v003_c_extend captures Survey and Measure Development in R - Ch 4 (Criterion Validity and Replication) - code  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 1 (Getting Started with R) - code  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 2 (Data Wrangling) - code  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 3 (Data Exploration) - code  
  
### Expansions week of 30-SEP-2019  
* DataCamp_Insights_v003_c captures R for SAS Users - Chapter 4 (Models and Presentation) - code  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 1 (The Basics) - code  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 2 (Vectors and Matrices) - code  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 3 (Data Frames) - code  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 4 (Factors) - code  
* DataCamp_Insights_v003_c captures Introduction to R for Finance - Chapter 5 (Lists) - code  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 1 (Building Blocks) - notes  
  
### Expansions week of 07-OCT-2019  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 2 (Analyzing Performance) - notes  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 3 (Performance Drivers) - notes  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 4 (Optimizing the Portfolio) - notes  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 1 (Building Blocks) - code  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 2 (Analyzing Performance) - code  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 3 (Performance Drivers) - code  
* DataCamp_Insights_v003_c captures Introduction to Portfolio Analysis in R - Chapter 4 (Optimizing the Portfolio) - code  
  
### Expansions week of 14-OCT-2019  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 1 (Introduction to Portfolio Theory) - notes  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 2 (Portfolio Optimization Workflow) - notes  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 3 (Objective Functions and Moment Estimation) - notes  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 4 (Application) - notes  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 1 (Introduction to Bond Valuation) - notes  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 2 (Yield to Maturity) - notes  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 3 (Duration and Convexity) - notes  
  
### Expansions week of 21-OCT-2019  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 4 (Comprehensive Example) - notes  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 1 (Introduction and Downloading Data) - code  
* DataCamp_Insights_v003_c captures Importing and Managing Financial Data R - Chapter 2 (Extracting and Transforming Data) - code  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 1 (Dates) - code  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 2 (If Statements and Operators) - code  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 3 (Loops) - code  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 4 (Functions) - code  
  
### Expansions week of 28-OCT-2019  
* DataCamp_Insights_v003_c captures Intermediate R for Finance - Chapter 5 (Apply) - code  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 1 (Present Value Approaches) - notes  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 2 (Perpetuity Growth Rate, Analyzing Projections, Dividend Discount Model) - notes  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 3 (Discount Rate and Cost of Capital) - notes  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 4 (Relative Valuation) - notes  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 5 (Comprehensive Valuation) - notes  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 1 (Introduction and Data Pre-Processing) - notes  
  
### Expansions week of 04-NOV-2019  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 2 (Logistic Regression) - notes  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 3 (Decision Trees) - notes  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 4 (Evaluating Credit Risk Models) - notes  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 1 (Trading Basics) - notes  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 2 (Boilerplate quantsrat Strategies) - notes  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 3 (Indicators) - notes  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 4 (Signals) - notes  
  
### Expansions week of 11-NOV-2019  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 5 (Rules) - notes  
* DataCamp_Insights_v003_c captures Financial Trading in R - Chapter 6 (Analyzing Results) - notes  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Chapter 1 (Exploring Market Risk-Factor Data) - notes  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Ch 2 (Real World Returns are Riskier than Normal) - notes  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Chapter 3 (Real World Returns are Volatile and Correlated) - notes  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Chapter 4 (Estimating Portfolio Value at Risk - VaR) - notes  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 1 (Valuation of Cash flows) - notes  
  
### Expansions week of 18-NOV-2019  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 2 (Life Tables) - notes  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 3 (Life Annuities) - notes  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 4 (Life Insurances) - notes  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 1 (Introduction to Portfolio Theory) - code  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 2 (Portfolio Optimization Workflow) - code  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Ch 3 (Objective Functions and Moment Estimation) - code  
* DataCamp_Insights_v003_c captures Intermediate Portfolio Analysis in R - Chapter 4 (Application) - code  
  
### Expansions week of 25-NOV-2019  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 1 (Introduction to Bond Valuation) - code  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 2 (Yield to Maturity) - code  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 3 (Duration and Convexity) - code  
* DataCamp_Insights_v003_c captures Bond Valuation and Analysis in R - Chapter 4 (Comprehensive Example) - code  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 1 (Present Value Approaches) - code  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 2 (Perpetuity Growth Rate, Analyzing Projections, Dividend Discount Model) - code  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 3 (Discount Rate and Cost of Capital) - code  
  
### Expansions week of 02-DEC-2019  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 4 (Relative Valuation) - code  
* DataCamp_Insights_v003_c captures Equity Valuation in R - Chapter 5 (Comprehensive Valuation) - code  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 1 (Transforming Data with dplyr) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 2 (Aggregating Data) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 3 (Selecting and Transforming Data) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 4 (Case Study) - notes  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 1 (How to Write a Function) - notes  
  
### Expansions week of 09-DEC-2019  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 2 (Arguments) - notes  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 3 (Return Values and Scope) - notes  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 4 (Case Study on Grain Yields) - notes  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 1 (Introduction and Data Pre-Processing) - code  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 2 (Logistic Regression) - code  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 3 (Decision Trees) - code  
* DataCamp_Insights_v003_c captures Credit Risk Modeling in R - Chapter 4 (Evaluating Credit Risk Models) - code  
  
### Expansions week of 16-DEC-2019  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 1 (Introduction) - notes  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 2 (Aesthetics) - notes  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 3 (Geometries) - notes  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 4 (Themes) - notes  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Chapter 1 (Exploring Market Risk-Factor Data) - code  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Ch 2 (Real World Returns are Riskier than Normal) - code  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Ch 3 (Real World Returns are Volatile and Correlated) - code  
  
### Expansions week of 23-DEC-2019  
* DataCamp_Insights_v003_c captures Quantitative Risk Management in R - Chapter 4 (Estimating Portfolio Value at Risk - VaR) - code  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 1 (Data Pre-Processing and Visualization) - notes  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 2 (Supervised Learning) - notes  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 3 (Unsupervised Learning) - notes  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 4 (Model Evaluaion) - notes  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 1 (Valuation of Cash flows) - code  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 2 (Life Tables) - code  
  
### Expansions week of 30-DEC-2019  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 3 (Life Annuities) - code  
* DataCamp_Insights_v003_c captures Valuation of Insurance products in R - Chapter 4 (Life Insurances) - code  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 1 (True Fundamentals) - notes  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 2 (Representations of Text) - notes  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 3 (Applications: Classification and Topic Modeling) - notes  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 4 (Advanced Techniques) - notes  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 1 (Transforming Data with dplyr) - code  
  
### Expansions week of 06-JAN-2020  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 2 (Aggregating Data) - code  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 3 (Selecting and Transforming Data) - code  
* DataCamp_Insights_v003_c captures Data Manipulation with dplyr in R - Chapter 4 (Case Study) - code  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 1 (Joining Tables) - notes  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 2 (Left and Right Joins) - notes  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 3 (Full, Semi, and Anti Joins) - notes  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 4 (Case Study: Stack Overflow) - notes  
  
### Expansions week of 13-JAN-2020  
* DataCamp_Insights_v003_c captures Introduction to TensorFlow in R - Chapter 1 (Introducing TensorFlow in R) - notes  
* DataCamp_Insights_v003_c captures Introduction to TensorFlow in R - Chapter 2 (Linear Regression Using Two TensorFlow API) - notes  
* DataCamp_Insights_v003_c captures Introduction to TensorFlow in R - Chapter 3 (Deep Learning in TensorFlow: Creating a Deep Neural Network) - notes  
* DataCamp_Insights_v003_c captures Introduction to TensorFlow in R - Chapter 4 (Deep Learning in TensorFlow: Increasing Model Accuracy) - notes  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 1 (How to Write a Function) - code  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 2 (Arguments) - code  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 3 (Return Values and Score) - code  
  
### Expansions week of 20-JAN-2020  
* DataCamp_Insights_v003_c captures Introduction to Function Writing in R - Chapter 4 (Case Study on Grain Yields) - code  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 1 (Introduction to Market Basket Analysis) - notes  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Ch 2 (Metrics and Techniques in Market Basket Analysis) - notes  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 3 (Visualization in Market Basket Analysis) - notes  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 4 (Case Study: Market Basket with Movies) - notes  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 1 (Introduction) - code  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 2 (Aesthetics) - code  
  
### Expansions week of 27-JAN-2020  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 3 (Geometries) - code  
* DataCamp_Insights_v003_c captures Introduction to Data Visualization in R - Chapter 4 (Themes) - code  
* DataCamp_Insights_v003_c captures Analyzing Social Media Data in R - Chapter 1 (Understanding Twitter Data) - notes  
* DataCamp_Insights_v003_c captures Analyzing Social Media Data in R - Chapter 2 (Analyzing Twitter Data) - notes  
* DataCamp_Insights_v003_c captures Analyzing Social Media Data in R - Chapter 3 (Visualize Tweet Texts) - notes  
* DataCamp_Insights_v003_c captures Analyzing Social Media Data in R - Chapter 4 (Network Analysis and Mapping) - notes  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 1 (Data Pre-Processing and Visualization) - code  
  
### Expansions week of 03-FEB-2020  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 2 (Supervised Learning) - code  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 3 (Unsupervised Learning) - code  
* DataCamp_Insights_v003_c captures Preparing for Machine Learning Questions in R - Chapter 4 (Model Evaluation) - code  
* DataCamp_Insights_v003_c captures Building Web Applications with Shiny in R - Chapter 1 (Get Started with Shiny) - notes  
* DataCamp_Insights_v003_c captures Building Web Applications with Shiny in R - Chapter 2 (Inputs, Outputs, and Layouts) - notes  
* DataCamp_Insights_v003_c captures Building Web Applications with Shiny in R - Chapter 3 (Reactive Programming) - notes  
* DataCamp_Insights_v003_c captures Building Web Applications with Shiny in R - Chapter 4 (Build Shiny Apps) - notes  
  
### Expansions week of 10-FEB-2020  
* DataCamp_Insights_v003_c captures Intermediate Data Visualization with ggplot2 - Chapter 1 (Statistics) - notes  
* DataCamp_Insights_v003_c captures Intermediate Data Visualization with ggplot2 - Chapter 2 (Coordinates) - notes  
* DataCamp_Insights_v003_c captures Intermediate Data Visualization with ggplot2 - Chapter 3 (Facets) - notes  
* DataCamp_Insights_v003_c captures Intermediate Data Visualization with ggplot2 - Chapter 4 (Best Practices) - notes  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 1 (True Fundamentals) - code  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 2 (Representations of Text) - code  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 3 (Applications: Classification and Topic Modeling) - code  
  
### Expansions week of 17-FEB-2020  
* DataCamp_Insights_v003_c captures Introduction to Natural Language Processing in R - Chapter 4 (Advanced Techniques) - code  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 1 (Probability Distributions) - notes  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 2 (Exploratory Data Analysis) - notes  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 3 (Statistical Tests) - notes  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 4 (Regression Models) - notes  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 1 (Joining Tables) - code  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 2 (Left and Right Joins) - code  
  
### Expansions week of 24-FEB-2020  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 3 (Full, Semi, and Anti Joins) - code  
* DataCamp_Insights_v003_c captures Joining Data with dplyr in R - Chapter 4 (Case Study: Stack Overflow) - code  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 1 (Regular Epressions: Writing Custom Patterns) - notes  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 2 (Creating Strings with Data) - notes  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 3 (Extracting Structured Data from Text) - notes  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 4 (Similarities Between Strings) - notes  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 1 (Introduction to Market Basket Analysis) - code  
  
### Expansions week of 02-MAR-2020  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Ch 2 (Metrics and Techniques in Market Basket Analysis) - code  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 3 (Visualization in Market Basket Analysis) - code  
* DataCamp_Insights_v003_c captures Market Basket Analysis in R - Chapter 4 (Case Study: Market Basket with Movies) - code  
* DataCamp_Insights_v003_c truncated to everything through Valuation of Insurance Products in R, and then archived  
* DataCamp_Insights_v003_d created as a split ffrom v003_c; starts with Data Manipulation with dplyr in R  
* DataCamp_Insights_v003_d captures Intermediate Data Visualization with ggplot2 - Chapter 1 (Statistics) - code  
* DataCamp_Insights_v003_d captures Intermediate Data Visualization with ggplot2 - Chapter 2 (Coordinates) - code  
* DataCamp_Insights_v003_d captures Intermediate Data Visualization with ggplot2 - Chapter 3 (Facets) - code  
  
### Expansions week of 09-MAR-2020  
* DataCamp_Insights_v003_d captures Intermediate Data Visualization with ggplot2 - Chapter 4 (Best Practices) - code  
* AdditionalCoding_202003_v001 created for some mapping and plotting examples  
* AdditionalCoding_202003_v001 contains base state and county maps from usmap::plot_usmap(), CRS conversions from usmap::usmap_transform(), and data from the included usmap data sets  
* AdditionalCoding_202003_v001 contains filtering and coloring by US census region  
* AdditionalCoding_202003_v001 contains default and custom labelling by geography  
* AdditionalCoding_202003_v001 contains population centers as points and text  
* AdditionalCoding_202003_v001 contains custom coloring for geographies  
  
### Expansions week of 16-MAR-2020  
* AdditionalCoding_202003_v001 contains custom labelling for geographies  
* AdditionalCoding_202003_v001 contains plotting for weather data (temperature and dewpoint)  
* AdditionalCoding_202003_v001 contains examples for combining xts and ggplot2  
* AdditionalCoding_202003_v001 contains plotting for weather data (humidity)  
* AdditionalCoding_202003_v001 contains plotting for weather data (wind)  
* AdditionalCoding_202003_v001 contains archived granular weather data (METAR)  
* AdditionalCoding_202003_v001 contains extraction and parsing of METAR data  
  
### Expansions week of 23-MAR-2020  
* AdditionalCoding_202003_v001 contains relationships between METAR variables  
* AdditionalCoding_202003_v001 contains extracting cloud data from METAR  
* AdditionalCoding_202003_v001 contains plotting by factor variables  
* AdditionalCoding_202003_v001 contains functions for METAR read-in and initial wind data processing  
* AdditionalCoding_202003_v001 contains functions for extracting key information from METAR  
* AdditionalCoding_202003_v001 contains functions for analyzing relationships between METAR variables  
* AdditionalCoding_202003_v001 contains functions for extracting cloud data from METAR  
  
### Expansions week of 30-MAR-2020  
* AdditionalCoding_202003_v001 contains functions for plotting by factor variables  
* AdditionalCoding_202003_v001 contains integrated functions for running METAR analyses  
* AdditionalCoding_202003_v001 contains integrated functions run for a different station  
* AdditionalCoding_202003_v001 contains functions for METAR data download  
* AdditionalCoding_202003_v001 contains more generic functions for METAR data download  
* AdditionalCoding_202003_v001 contains functions for comparative wind directions by location  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 1 (Common Data Problems) - notes  
  
### Expansions week of 06-APR-2020  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 2 (Categorical and Text Data) - notes  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 3 (Advanced Data Problems) - notes  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 4 (Record Linkage) - notes  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 1 (Problem of Missing Data) - notes  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 2 (Donor Based Imputation) - notes  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 3 (Model Based Imputation) - notes  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 4 (Uncertainty From Imputation) - notes  
  
### Expansions week of 13-APR-2020  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 1 (Probability Distributions) - code  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 2 (Exploratory Data Analysis) - code  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 3 (Statistical Tests) - code  
* DataCamp_Insights_v003_c captures Statistics Interview Questions in R - Chapter 4 (Regression Models) - code  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 1 (Regular Epressions: Writing Custom Patterns) - code  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 2 (Creating Strings with Data) - code  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 3 (Extracting Structured Data from Text) - code  
  
### Expansions week of 20-APR-2020  
* DataCamp_Insights_v003_c captures Intermediate Regular Epressions in R - Chapter 4 (Similarities Between Strings) - code  
* AdditionalCoding_202003_v001 contains extraction capability for rain data  
* AdditionalCoding_202003_v001 contains functions for extraction capability for rain data  
* AdditionalCoding_202003_v001 combines functions and extends to other locales and precipitation types  
* AdditionalCoding_202003_v001 checks precipitation intervals for consistency  
* AdditionalCoding_202003_v001 detects all precipitation types in specified METAR data  
* AdditionalCoding_202003_v001 extracts precipitation amounts from specified METAR data  
  
### Expansions week of 27-APR-2020  
* AdditionalCoding_202003_v001 checks consistency of precipitation amounts from specified METAR data  
* AdditionalCoding_202003_v001 checks for gaps and reported sensor anomalies in specified METAR data  
* AdditionalCoding_202003_v001 checks other time periods and locales  
* AdditionalCoding_202003_v001 automtates interval checks to suggest precipitation begin and end times  
* AdditionalCoding_202003_v001 includes functions to automtate suggestions for precipitation begin and end times  
* AdditionalCoding_202003_v001 extends precipitation consistency checks to other locales  
* AdditionalCoding_202003_v001 runs consistency checks for precipitation amounts  
  
### Expansions week of 04-MAY-2020  
* AdditionalCoding_202003_v001 runs comparisons against an external source  
* AdditionalCoding_202003_v001 investigates wind by season and locale  
* AdditionalCoding_202003_v001 predicts locale by wind and month  
* AdditionalCoding_202003_v001 expands on predictions for locale by wind and month  
* AdditionalCoding_202003_v001 predicts locale by wind, temperature, dewpoint, and month  
* AdditionalCoding_202003_v001 includes a function for predictions by locale  
* AdditionalCoding_202003_v001 explores relationships between prediction accuracy and variables  
  
### Expansions week of 11-MAY-2020  
* AdditionalCoding_202003_v001 predicts between two similar locales using wind, temperature, dewpoint, and month  
* AdditionalCoding_202003_v001 extends predictions to years not included in modeling  
* AdditionalCoding_202003_v001 predicts using multiple locales, some from similar climates  
* AdditionalCoding_202003_v001 includes additional diagnostics of accuracy  
* AdditionalCoding_202003_v001 includes diagnostics by month and locale  
* AdditionalCoding_202003_v001 includes accuracy by metric and locale  
* AdditionalCoding_202003_v002 created  
* AdditionalCoding_202003_v002 includes extensions to accuracy by metric and locale  
  
### Expansions week of 18-MAY-2020  
* AdditionalCoding_202003_v002 explores archetype weather conditions  
* AdditionalCoding_202003_v002 includes functional form for exploring archetype weather conditions  
* AdditionalCoding_202003_v002 further explores the Wintry archetype  
* WeatherDownloads_202005_v001 created to isolate METAR downloads and initial processing  
* WeatherDownloads_202005_v001 contains code for METAR downloads and determination of hourly read times  
* WeatherDownloads_202005_v001 contains code for processing a downloaded METAR file  
* WeatherDownloads_202005_v001 contains updated METAR cloud processing code  
* WeatherDownloads_202005_v001 checks for consistency of recorded times  
  
### Expansions week of 25-MAY-2020  
* WeatherDownloads_202005_v001 integrates processing steps  
* WeatherDownloads_202005_v001 updates core functions and integration  
* WeatherDownloads_202005_v002 contains final versions of the download and initial processing functions  
* WeatherEDA_202005_v001 contains functions for running exploratory data analysis on downloaded weather files  
* WeatherDownloads_202005_v002 contains final versions of the download and initial processing functions (updated to correct for 1/16 SM Visibility and convert Altimeter to inches of mercury)  
* WeatherEDA_202005_v001 combines functions for running exploratory data analysis on downloaded weather files  
* WeatherEDA_202005_v001 directs text and graphical output to .log and .pdf files  
* WeatherEDA_202005_v001 compares counts by metrics across multiple locales  
  
### Expansions week of 01-JUN-2020  
* WeatherEDA_202005_v001 updates EDA functions for comparisons across multiple locales  
* WeatherEDA_202005_v001 compares numeric vs. numeric and numeric vs. factors for multiple locales  
* WeatherEDA_202005_v001 creates Q1-Q2-Q3 plot (modified boxplot) and runs initial cloud exploration  
* WeatherEDA_202005_v001 compares maximum obscuration and minimum ceiling height by locale    
* WeatherEDA_202005_v001 segments locales based on distributions of clouds by month  
* WeatherEDA_202005_v001 explores precipitation data in METAR  
* WeatherEDA_202005_v001 combines functions for extracting and exploring precipitation data in METAR  
  
### Expansions week of 08-JUN-2020  
* WeatherEDA_202005_v001 runs precipitation functions for rain across locales in METAR  
* WeatherEDA_202005_v001 explores fixes to the precipitation extraction functions  
* WeatherEDA_202005_v001 includes re-writes for the precipitation extraction functions  
* WeatherEDA_202005_v001 includes combines precipitation extraction functions  
* WeatherEDA_202005_v001 includes runs precipitation extraction functions for all locales  
* WeatherEDA_202005_v001 extracts daily summaries for high-low temperature and precipitation amount  
* WeatherEDA_202005_v001 directs precipitation processing logs and plots to files  
  
### Expansions week of 15-JUN-2020  
* WeatherEDA_202005_v002 created to hold final functions from _v001  
* WeatherEDA_202005_v002 extracts daily temperature and precipitation summaries and runs cross-locale comparisons  
* WeatherEDA_202005_v002 wraps facetted plots across multiple pages  
* WeatherEDA_202005_v002 runs EDA for clouds data and stores output files  
* WeatherModeling_202006_v001 created to run models on the processed METAR data  
* WeatherModeling_202006_v001 makes predictions based on temperature and dew point  
* WeatherModeling_202006_v001 makes predictions for all locales  
  
### Expansions week of 22-JUN-2020  
* WeatherModeling_202006_v001 makes predictions by locale type  
* WeatherModeling_202006_v001 makes predictions for four climate archetypes  
* WeatherModeling_202006_v001 explores prediction confidence  
* WeatherModeling_202006_v001 explores impact of incremental variable addition and number of trees  
* WeatherModeling_202006_v001 explores impact of incremental variable addition and number of trees  
* WeatherDownloadFunctions_v001.R created as source file to hold weather download functions  
* WeatherEDAFunctions_v001.R created as source file to hold weather EDA functions  
* WeatherIntegrate_202006_v001 created to download and process weather data from additional stations  
* WeatherIntegrate_202006_v001 converted to functional form  
* WeatherEDAFunctions_v002.R contains a more complete set of weather EDA functions  
* WeatherIntegrate_202006_v002 created to leverage the functions in WeatherEDAFunctions_v002.R  
  
### Expansions week of 29-JUN-2020  
* WeatherModelingFunctions_v001.R created as source file to hold weather modeling functions  
* WeatherModeling_202006_v002 created for conversion to functional form  
* WeatherModelingFunctions_v001.R holds updated weather modeling functions  
* WeatherModeling_202006_v002 explores archetype cities for weather modeling  
* WeatherModeling_202006_v002 extends archetype city exploration  
* WeatherModeling_202006_v002 explores predicting year for a city  
* WeatherModeling_202006_v002 explores the impact of Altimeter and SLP  
* WeatherModeling_202006_v002 continues arechetype city exploration  
* WeatherModeling_202006_v002 continues arechetype consolidation  
  
### Expansions week of 06-JUL-2020  
* WeatherModeling_202006_v002 explores warmer weather locales  
* DataCamp_Insights_v003_d captures Reporting with R Markdown - Chapter 1 (Getting Started with R Markdown) - notes  
* DataCamp_Insights_v003_d captures Reporting with R Markdown - Chapter 2 (Adding Analyses and Visualizations) - notes  
* DataCamp_Insights_v003_d captures Reporting with R Markdown - Chapter 3 (Improving Reports) - notes  
* DataCamp_Insights_v003_d captures Reporting with R Markdown - Chapter 4 (Customizing Reports) - notes  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 1 (Simple Linear Regression) - notes  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 2 (Predictions and Model Objects) - notes  
  
### Expansions week of 13-JUL-2020  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 3 (Assessing Model Fit) - notes  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 4 (Simple Logistic Regression) - notes  
* WeatherModeling_202006_v002 makes an initial exploration of random forest regression for temperature  
* WeatherModeling_202006_v002 converts random forest regression to functional form  
* WeatherEDAFunctions_v002.R contains rfRegression() for running random forest regressions on weather data  
* WeatherModeling_202006_v002 creates random forest regression evaluation in functional form  
* WeatherEDAFunctions_v002.R contains functions for random forest regression evaluation  
* WeatherModeling_202006_v002 expands random forest regression evaluation  
* WeatherModeling_202006_v002 runs random forest regression with only categorical variables  
  
### Expansions week of 20-JUL-2020  
* WeatherModeling_202006_v002 runs random forest regression with mix of categorical and numerical variables  
* WeatherModeling_202006_v002 runs random forest regression separately by locale  
* WeatherModeling_202006_v002 evaluates random forest regression accuracy on two dimensions  
* WeatherModeling_202006_v002 evaluates evolution of RMSE using only categorical means  
* WeatherModeling_202006_v002 evaluates RMSE for random forest vs. categorical means  
* WeatherModeling_202006_v002 uses functional form to evaluate RMSE changes by model  
* WeatherModeling_202006_v002 evaluates RMSE volution by locale by explanatory variable  
  
### Expansions week of 27-JUL-2020  
* WeatherModeling_202006_v002 uses 2016 model to assess predictions on 2014-2019 data  
* WeatherModeling_202006_v002 creates model using 2014-2019 data  
* WeatherModeling_202006_v002 models using month as an explanatory variable rather separate models by month  
* WeatherModeling_202006_v002 models using locale as an explanatory variable rather separate models by locale  
* WeatherModeling_202006_v002 explores random forest performance using a dummy dataset  
* WeatherModeling_202006_v002 explores random forest performance using a dummy dataset  
* WeatherModeling_202006_v002 explores extreme gradient boosting (XGB)  
* WeatherModeling_202006_v002 runs XGB for temperature predictions  
  
### Expansions week of 03-AUG-2020  
* WeatherModeling_202006_v002 includes functions to run and evaluate XGB  
* WeatherModeling_202006_v002 explores test vs. train RMSE for XGB regression  
* WeatherModeling_202006_v002 adds CV capability for XGB training  
* WeatherModeling_202006_v002 adds XGB capability for binary classification  
* WeatherModeling_202006_v002 uses XGB to classify each locale as self vs all-others  
* WeatherModeling_202006_v002 uses XGB to classify locales one vs one  
* WeatherModeling_202006_v002 uses XGB for multi-class classification  
  
### Expansions week of 10-AUG-2020  
* WeatherModeling_202006_v002 uses XGB to train on 2015-2018 and predict on 2014 and 2019  
* WeatherModeling_202006_v002 creates initial attempt at integrated functions for XGB modeling  
* WeatherModeling_202006_v002 uses integrated XGB functons to model 10 locales with 2016 data  
* WeatherModeling_202006_v002 creates initial attempt at integrated functions for XGB model assessment  
* WeatherModeling_202006_v002 expands integrated functions for XGB model assessment  
* WeatherModeling_202006_v002 runs integrated XGB modeling and assessment functions  
* WeatherModeling_202006_v002 runs XGB classification for all 2016 locales  
  
### Expansions week of 17-AUG-2020  
* WeatherModeling_202006_v002 integrates one vs all XGB classification for 2016 locales  
* WeatherModeling_202006_v002 expands one vs all XGB classification for 2016 locales  
* WeatherModeling_202006_v002 integrates one vs one XGB classification for 2016 locales  
* WeatherModeling_202006_v002 integrates archetype XGB classification for 2016 locales  
* WeatherModeling_202006_v002 expands archetype XGB classification for 2016 locales  
* Coronavirus_Statistics_v001 explores data from COVID Tracking Project  
* Coronavirus_Statistics_v001 explores state-level segments for coronavirus  
  
### Expansions week of 24-AUG-2020  
* Coronavirus_Statistics_v001 creates functions for coronavirus exploration  
* Coronavirus_Statistics_v001 creates functions for state-level coronavirus segments  
* Coronavirus_Statistics_v001 integrates functions for state-level coronavirus segments  
* Coronavirus_Statistics_v001 adds kmeans as a segmentation option  
* Coronavirus_Statistics_v001 adds option to place multiple charts on one page  
* Coronavirus_Statistics_v001 explores hospitalization data  
* Coronavirus_Statistics_v001 analyzes hospitalization vs. time by segment  
  
### Expansions week of 31-AUG-2020  
* Coronavirus_Statistics_v001 includes functions for data download and initial checks  
* Coronavirus_Statistics_v001 includes functions for cross-metric comparisons by segment  
* Coronavirus_Statistics_v001 explores test data  
* Coronavirus_Statistics_v001 explores cumulative disease burden  
* Coronavirus_Statistics_v001 loads county-level data  
* Coronavirus_Statistics_v001 explores county-level data in New England and NY/NJ  
* Coronavirus_Statistics_v001 explores county-level data in southern hot-spots  
  
### Expansions week of 07-SEP-2020  
* Coronavirus_Statistics_v001 explores county-level disease evolution in southern hot-spots  
* Coronavirus_Statistics_v001 explores county-level disease burden by state cluster  
* Coronavirus_Statistics_v001 creates county-level segments  
* Coronavirus_Statistics_v001 updates assessClusters() to handle counties in all plots  
* Coronavirus_Statistics_v001 updates assessClusters() to be more modular  
* Coronavirus_Statistics_v001 explores various numbers of centers for kmeans  
* Coronavirus_Statistics_v001 explores disease evolution by county segment by state  
  
### Expansions week of 14-SEP-2020  
* Coronavirus_Statistics_v001 includes cumulative deaths by county segment by state  
* Coronavirus_Statistics_v001 reorders factors for more consistent colors and legends  
* Coronavirus_Statistics_v001 reorders factors prior to assessClusters()  
* Coronavirus_Statistics_v001 includes functional form for reading and converting data  
* Coronavirus_Statistics_v001 reads in more recent data  
* Coronavirus_Statistics_v001 explores relationships in trends for cases and deaths  
* Coronavirus_Statistics_v001 explores lag for cases and deaths in early pandemic  
  
### Expansions week of 21-SEP-2020  
* Coronavirus_Statistics_v001 converts lag exploration to functional form  
* Coronavirus_Statistics_v001 explores relationships between cases and deaths by county  
* Coronavirus_Statistics_v001 explores lags for early pandemic states  
* Coronavirus_Statistics_v001 explores lags for late pandemic states  
* Coronavirus_Statistics_v001 explores CDC 2015-2020 all-cause US death data  
* Coronavirus_Statistics_v001 explores age 65-74 cohort in CDC 2015-2020 all-cause US death data  
* Coronavirus_Statistics_v001 includes functional form for cohort exploration  
  
### Expansions week of 28-SEP-2020  
* Coronavirus_Statistics_v001 explores 2020 excess deaths by segment and nationally  
* Coronavirus_Statistics_v001 explores all-cause deaths vs. coronavirus deaths by segment  
* Coronavirus_Statistics_v001 explores all-cause deaths vs. coronavirus deaths by state  
* Coronavirus_Statistics_v001 explores all-cause deaths deaths by age cohort  
* Coronavirus_Statistics_v002 created to contain main components from _v001  
* Coronavirus_Statistics_v002 contains code for COVID Tracking Project data  
* Coronavirus_Statistics_v002 begins adding code for USA Facts data  
* Coronavirus_Statistics_v002 continues adding code for USA Facts data  
  
### Expansions week of 05-OCT-2020  
* Coronavirus_Statistics_v002 includes all code for USA Facts data  
* Coronavirus_Statistics_v002 begins adding code for CDC all-cause deaths data  
* Coronavirus_Statistics_v002 continues adding code for CDC all-cause deaths data  
* Coronavirus_Statistics_v002 includes all code for CDC all-cause deaths data  
* Coronavirus_Statistics_v002 fixes plot labels for CDC all-cause deaths data  
* Coronavirus_Statistics_Functions_v002.R created to hold functions for Coronavirus_Statistics_v002  
* Coronavirus_Statistics_v002 functions sourced from Coronavirus_Statistics_Functions_v002.R  
* Coronavirus_Statistics_v002 created state-level segments with new COVID Tracking Project data  
  
### Expansions week of 12-OCT-2020  
* Coronavirus_Statistics_v002 consolidates code for reading and processing USA Facts data  
* Coronavirus_Statistics_v002 consolidates code for downloading updated USA Facts data  
* Coronavirus_Statistics_v002 consolidates code for reading and processing CDC all-cause deaths data  
* Coronavirus_Statistics_v002 consolidates code for downloading updated CDC all-cause deaths data  
* Coronavirus_Statistics_Functions_v002.R holds updated functions for Coronavirus_Statistics_v002  
* Coronavirus_Statistics_v002 downloads new data and creates new segments  
* Coronavirus_Statistics_v002 downloads new data and applies against existing segments  
* Coronavirus_Statistics_v002 adds rules-based segmentation option  
  
### Expansions week of 19-OCT-2020  
* Coronavirus_Statistics_v002 explores other segmentation options  
* Coronavirus_Statistics_v002 further explores county-level segmentation  
* Coronavirus_Statistics_v002 explores county-level segmentation using cases  
* Coronavirus_Statistics_v002 further explores county-level segmentation using cases  
* Coronavirus_Statistics_v002 updates clustering functions for additional control options  
* Coronavirus_Statistics_v002 explores counties with heavy disease in early October  
* Coronavirus_Statistics_v002 includes most recent data  
  
### Expansions week of 26-OCT-2020  
* Coronavirus_Statistics_Functions_Shared_v003 contains functions shared across routines  
* Coronavirus_Statistics_Functions_CTP_v003 contains functions for state-level data from COVID Tracking Project  
* Coronavirus_Statistics_CTP_v003 created as a stand-alone for running state-level analysis of COVID Tracking Project data  
* Coronavirus_Statistics_Functions_USAF_v003 contains functions for county-level data from USA Facts  
* Coronavirus_Statistics_USAF_v003 created as a stand-alone for running county-level analysis of USA Facts data  
* Coronavirus_Statistics_Functions_CDC_v003 contains functions for all-cause deaths data from CDC  
* Coronavirus_Statistics_CDC_v003 created as a stand-alone for running all-cause death analysis using CDC data  
* Coronavirus_Statistics_State_v003 created to combine state-level data from multiple sources  
* Coronavirus_Statistics_State_v003 assesses deaths by state from multiple sources  
* Coronavirus_Statistics_State_v003 uses a secondary axis for burden methods with different scales  
* Coronavirus_Statistics_State_v003 adds capability to combine states  
  
### Expansions week of 02-NOV-2020  
* Coronavirus_Statistics_State_v003 assesses lag times between metrics  
* Coronavirus_Statistics_State_v003 assesses lag times and ratios over time between metrics  
* Coronavirus_Statistics_State_v003 allows for separate lags by state  
* Coronavirus_Statistics_State_v003 explores relationship between hospitalizations and deaths  
* Coronavirus_Statistics_State_v003 includes function for correlations by window and lag in vectors  
* Coronavirus_Statistics_State_v003 includes functional form for lag correlations  
* Coronavirus_Statistics_State_v003 includes functional form for lead correlations  
  
### Expansions week of 09-NOV-2020  
* Coronavirus_Statistics_DataUpdate_v003 created to download and integrate latest data  
* Coronavirus_Statistics_DataUpdate_v003 downloads latest USA Facts county-level data  
* Coronavirus_Statistics_DataUpdate_v003 downloads latest CDC all-cause deaths data  
* Coronavirus_Statistics_DataUpdate_v003 updates deaths per day comparison across data sources  
* Coronavirus_Statistics_DataUpdate_v003 updates integrated state-level database  
* Coronavirus_Statistics_DataUpdate_v003 updates state metrics on two axes  
* Coronavirus_Statistics_DataUpdate_v003 updates single lag time analysis  
  
### Expansions week of 16-NOV-2020  
* Coronavirus_Statistics_DataUpdate_v003 updates estimated CFR  
* Coronavirus_Statistics_DataUpdate_v003 updates lag and lead estimations  
* Coronavirus_Statistics_DataUpdate_v003 begins functional form for cross-metric comparisons  
* Coronavirus_Statistics_DataUpdate_v003 expands functional form for cross-metric comparisons  
* Coronavirus_Statistics_DataUpdate_v003 explores lags on other metrics  
* Coronavirus_Statistics_DataUpdate_v003 refreshed to most recent data  
* Coronavirus_Statistics_DataUpdate_v003 run for Plains states experiencing heavy current burden  
  
### Expansions week of 23-NOV-2020  
* Coronavirus_Statistics_DataUpdate_v003 adjusts for low-n and high-ratio outliers  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries by state cluster  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for NY/NJ/CT/MA  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for southern states  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for earlier impacted northern states  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for large cohort of later impacted states  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for outlier cohort of lower impacted states  
  
### Expansions week of 30-NOV-2020  
* Coronavirus_Statistics_DataUpdate_v003 updates summaries for select states  
* Coronavirus_Statistics_DataUpdate_v003 updates COVID Tracking Project data and creates new state-level segments  
* Coronavirus_Statistics_DataUpdate_v003 assesses movement in state segments  
* Coronavirus_Statistics_DataUpdate_v003 assesses burden by state segment overlap  
* Coronavirus_Statistics_DataUpdate_v003 updates USA Facts data and creates new county-level segments  
* Coronavirus_Statistics_DataUpdate_v003 assesses movement in county segments  
* Coronavirus_Statistics_DataUpdate_v003 updates CDC all-cause deaths data  
  
### Expansions week of 07-DEC-2020  
* Coronavirus_Statistics_DataUpdate_v003 explores restatements over time in CDC all-cause deaths data  
* Coronavirus_Statistics_DataUpdate_v003 restatement function returns a list if requested  
* Coronavirus_Statistics_DataUpdate_v003 restatement function run on different time periods  
* Coronavirus_Statistics_DataUpdate_v003 restatement function can accept processed file as input  
* Coronavirus_Statistics_DataUpdate_v003 explores restatement percentage by week in early-September data  
* Coronavirus_Statistics_DataUpdate_v003 converts restatement percentage by week to functional form  
* Coronavirus_Statistics_DataUpdate_v003 explores restatement percentage by week in late-September data  
  
### Expansions week of 14-DEC-2020  
* Coronavirus_Statistics_DataUpdate_v003 updates CDC all-cause deaths data  
* Coronavirus_Statistics_DataUpdate_v003 updates COVID Tracking Project data and uses existing state-level segments  
* Coronavirus_Statistics_DataUpdate_v003 updates USA Facts data and uses existing county-level segments  
* Coronavirus_Statistics_DataUpdate_v003 compares state-level totals in USA Facts and COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 compares IA, NY, VA totals in USA Facts and COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 explores disparity in reported NY deaths  
* Coronavirus_Statistics_DataUpdate_v003 compares state-level absolute value deltas in USA Facts and COVID Tracking Project  
  
### Expansions week of 21-DEC-2020  
* Coronavirus_Statistics_DataUpdate_v003 explores Virginia disconnects  
* Coronavirus_Statistics_DataUpdate_v003 explores county name mismatches for deaths in USA Facts  
* Coronavirus_Statistics_DataUpdate_v003 explores county name mismatches for cases in USA Facts  
* Coronavirus_Statistics_DataUpdate_v003 updates readUSAFacts() to address county name mismatches  
* Coronavirus_Statistics_DataUpdate_v003 updates COVID Tracking Project data and uses existing state-level segments  
* Coronavirus_Statistics_DataUpdate_v003 updates USA Facts data and uses existing county-level segments  
* Coronavirus_Statistics_DataUpdate_v003 updates CDC all-cause deaths summary  
  
### Expansions week of 28-DEC-2020  
* Coronavirus_Statistics_DataUpdate_v003 explores alignment of raw and processed USA Facts metrics by state  
* Coronavirus_Statistics_DataUpdate_v003 explores alignment of metrics by state in USA Facts and COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 continues exploring alignment of metrics by state in USA Facts and COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 explores subset of states in USA Facts and COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 explores census divisions as segments with COVID Tracking Project  
* Coronavirus_Statistics_DataUpdate_v003 updates COVID Tracking Project data and uses existing state-level segments  
* Coronavirus_Statistics_DataUpdate_v003 updates USA Facts data and uses existing county-level segments  
  
### Expansions week of 04-JAN-2021  
* Coronavirus_Statistics_DataUpdate_v003 explores anomalous declines in USA Facts metrics  
* Coronavirus_Statistics_DataUpdate_v003 updates USA Facts data and uses existing county-level segments  
* Coronavirus_Statistics_DataUpdate_v003 updates CDC all-cause deaths summary  
* Coronavirus_Statistics_State_v003 integrates latest data  
* Coronavirus_Statistics_State_v003 runs latest data for Northeast  
* Coronavirus_Statistics_State_v003 runs createAndAlignCurves() for Northeast  
* Coronavirus_Statistics_State_v003 runs createAndAlignCurves() for select Great Lakes states  
  
### Expansions week of 11-JAN-2021  
* Coronavirus_Statistics_State_v003 runs createAndAlignCurves() for select Upper Midwest states  
* Coronavirus_Statistics_State_v003 runs createAndAlignCurves() for select southern states  
* Coronavirus_Statistics_State_v003 estimates CFR for select northeast states  
* Coronavirus_Statistics_State_v003 estimates CFR for select midwest states  
* Coronavirus_Statistics_State_v003 estimates CFR for select north central states  
* Coronavirus_Statistics_State_v003 estimates CFR for select southern states  
* Coronavirus_Statistics_State_v003 estimates hospital-death lag for select northeast states  
  
### Expansions week of 18-JAN-2021  
* Coronavirus_Statistics_State_v003 estimates hospital-death lag for select midwest states  
* Coronavirus_Statistics_State_v003 estimates hospital-death lag for select north central states  
* Coronavirus_Statistics_State_v003 estimates hospital-death lag for select southern states  
* Coronavirus_Statistics_CTP_v004 created to begin updating code for 2021 data  
* Coronavirus_Statistics_CTP_v004 updates downloading and initial reading code  
* Coronavirus_Statistics_CTP_v004 updates readCOVIDbyState() for cleaner log output  
* Coronavirus_Statistics_CTP_v004 updates clusterStates() for yyyy-mm  
  
### Expansions week of 25-JAN-2021  
* Coronavirus_Statistics_CTP_v004 updates assessClusters()  
* Coronavirus_Statistics_CTP_v004 updates remaining functions  
* Coronavirus_Statistics_CTP_v004 run with latest data  
* Coronavirus_Statistics_CTP_v004 updates readRunCOVIDTrackingProject() to integrate all updated functions  
* Coronavirus_Statistics_CTP_v004 diagnostics run by census region  
* Coronavirus_Statistics_CTP_v004 includes consolidated metrics by census region  
* Coronavirus_Statistics_CTP_v004 includes cumulative metrics by census region  
  
### Expansions week of 01-FEB-2021  
* Coronavirus_Statistics_CTP_v004 integrates diagnostics and metrics as a stand-alone  
* Coronavirus_Statistics_CTP_v004 run with data through January 2021  
* Coronavirus_Statistics_CTP_v004 run by census region through January 2021  
* Coronavirus_Statistics_CTP_v004 run by census division through January 2021  
* Coronavirus_Statistics_CTP_v004 run by population density through January 2021  
* Coronavirus_Statistics_CTP_v004 highlights specific states in daily and cumulative plots  
* Coronavirus_Statistics_CTP_v004 run for large states and states with high disease burden  
  
### Expansions week of 08-FEB-2021  
* Coronavirus_Statistics_CTP_v004 begins curve alignment function  
* Coronavirus_Statistics_CTP_v004 adds best scalar and RMSE to curve alignment function  
* Coronavirus_Statistics_CTP_v004 updates plot labels  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for FL  
* Coronavirus_Statistics_CTP_v004 runs deaths for ND vs MI  
* Coronavirus_Statistics_CTP_v004 runs deaths for WI vs MI  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for WI  
  
### Expansions week of 15-FEB-2021  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for FL  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for OH  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for IA  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for IL  
* Coronavirus_Statistics_CTP_v004 runs total hospitalizations vs deaths for IL  
* Coronavirus_Statistics_CTP_v004 adds intercept yes/no option to curve-aligning process  
* Coronavirus_Statistics_CTP_v004 adds state aggregation capability for curve-aligning process  
  
### Expansions week of 22-FEB-2021  
* Coronavirus_Statistics_CTP_v004 runs total hospitalizations vs deaths for US  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for primary midwest cluster  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for primary southern cluster  
* Coronavirus_Statistics_CTP_v004 runs deaths for midwest vs southern clusters  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for second wave of primary northeastern cluster  
* Coronavirus_Statistics_CTP_v004 runs cases vs deaths for first wave of primary northeastern cluster  
* Coronavirus_Statistics_CTP_v004 runs hospitalization vs deaths for first wave of primary northeastern cluster  
  
### Expansions week of 01-MAR-2021  
* Coronavirus_Statistics_CTP_v004 runs hospitalization vs deaths for second wave of primary northeastern cluster  
* Coronavirus_Statistics_CTP_v004 data updated through 28-FEB-2021  
* Coronavirus_Statistics_CTP_v004 updates cases vs deaths for second wave of primary northeastern cluster  
* Coronavirus_Statistics_CTP_v004 updates cases vs deaths for current wave of US  
* Coronavirus_Statistics_CTP_v004 updates hospitalizations vs deaths for current wave of US  
* Coronavirus_Statistics_CTP_v004 updates cases vs hospitalizations for current wave of US  
* Coronavirus_Statistics_CTP_v004 updates cases vs deaths for primary midwestern cluster  
  
### Expansions week of 08-MAR-2021  
* Coronavirus_Statistics_CTP_v004 investigates impact of OH/IN death spikes in primary midwestern cluster  
* Coronavirus_Statistics_CTP_v004 explores states with spikes in deaths data  
* Coronavirus_Statistics_CTP_v004 updates total hospitalization vs deaths for primary midwestern cluster excluding OH/IN  
* Coronavirus_Statistics_CTP_v004 updates cases vs total hospitalized for primary midwestern cluster excluding OH/IN  
* Coronavirus_Statistics_CTP_v004 investigates alignment of estimated and actual deaths  
* Coronavirus_Statistics_CTP_v004 plots consolidated cluster-level metrics  
* Coronavirus_Statistics_CTP_v004 plots RMSE and R-squared by lag/lead and cluster  
  
### Expansions week of 15-MAR-2021  
* Coronavirus_Statistics_CTP_v004 plots best fit deaths~cases parameters by cluster  
* Coronavirus_Statistics_CTP_v004 plots best fit deaths~cases alignment by cluster  
* Coronavirus_Statistics_CTP_v004 uses more efficient call for plotting list of ggplot objects  
* Coronavirus_Statistics_CTP_v004 adjusts legend locations prior to grid.arrange  
* Coronavirus_Statistics_CTP_v004 controls figure size with fig.height and fig.width  
* Coronavirus_Statistics_CTP_v004 adjusts plot titles with lapply  
* Coronavirus_Statistics_CTP_v004 uses facet_wrap with ggplot data from inside the lists  
  
### Expansions week of 22-MAR-2021  
* Coronavirus_Statistics_CTP_v004 adds key statistics to the facetted plots  
* Coronavirus_Statistics_CTP_v004 plots consolidated cluster-level metrics for lagged total hospitalizations ~ cases  
* Coronavirus_Statistics_CTP_v004 plots best fit parameters for lagged total hospitalizations ~ cases  
* Coronavirus_Statistics_CTP_v004 plots best fit hospitalized~cases alignment by cluster  
* Coronavirus_Statistics_CTP_v004 uses facet_wrap with ggplot data from inside the lists  
* Coronavirus_Statistics_CTP_v004 plots consolidated cluster-level metrics for lagged deaths ~ total hospitalizations  
* Coronavirus_Statistics_CTP_v004 plots best fit parameters for lagged deaths ~ total hospitalizations  
  
### Expansions week of 29-MAR-2021  
* Coronavirus_Statistics_CTP_v004 plots best fit deaths-hospitalized alignment by cluster  
* Coronavirus_Statistics_CTP_v004 uses facet_wrap with ggplot data from inside the lists  
* Coronavirus_Statistics_CTP_v004 converts first component of curve alignment to functional form  
* Coronavirus_Statistics_CTP_v004 converts remaining components of curve alignment to functional form  
* Coronavirus_Statistics_CTP_v004 downloads final CTP data (through 07-MAR-21)  
* Coronavirus_Statistics_CTP_v004 chains curve alignment functions for one-step call  
* Coronavirus_Statistics_CTP_v004 runs chained function in reverse direction (cases ~ hosp)  
  
### Expansions week of 05-APR-2021  
* Coronavirus_Statistics_CTP_v004 compares forward and reverse curve alignments  
* Coronavirus_Statistics_CTP_v004 runs chained alignment process for deaths ~ hosp  
* Coronavirus_Statistics_CTP_v004 runs reverse chained alignment process for hosp ~ deaths  
* Coronavirus_Statistics_CTP_v004 runs reverse chained alignment process for cases ~ deaths  
* Coronavirus_Statistics_CTP_v004 uses best-fit models to project hospitalizations and deaths  
* Coronavirus_Statistics_CTP_v004 compares projected vs. actual  
* Coronavirus_Statistics_CTP_v004 downloads CDC case and death by state data  
  
### Expansions week of 12-APR-2021  
* Coronavirus_Statistics_CTP_v004 compares 'total' and 'new' fields for cases and deaths  
* Coronavirus_Statistics_CTP_v004 cleans and formats CDC case and death by state data  
* Coronavirus_Statistics_CTP_v004 compares CDC and CTP  
* Coronavirus_CDC_Daily_v001 created to use CDC daily data in place of CTP  
* Coronavirus_CDC_Daily_v001 cleans and pivots CDC daily data  
* Coronavirus_CDC_Daily_v001 combines NYC and NYS as NY  
* Coronavirus_CDC_Daily_v001 calculates cumulative totals as of 2021-03-07 (end date of CTP)  
  
### Expansions week of 19-APR-2021  
* Coronavirus_CDC_Daily_v001 compares CTP and CDC cumulative totals as of 2021-03-07 (end date of CTP)  
* Coronavirus_CDC_Daily_v001 compares shape of the curve in CDC and CTP  
* Coronavirus_CDC_Daily_v001 plots states with largest differences in shape of the curve  
* Coronavirus_CDC_Daily_v001 creates per capita CDC daily data  
* Coronavirus_CDC_Daily_v001 adapts clustering code for CDC daily data  
* Coronavirus_CDC_Daily_v001 adapts assessClusters() for CDC daily data  
* Coronavirus_CDC_Daily_v001 adapts plotConsolidatedMetrics() for CDC daily data  
  
### Expansions week of 26-APR-2021  
* Coronavirus_CDC_Daily_v001 plots cumulative and consolidated data  
* Coronavirus_CDC_Daily_v001 updates steps 1-4 of readRunCOVIDTrackingProject  
* Coronavirus_CDC_Daily_v001 updates readRunCOVIDTrackingProject to run on CDC daily data  
* Coronavirus_CDC_Daily_v001 ensures readRunCOVIDTrackingProject back-compatibility with CTP  
* Coronavirus_CDC_Daily_v001 downloads and reads CDC daily hospital data  
* Coronavirus_CDC_Daily_v001 integrates and reports using CDC daily hospital data  
* Coronavirus_CDC_Daily_v001 includes small function for data download, read, and initial QC  
  
### Expansions week of 03-MAY-2021  
* Coronavirus_CDC_Daily_v001 downloads latest deaths and cases data  
* Coronavirus_CDC_Daily_v001 adds function for plotting differences in raw and reference file  
* Coronavirus_CDC_Daily_v001 adds function for text summary of differences in raw and reference file  
* Coronavirus_CDC_Daily_v001 runs readQCRawFile() on previously downloaded cases and death data  
* Coronavirus_CDC_Daily_v001 runs readQCRawFile() on previously downloaded hospital data  
* Coronavirus_CDC_Daily_v001 runs readQCRawFile() to downloaded and read latest hospital data  
* Coronavirus_CDC_Daily_v001 updates keyAggMapper to be more modular  
  
### Expansions week of 10-MAY-2021  
* Coronavirus_CDC_Daily_v001 includes print to log capability  
* Coronavirus_CDC_Daily_v001 includes processRawFile()  
* Coronavirus_CDC_Daily_v001 merges data and creates per capita metrics  
* Coronavirus_CDC_Daily_v001 increases argument flexibility for createPerCapita()  
* Coronavirus_CDC_Daily_v001 updates steps 2-4 of readRunCDCDaily()  
* Coronavirus_CDC_Daily_v001 creates clusters using integrated data  
* Coronavirus_CDC_Daily_v001 includes functions to create unweighted aggregates  
  
### Expansions week of 17-MAY-2021  
* Coronavirus_CDC_Daily_v001 includes functions to create weighted means  
* Coronavirus_CDC_Daily_v001 includes additional aggregation capabilities  
* Coronavirus_CDC_Daily_v001 creates aggregation plots  
* Coronavirus_CDC_Daily_v001 creates state cluster dashboard page  
* Coronavirus_CDC_Daily_v001 parameters drive dashboard page  
* Coronavirus_CDC_Daily_v001 includes function clustersToFrame()  
* Coronavirus_CDC_Daily_v001 includes detailed summary plots  
  
### Expansions week of 24-MAY-2021  
* Coronavirus_CDC_Daily_v001 includes growth plots  
* Coronavirus_CDC_Daily_v001 further parameterizes plot creation  
* Coronavirus_CDC_Daily_v001 integrates all functions  
* Coronavirus_CDC_Daily_v001 concluded, preparation to split off functions and move to _v002  
* Generic_Added_Utility_Functions_202105_v001.R contains functions for data wrangling and analysis  
* Coronavirus_CDC_Daily_Functions_v001.R contains functions for working with CDC daily data  
* Coronavirus_CDC_Daily_Default_Mappings_v002.R contains mapping parameters for Coronavirus_CDC_Daily_v002  
* Coronavirus_CDC_Daily_v002 created to use functions and parameters in .R files  
* Coronavirus_Statistics_USAF_v004 created for updated processing of USA Facts data  
  
### Expansions week of 31-MAY-2021  
* Coronavirus_Statistics_USAF_v004 includes function for county-level clustering  
* Coronavirus_Statistics_USAF_v004 converts county-level clustering output to vector  
* Coronavirus_Statistics_USAF_v004 includes functions to read and QC raw USAF files  
* Coronavirus_Statistics_USAF_v004 function readRunUSAFacts() includes all elements except assessment  
* Coronavirus_Statistics_USAF_v004 includes functions to assess clusters  
* Coronavirus_Statistics_USAF_v004 function diagnoseClusters() is updated  
* Coronavirus_Statistics_USAF_v004 function readRunUSAFacts() is updated  
  
### Expansions week of 07-JUN-2021  
* Coronavirus_USAF_Functions_v001 contains functions for working with USAF data  
* Coronavirus_USAF_Default_Mappings_v001.R contains mapping parameters for working with USAF data  
* Coronavirus_Statistics_USAF_v005 created to use functions and parameters in .R files  
* Coronavirus_Statistics_USAF_v005 downloads and processes new data  
* Coronavirus_Statistics_USAF_v005 creates segments using new data  
* Coronavirus_Statistics_USAF_v005 updates plots to manage small counties  
* Coronavirus_Statistics_USAF_v005 explores hierarchical clustering for shape of curve  
* Coronavirus_Statistics_USAF_v005 plots differences in hierarchical clusters  
  
### Expansions week of 14-JUN-2021  
* Coronavirus_Statistics_USAF_v005 creates maps by shape of the curve  
* Coronavirus_Statistics_USAF_v005 creates maps by county for time to burden thresholds  
* Coronavirus_Statistics_USAF_v005 maps smaller counties to 'most similar' cluster  
* Coronavirus_Statistics_USAF_v005 plots total deaths per million vs shape clusters  
* Coronavirus_Statistics_USAF_v005 creates county clusters based on dpm7 by date  
* Coronavirus_Statistics_USAF_v005 assigns each smaller county to closest cluster  
* Coronavirus_Statistics_USAF_v005 further splits subset of county clusters  
  
### Expansions week of 21-JUN-2021  
* Coronavirus_Statistics_USAF_v005 integrates county clusters for populations of 100k+  
* Coronavirus_Statistics_USAF_v005 assigns clusters to all counties  
* Coronavirus_Statistics_USAF_v005 downloads latest data and assesses new clusters  
* Coronavirus_Statistics_CDC_v004 created for CDC all-cause excess death analysis  
* Coronavirus_Statistics_CDC_v004 downloads new data  
* Coronavirus_Statistics_CDC_v004 updates function readProcessCDC()  
* Coronavirus_Statistics_CDC_v004 updates function helperKeyStateClusterMetrics()  
  
### Expansions week of 28-JUN-2021  
* Coronavirus_Statistics_CDC_v004 updates function cdcBasicPlots()  
* Coronavirus_Statistics_CDC_v004 updates function cdcCohortAnalysis()  
* Coronavirus_Statistics_CDC_v004 updates function cdcAggregateSummary()  
* Coronavirus_Statistics_CDC_v004 updates function helperKeyStateExcessPlots()  
* Coronavirus_Statistics_CDC_v004 updates function helperKeyAgeExcessPlots()  
* Coronavirus_Statistics_CDC_v004 includes PDF option for cdcAggregateSummary()  
* Coronavirus_Statistics_CDC_v004 integrates functions in readRunCDCAllCause()  
  
### Expansions week of 05-JUL-2021  
* Coronavirus_Statistics_CDC_v004 updates default arguments in readRunCDCAllCause()  
* Coronavirus_Statistics_CDC_v004 includes PDF options for readRunCDCAllCause()  
* Coronavirus_CDC_Excess_Functions_v001.R contains functions and parameters for working with CDC all-cause deaths data   
* Coronavirus_Statistics_CDC_v005 created to use functions and parameters in .R files  
* Coronavirus_CDC_Daily_v002 downloads and processes latest data  
* Coronavirus_Statistics_CDC_v005 downloads and processes latest data  
* Coronavirus_Statistics_CDC_v005 updates readProcessCDC() to better handle supressed data  
  
### Expansions week of 12-JUL-2021  
* Coronavirus_Statistics_CDC_v005 includes plotQCReadProcessCDC() for control total checks  
* Coronavirus_CDC_Daily_v002 downloads vaccine data  
* Coronavirus_CDC_Daily_v002 reads and explores vaccine data  
* Coronavirus_CDC_Daily_v002 explores availability of vaccine by age data  
* Coronavirus_CDC_Daily_v002 adjusts for varying vaccine data availability by age cohort  
* Coronavirus_CDC_Daily_v002 uses readQCRawCDCDaily() to read a vaccine data file  
* Coronavirus_CDC_Daily_v002 uses full functionality of readQCRawCDCDaily() for vaccine data files  
  
### Expansions week of 19-JUL-2021  
* Coronavirus_CDC_Daily_v002 uses processRawFile() for vaccine data files  
* Coronavirus_CDC_Daily_v002 uses createPerCapita() for vaccine data files  
* Coronavirus_CDC_Daily_v002 updates createPerCapita() to keep variables without rolling 7 per-million calculations  
* Coronavirus_CDC_Daily_v002 creates daily metrics and age-group metrics  
* Coronavirus_CDC_Daily_v002 estimates total population and per-capita by state  
* Coronavirus_CDC_Daily_v002 estimates population by age bucket by state  
* Coronavirus_CDC_Daily_v002 estimates evolution of completely vaccinated proportion by age bucket by state  
  
### Expansions week of 26-JUL-2021  
* Coronavirus_CDC_Daily_v002 investigates implied negative spikes in vaccination  
* Coronavirus_CDC_Daily_v002 includes updateByDay() for negative spikes in vaccination  
* Coronavirus_CDC_Daily_v002 continues exploring age-bucket vaccination splits  
* Coronavirus_CDC_Daily_v002 adapts readRunCDCDaily() to read and process vaccines data  
* Coronavirus_CDC_Daily_v002 plots hospitalization and vaccination by state  
* Coronavirus_CDC_Daily_v002 adapts diagnoseClusters() for vaccination by state  
* Coronavirus_CDC_Daily_v002 adapts diagnoseClusters() for additional weighted metrics  
  
### Expansions week of 02-AUG-2021  
* Coronavirus_CDC_Daily_v002 adapts readRunCDCDaily() to integrate cases, deaths, hospitalizations, and vaccines data  
* Coronavirus_CDC_Daily_Functions_v001.R contains updated functions for working with CDC daily data, including vaccines  
* Generic_Added_Utility_Functions_202105_v001.R contains updated functions for data wrangling and analysis  
* Coronavirus_CDC_Daily_Default_Mappings_v002.R contains updated mapping parameters for Coronavirus_CDC_Daily_v003  
* Coronavirus_CDC_Daily_v003 created to run updated functions and mappings that include vaccines data  
* Coronavirus_CDC_Daily_v003 run with latest data  
* Coronavirus_CDC_Daily_v003 explores latest raw hospitalization data  
* Coronavirus_CDC_Daily_v003 explores hospitalization by age  
* Coronavirus_CDC_Daily_v003 explores alignment of cases, hospitalizations, and deaths for a single state  
  
### Expansions week of 09-AUG-2021  
* Coronavirus_CDC_Daily_v003 includes functional form for curve alignment  
* Coronavirus_CDC_Daily_v003 explores correlations by lag for cases and deaths  
* Coronavirus_CDC_Daily_v003 includes functional form for correlations by lag  
* Coronavirus_CDC_Daily_v003 includes functional form for CFR estimates  
* Coronavirus_CDC_Daily_v003 includes single page summary for CFR estimates  
* Coronavirus_Statistics_USAF_v005 downloads latest data and assesses existing clusters  
* Coronavirus_Statistics_USAF_v005 explores records with negative cases  
  
### Expansions week of 16-AUG-2021  
* Coronavirus_Statistics_USAF_v005 explores smoothing for nearby negative and positive spikes  
* Coronavirus_Statistics_USAF_v005 runs smoothing algorithm by county for cases  
* Coronavirus_Statistics_USAF_v005 explores reporting rate by epiweek and state  
* Coronavirus_Statistics_USAF_v005 explores drops and spikes in reporting rate by epiweek and state  
* Coronavirus_Statistics_USAF_v005 compares CDC and USAF state-level totas  
* Coronavirus_CDC_Daily_v003 explores vaccination by age cohort and state  
* Coronavirus_CDC_Daily_v003 explores evolution of vaccination by age cohort and state  
  
### Expansions week of 23-AUG-2021  
* Coronavirus_CDC_Daily_v003 explores evolution of cumulative cases and deaths and state  
* Coronavirus_Statistics_CDC_v005 updated with latest data  
* Coronavirus_Statistics_CDC_v005 downloads deaths by age and location data  
* Coronavirus_Statistics_CDC_v005 starts building checkSubTotals()  
* Coronavirus_Statistics_CDC_v005 explores alignment of subtotals and totals  
* Coronavirus_Statistics_CDC_v005 compares deaths by state to summed CDC daily data  
* Coronavirus_Statistics_CDC_v005 further explores deaths by state vs. CDC daily data  
  
### Expansions week of 30-AUG-2021  
* Coronavirus_Statistics_CDC_v005 explores deaths by age and cause  
* Coronavirus_Statistics_CDC_v005 explores deaths by place and cause  
* Coronavirus_Statistics_CDC_v005 explores age and place of death by cause  
* Coronavirus_Statistics_CDC_v005 explores evolution by month of age and place of death by cause  
* Coronavirus_CDC_Daily_v003 updated with most recent data  
* Coronavirus_CDC_Daily_v003 updates hospitalization and curve alignment analyses  
* Coronavirus_Statistics_USAF_v005 downloads latest data and assesses existing clusters  
  
### Expansions week of 06-SEP-2021  
* Coronavirus_Statistics_USAF_v005 updates source for latest data downloads  
* Coronavirus_Statistics_USAF_v005 adds burden by county plots  
* Coronavirus_Statistics_USAF_v005 maps counties with 0 reported burden in past 28 days  
* Coronavirus_Statistics_USAF_v005 explores select counties in FL, NE, NJ  
* Coronavirus_Statistics_USAF_v005 explores unallocated vs total in FL, NE, NJ  
* Coronavirus_Statistics_USAF_v005 explores proportion unallocated by state, metric, and month  
* Coronavirus_Statistics_CDC_v005 updated with latest data  
  
### Expansions week of 13-SEP-2021  
* Coronavirus_Statistics_CDC_v005 creates plots of deaths by week and age group  
* Coronavirus_Statistics_CDC_v005 includes excess death calculation  
* Coronavirus_Statistics_CDC_v005 plotAgeWeekDeath() updated to return data  
* Coronavirus_Statistics_CDC_v005 calculates excess all-cause death by state, age, and week  
* Coronavirus_Statistics_CDC_v005 adds zeroes for missing state-week-age combinations  
* Coronavirus_Statistics_CDC_v005 plots coronavirus and all-cause deaths by age group and state  
* Coronavirus_Statistics_CDC_v005 plots proportion of coronavirus and all-cause deaths by age group and state  
  
### Expansions week of 20-SEP-2021  
* Coronavirus_Statistics_CDC_v005 plots coronavirus and all-cause deaths by age group and state for 2020 and YTD 2021  
* DataCamp_Insights_v003_d captures Introduction to Statistics in R - Chapter 1 (Summary Statistics)  
* DataCamp_Insights_v003_d captures Introduction to Statistics in R - Chapter 2 (Random Numbers and Probability)  
* DataCamp_Insights_v003_d captures Introduction to Statistics in R - Chapter 3 (More Distributions and Central Limit Theorem)  
* DataCamp_Insights_v003_d captures Introduction to Statistics in R - Chapter 4 (Correlation and Experimental Design)  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 1 (Simple Linear Regression) - code  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 2 (Predictions and Model Objects) - code  
  
### Expansions week of 27-SEP-2021  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 3 (Assessing Model Fit) - code  
* DataCamp_Insights_v003_d captures Introduction to Regression in R - Chapter 4 (Simple Logistic Regression) - code  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 1 (Problem of Missing Data) - code  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 2 (Donor Based Imputation) - code  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 3 (Model Based Imputation) - code  
* DataCamp_Insights_v003_d captures Handling Missing Data with Imputations in R - Chapter 4 (Uncertainty from Imputation) - code  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 1 (Common Data Problems) - code  
  
### Expansions week of 04-OCT-2021  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 2 (Categorical and Text Data) - code  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 3 (Advanced Data Problems) - code  
* DataCamp_Insights_v003_d captures Data Cleaning in R - Chapter 4 (Record Linkage) - code  
* Coronavirus_CDC_Daily_v003 updated with latest data  
* Coronavirus_CDC_Daily_v003 updates state CFR summaries  
* Coronavirus_CDC_Daily_v003 includes functional form for creating hospitalized and burden datasets  
* Coronavirus_CDC_Daily_v003 includes cumulative burden plots  
  
### Expansions week of 11-OCT-2021  
* Coronavirus_CDC_Daily_v003 includes functional form for cumulative burden plots  
* Coronavirus_CDC_Daily_v003 includes cumulative vaccination plots  
* Coronavirus_CDC_Daily_v003 includes functional form for cumulative vaccination plots  
* Coronavirus_CDC_Daily_v003 adds age cohort for cumulative vaccination plots  
* Coronavirus_CDC_Daily_v003 adds age-state-vaccination plots  
* Coronavirus_CDC_Daily_v003 loads population by state-age estimates  
* Coronavirus_CDC_Daily_v003 analyzes population by state-age estimates  
  
### Expansions week of 18-OCT-2021  
* Coronavirus_CDC_Daily_v003 converts hospitalized by age-state to per capita  
* Coronavirus_CDC_Daily_v003 fixed per capita calculations  
* Coronavirus_CDC_Daily_v003 functional form for loading and checking state-age population data  
* Coronavirus_CDC_Daily_v003 functional form for extracting key year from state-age population data  
* Coronavirus_CDC_Daily_v003 functional form for bucketing age  
* Coronavirus_CDC_Daily_v003 functional form for hospital per capita plots  
* Coronavirus_CDC_Daily_v003 integrates hospital per-capita calculations and plots as hospAgePerCapita()  
  
### Expansions week of 25-OCT-2021  
* Coronavirus_CDC_Daily_v003 runs with latest data  
* Coronavirus_CDC_Daily_v003 post-processing with latest data  
* Coronavirus_CDC_Daily_v003 includes function to find peaks and valleys in time series data  
* Coronavirus_CDC_Daily_v003 uses function to identify peaks and valleys in deaths by region  
* Coronavirus_CDC_Daily_v003 uses function to identify peaks and valleys in deaths by state  
* Coronavirus_CDC_Daily_v003 uses function to identify peaks and valleys in hospitalizations  
* Coronavirus_CDC_Daily_v003 functional form with makePeakValley()  
  
### Expansions week of 01-NOV-2021  
* Coronavirus_CDC_Daily_v003 additional arguments for makePeakValley()  
* Coronavirus_CDC_Daily_v003 uses function to identify peaks and valleys in vaccinations  
* Coronavirus_CDC_Daily_v003 uses function to identify peaks and valleys in hospitalizations by large population state  
* Coronavirus_CDC_Daily_v003 function makePeakValley() allows differential label heights by facet  
* Coronavirus_CDC_Daily_v003 refreshed with latest data  
* Coronavirus_Statistics_CDC_v005 downloads and processes latest data  
* Coronavirus_Statistics_CDC_v005 plots all-cause deaths by year and state  
  
### Expansions week of 08-NOV-2021  
* Coronavirus_Statistics_CDC_v005 plots all-cause deaths by week and age  
* Coronavirus_Statistics_CDC_v005 downloads deaths by location and cause  
* Coronavirus_Statistics_CDC_v005 converts to functional form with processAllCauseLocation()  
* Coronavirus_Statistics_CDC_v005 compares cumulative COVID deaths by state by source  
* Coronavirus_Statistics_CDC_v005 explores deaths by age, cause, and place  
* Coronavirus_Statistics_CDC_v005 explores place of death by COVID vs non-COVID  
* Coronavirus_Statistics_CDC_v005 explores evolution by month of COVID vs non-COVID death by age and place  
  
### Expansions week of 15-NOV-2021  
* Coronavirus_Statistics_CDC_v005 function compareCDCDeaths() created  
* Coronavirus_Statistics_CDC_v005 function plotDeathDetails() created  
* Coronavirus_Statistics_CDC_v005 function exploreDeathPlace() created  
* Coronavirus_Statistics_CDC_v005 function exploreDeathPlace() updated  
* Coronavirus_Statistics_CDC_v005 function exploreDeathPlace() proportion facets updated  
* Coronavirus_Statistics_CDC_v005 function exploreDeathPlace() volume facets updated  
* Coronavirus_Statistics_CDC_v005 function exploreDeathPlace() new functions run simultaneously  
  
### Expansions week of 22-NOV-2021  
* Coronavirus_Statistics_CDC_v005 new functions integrated in analyzeAllCause()  
* Coronavirus_Statistics_CDC_v005 compares CDC all-cause deaths and summed CDC age-place deaths  
* Coronavirus_Statistics_CDC_v005 compares monthly deaths by source  
* Coronavirus_Statistics_CDC_v005 compares summed all-cause deaths vs 2015-2019 trend  
* Coronavirus_Statistics_CDC_v005 creates integrated plot of all-cause, trend, and non-COVID  
* Coronavirus_Statistics_CDC_v005 function deathTrends() includes integrated data and plots  
* Coronavirus_Statistics_CDC_v005 function deathTrends() includes filtering criteria  
  
### Expansions week of 29-NOV-2021  
* Coronavirus_Statistics_CDC_v005 plots cumulative death vs. trend  
* Coronavirus_Statistics_CDC_v005 functional form for makeCumulativeDeath()  
* Coronavirus_Statistics_CDC_v005 includes death summary by subgroups  
* Coronavirus_Statistics_CDC_v005 makeCumulativeDeath() includes arguments for y-axis limits and legend positions  
* Coronavirus_CDC_Daily_v003 refreshed with latest data  
* Coronavirus_Statistics_CDC_v005 refreshed with latest all-cause deaths data  
* Coronavirus_Statistics_CDC_v005 refreshed with latest deaths by age and location data  
  
### Expansions week of 06-DEC-2021  
* Coronavirus_Statistics_CDC_v005 refreshed with latest cumulative deaths  
* Coronavirus_Statistics_CDC_v005 refreshed death summary by subgroups  
* Coronavirus_Statistics_CDC_v005 functional form for death summary by subgroups  
* Coronavirus_Statistics_USAF_v005 updated with latest data  
* Coronavirus_Statistics_USAF_v005 updated with additional burden summaries  
* Coronavirus_Statistics_USAF_v005 includes functional form for additional burden summaries  
* Coronavirus_Statistics_USAF_v005 includes functional form for additional burden summary plots  
  
### Expansions week of 13-DEC-2021  
* Coronavirus_Statistics_USAF_v005 includes helperPlotCountyBurden() to simplify plot creation  
* Coronavirus_Statistics_USAF_v005 includes faceted burden plots  
* Coronavirus_Statistics_USAF_v005 includes additional faceted burden plots  
* Coronavirus_Statistics_USAF_v005 explores FL metrics  
* Coronavirus_Statistics_USAF_v005 function checkStateCountySums() for state exploration  
* Coronavirus_Statistics_USAF_v005 explores metrics for states with death anomalies  
* Coronavirus_Statistics_USAF_v005 compares FL metrics at state-level and summed county-level  
  
### Expansions week of 20-DEC-2021  
* Coronavirus_Statistics_USAF_v005 uses functional form with compareStateSummedCounty()  
* Coronavirus_Statistics_USAF_v005 includes a scoring metric for data similarity  
* Coronavirus_Statistics_USAF_v005 uses functional form with scoreSimilarity()  
* Coronavirus_Statistics_USAF_v005 runs scoreSimilarity() on all states  
* Coronavirus_Statistics_USAF_v005 explores states with high differences  
* Coronavirus_CDC_Daily_v003 refreshed with latest data  
* Coronavirus_CDC_Daily_v003 downloads hospital-level data  
  
### Expansions week of 27-DEC-2021  
* Coronavirus_CDC_Daily_v003 plots key metrics for a sample hospital  
* Coronavirus_CDC_Daily_v003 integrated plots key metrics for a sample hospital  
* Coronavirus_CDC_Daily_v003 function plotHospitalUtilization() creates factted plots  
* Coronavirus_CDC_Daily_v003 plotHospitalUtilization() adds bar plot for total adult beds  
* Coronavirus_CDC_Daily_v003 plotHospitalUtilization() adds bar plot for ICU beds  
* Coronavirus_CDC_Daily_v003 function downloadReadHospitalData() downloads and reads data  
* Coronavirus_CDC_Daily_v003 runs plotHospitalUtilization() for a state-level segment  
  
### Expansions week of 03-JAN-2022  
* Coronavirus_CDC_Daily_v003 runs plotHospitalUtilization() for all state-level segments  
* Coronavirus_CDC_Daily_v003 refreshed with latest data  
* Coronavirus_Statistics_USAF_v005 refreshed with latest data  
* Coronavirus_Statistics_CDC_v005 refreshed with latest all-cause deaths data  
* Coronavirus_Statistics_CDC_v005 refreshed with latest deaths by age and location data  
* Coronavirus_Statistics_CDC_v005 refreshes cumulative death plots  
* Coronavirus_Statistics_CDC_v005 refreshes cumulative death facets  
  
### Expansions week of 10-JAN-2022  
* Coronavirus_CDC_Daily_v003 refreshed with latest hospital census data  
* Coronavirus_CDC_Daily_v003 updates hospital summaries by state-level segment  
* Coronavirus_CDC_Daily_v003 updates hospital summaries by US total  
* Coronavirus_CDC_Daily_v003 creates ICU utilization by state map  
* Coronavirus_CDC_Daily_v003 functional form for state maps  
* Coronavirus_CDC_Daily_v003 creates adult hospital bed utilization by state map  
* Coronavirus_CDC_Daily_v003 function createGeoMap() allows parameters for scales=  
  
### Expansions week of 17-JAN-2022  
* Coronavirus_CDC_Daily_v003 creates cases by state map  
* Coronavirus_CDC_Daily_v003 creates deaths by state map  
* Coronavirus_CDC_Daily_v003 creates hospitalized by state map  
* Coronavirus_CDC_Daily_v003 plots correlations among cases, deaths, and vaccines  
* Coronavirus_CDC_Daily_v003 functional form for correlations plots  
* Coronavirus_CDC_Daily_v003 correlation plots for multiple time periods  
* Coronavirus_CDC_Daily_v003 correlation plots with customized x/y variables  
  
### Expansions week of 24-JAN-2022  
* Coronavirus_CDC_Daily_v003 correlation plots include equation and R-squared  
* Coronavirus_CDC_Daily_v003 correlation plots input data can be summarized with mean  
* Coronavirus_CDC_Daily_v003 correlation plots include vaccination data from first()  
* Coronavirus_Statistics_USAF_v005 downloads vaccines by county data  
* Coronavirus_Statistics_USAF_v005 explores population by age in vaccines data  
* Coronavirus_Statistics_USAF_v005 compares % vaccinated and population in state and summed county data  
* Coronavirus_Statistics_USAF_v005 compares evolution of % vaccinated by age by data source for a specific state  
  
### Expansions week of 31-JAN-2022  
* Coronavirus_Statistics_USAF_v005 functional form with stateAgeVaxEvolution()  
* Coronavirus_Statistics_USAF_v005 includes score for alignment of data  
* Coronavirus_Statistics_USAF_v005 calculates scores for all states  
* Coronavirus_Statistics_USAF_v005 downloads latest cases and deaths data  
* Coronavirus_Statistics_USAF_v005 explores count-level associations between vaccines and cases  
* Coronavirus_Statistics_USAF_v005 functional from with countyCorr()  
* Coronavirus_Statistics_USAF_v005 adds functionality to countyCorr()  
  
### Expansions week of 07-FEB-2022  
* Coronavirus_CDC_Daily_v003 refreshed with latest case and death data  
* Coronavirus_CDC_Daily_v003 refreshed with latest hospital data  
* Coronavirus_CDC_Daily_v003 updates burden by state maps  
* Coronavirus_CDC_Daily_v003 updates correlation plots  
* Coronavirus_CDC_Daily_v003 updates hospitalization summaries  
* Coronavirus_CDC_Daily_v003 explores decline in reported bed capacity  
* Coronavirus_CDC_Daily_v003 explores NA by metric over time  
  
### Expansions week of 14-FEB-2022  
* Coronavirus_CDC_Daily_v003 imputes recent NA  
* Coronavirus_CDC_Daily_v003 inlcudes function testImputeNA()  
* Coronavirus_CDC_Daily_v003 explores hospitals with reported declines  
* Coronavirus_CDC_Daily_v003 compares hospitalized in CDC daily and hospital file  
* Coronavirus_CDC_Daily_v003 updates hospitalization summaries with imputed capacity  
* Coronavirus_CDC_Daily_v003 refreshed with latest hospital data  
* Coronavirus_CDC_Daily_v003 refreshed US hospital capacity summary  
  
### Expansions week of 21-FEB-2022  
* Coronavirus_CDC_Daily_v004 created  
* Coronavirus_CDC_Daily_v004 includes hospital data download function  
* Coronavirus_CDC_Daily_v004 includes postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v004 includes hospAgePerCapita()  
* Coronavirus_CDC_Daily_v004 includes onePageCFRPlot()  
* Coronavirus_CDC_Daily_v004 includes makePeakValley()  
* Coronavirus_CDC_Daily_v004 includes plotHospitalUtlization()  
  
### Expansions week of 28-FEB-2022  
* Coronavirus_CDC_Daily_v004 includes NA imputing function  
* Coronavirus_CDC_Daily_v004 includes more generic NA imputing function  
* Coronavirus_CDC_Daily_v004 includes imputed state-level capacity maps  
* Generic_Added_Utility_Functions_202105_v001.R functions updated  
* Coronavirus_CDC_Daily_Functions_v001.R functions updated  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 post-processes latest data  
  
### Expansions week of 07-MAR-2022  
* Coronavirus_CDC_Daily_v004 includes peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 updates hospital capacity maps  
* Coronavirus_Statistics_USAF_v005 downloads latest cases and deaths data  
* Coronavirus_Statistics_USAF_v005 includes function downloadCountyVaccines()  
* Coronavirus_Statistics_USAF_v005 includes function repairVaxPopulation()  
* Coronavirus_Statistics_USAF_v005 includes function compareVaxState()  
* Coronavirus_Statistics_USAF_v005 includes updated vaccine evolution plots  
  
### Expansions week of 14-MAR-2022  
* Coronavirus_Statistics_USAF_v005 includes compareVaxEvolution()  
* Coronavirus_Statistics_USAF_v005 updates compareVaxEvolution()  
* Coronavirus_Statistics_USAF_v005 includes scoreStateVaxSimilarity()  
* Coronavirus_Statistics_USAF_v005 includes stateSimilarityScorePlot()  
* Coronavirus_Statistics_USAF_v005 updates stateSimilarityScorePlot()  
* Coronavirus_Statistics_USAF_v005 runs countyCorr()  
* Coronavirus_Statistics_USAF_v005 includes facetted burden maps  
  
### Expansions week of 21-MAR-2022  
* Coronavirus_Statistics_USAF_v005 includes createBurdenCountyDate()  
* Coronavirus_Statistics_USAF_v005 includes makeBurdenDatePlot()  
* Coronavirus_Statistics_USAF_v005 updates createBurdenCountyDate()  
* Coronavirus_Statistics_USAF_v005 updates makeBurdenDatePlot()  
* Coronavirus_Statistics_USAF_v006 created  
* Coronavirus_Statistics_USAF_v006 includes vaccines data  
* Coronavirus_Statistics_USAF_v006 includes county-level correlations  
  
### Expansions week of 28-MAR-2022  
* Coronavirus_Statistics_USAF_v006 includes corrVaxBurden()  
* Coronavirus_Statistics_USAF_v006 includes compareStateSummedCounty()  
* Coronavirus_Statistics_USAF_v006 updates compareStateSummedCounty() for aggregation  
* Coronavirus_Statistics_USAF_v006 compareStateSummedCounty() moved to .R file  
* Coronavirus_Statistics_USAF_v006 includes scoreSimilarity()  
* Coronavirus_Statistics_USAF_v006 scoreSimilarity() moved to .R file  
* Coronavirus_Statistics_USAF_v006 creates integratred vaccines per capita by state frame  
  
### Expansions week of 04-APR-2022  
* Coronavirus_Statistics_USAF_v006 function integrateStateVaccine() created  
* Coronavirus_Statistics_USAF_v006 integrateStateVaccine() moved to .R file  
* Coronavirus_Statistics_USAF_v006 function stateAgeVaxEvolution() included  
* Coronavirus_Statistics_USAF_v006 stateAgeVaxEvolution() moved to .R file  
* Coronavirus_Statistics_USAF_v006 scores similarity of vaccine data by state and source  
* Coronavirus_Statistics_USAF_v006 function scoreVaxSimilarity() written  
* Coronavirus_Statistics_USAF_v006 scoreVaxSimilarity() moved to .R file  
  
### Expansions week of 11-APR-2022  
* Coronavirus_Statistics_USAF_v006 functions makeBurdenSummary(), createBurdenCountyDate(), and makeBurdenDatePlot() included  
* Coronavirus_Statistics_USAF_v006 makeBurdenSummary() moved to .R file  
* Coronavirus_Statistics_USAF_v006 createBurdenCountyDate() moved to .R file  
* Coronavirus_Statistics_USAF_v006 makeBurdenDatePlot() moved to .R file  
* Coronavirus_Statistics_USAF_v006 updated with latest burden data  
* Coronavirus_Statistics_USAF_v006 processCountyVaccines() written  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
  
### Expansions week of 18-APR-2022  
* Coronavirus_CDC_Daily_v004 post-processes latest data  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 plots hospital capacity  
* Coronavirus_Statistics_USAF_v006 compareStateSummedCounty() run  
* Coronavirus_Statistics_USAF_v006 scoreVaxSimilarity() run  
* Coronavirus_Statistics_USAF_v006 stateAgeVaxEvolution() run  
* Coronavirus_Statistics_USAF_v006 updates integrateStateVaccine() for better NA handling  
  
### Expansions week of 25-APR-2022  
* Coronavirus_Statistics_USAF_v006 makeBurdenDatePlot() run  
* Coronavirus_Statistics_USAF_v006 postProcessCountyData() created  
* Coronavirus_Statistics_USAF_v006 runs compareStateSummedCounty() for select counties and stateAgeVaxEvolution for custom time period  
* Coronavirus_Statistics_USAF_v006 runs createBurdenCountyDate() and makeBurdenDatePlot() for custom time period  
* Coronavirus_Statistics_USAF_v006 updates compareStateSummedCounty() to optionally use previously processed data  
* Coronavirus_Statistics_USAF_v006 additionalCountyPostProcess() written  
* Coronavirus_Statistics_USAF_v006 additionalCountyPostProcess() includes county-level burden plots  
  
### Expansions week of 02-MAY-2022  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v004 updates grep regex for createBurdenPivot()  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs additional hospital post-processing  
* Coronavirus_CDC_Daily_v004 function hospitalCapacityCDCDaily() written  
* Coronavirus_Statistics_USAF_v006 updated with latest burden data  
  
### Expansions week of 09-MAY-2022  
* Coronavirus_Statistics_USAF_v006 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v006 updates postProcessCountyData()  
* Coronavirus_Statistics_USAF_v006 updates additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v006 plots burden and vaccines for select counties  
* Coronavirus_Statistics_USAF_v006 compareBurdenVaxCounty() written  
* Coronavirus_Statistics_USAF_v006 compareBurdenVaxCounty() aggregate capability added  
* Coronavirus_Statistics_USAF_v006 compareBurdenVaxCounty() run segmented by vxcgte18pct  
  
### Expansions week of 16-MAY-2022  
* Coronavirus_Statistics_USAF_v006 compareBurdenVaxCounty() run segmented by deaths in past year  
* Coronavirus_Statistics_USAF_v006 compareBurdenVaxCounty() run segmented by cases in past year  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() written to automated updates  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() includes filtering capability  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() includes delta-metric as a segmentation capability  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() includes plot labelling options  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() explores South Central counties  
  
### Expansions week of 23-MAY-2022  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() shows county counts in legend  
* Coronavirus_Statistics_USAF_v006 plotCountyEvolution() assesses correlations  
* Coronavirus_Statistics_USAF_v006 integrateCountyBurdenVax() written to integrate county-level data  
* Coronavirus_Statistics_USAF_v006 makeIntegratedCountyPlotData() written to convert county-level data for plotting  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() written to plot county-level associations  
* Coronavirus_Statistics_USAF_v006 regIntegratedCounty() written for linear regression of county-level associations  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() updated for better labelling  
  
### Expansions week of 30-MAY-2022  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() run for 65+  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() run for 18+  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() run simultaneously for all/18+/65+  
* Coronavirus_Statistics_USAF_v006 plotIntegratedCounty() run using 6-month time period  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
  
### Expansions week of 06-JUN-2022  
* Coronavirus_CDC_Daily_v004 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v006 updated with latest burden data  
* Coronavirus_Statistics_USAF_v006 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v006 updates postProcessCountyData()  
* Coronavirus_Statistics_USAF_v006 updates additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v006 plots vaccines vs. burden  
* Coronavirus_Statistics_USAF_v006 plots evolution of vaccines and burden by county  
  
### Expansions week of 13-JUN-2022  
* Coronavirus_Statistics_USAF_v006 plots evolution of vaccines and burden by aggregates  
* Coronavirus_Statistics_USAF_v006 createVaxBurdenData() written  
* Coronavirus_Statistics_USAF_v006 plotVaxBurdenData() written  
* Coronavirus_Statistics_USAF_v006 plotVaxBurdenData() includes aggregation capability  
* Coronavirus_Statistics_USAF_v006 plotVaxBurdenData() run for other aggregations  
* Coronavirus_Statistics_USAF_v006 allows for indexing burden to 100 on a specified date  
* Coronavirus_Statistics_CDC_v005 refreshed with latest all-cause deaths data  
  
### Expansions week of 20-JUN-2022  
* Coronavirus_Statistics_CDC_v005 refreshed with latest deaths by age and location data  
* Coronavirus_Statistics_CDC_v005 refreshes cumulative death plots  
* Coronavirus_Statistics_CDC_v005 refreshes cumulative death facets  
* Coronavirus_Statistics_CDC_v005 includes function excessDeathFacets()  
* Coronavirus_Statistics_CDC_v006 created from _v005  
* Generic_Added_Utility_Functions_202105_v001.R functions updated  
* Coronavirus_CDC_Excess_Functions_v001.R functions and parameters updated  
  
### Expansions week of 27-JUN-2022  
* HHS_VAERS_v001 written to explore VAERS (vaccine adverse events reporting) data  
* HHS_VAERS_v001 explores 2020 adverse events by severity, sex, and month  
* HHS_VAERS_v001 includes readRawVAERS() and helper functions  
* HHS_VAERS_v001 includes processRawVAERS()  
* HHS_VAERS_v001 includes plotVAERSMonthly()  
* HHS_VAERS_v001 includes makeSkinnyVAERSList()  
* HHS_VAERS_v001 applies functions to 2019 adverse events data  
  
### Expansions week of 04-JUL-2022  
* HHS_VAERS_v001 applies functions to 2021 adverse events data  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v006 updated with latest burden data  
* Coronavirus_Statistics_USAF_v006 updated with latest vaccines data  
  
### Expansions week of 11-JUL-2022  
* Coronavirus_Statistics_USAF_v006 updates postProcessCountyData()  
* Coronavirus_Statistics_USAF_v006 updates additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v006 updates plotVaxBurdenData()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 comparison to older data  
* Coronavirus_Statistics_CDC_v006 makeRestatementData() created  
* Coronavirus_Statistics_CDC_v006 plotRestatementData() created  
  
### Expansions week of 18-JUL-2022  
* Coronavirus_Statistics_CDC_v006 plotRestatementData() includes ratios  
* Coronavirus_Statistics_CDC_v006 run with April 23, 2022 archived data  
* Coronavirus_Statistics_CDC_v006 comparisons include April 23, 2022 archived data  
* Coronavirus_Statistics_CDC_v006 explores negative restatements  
* Coronavirus_Statistics_CDC_v006 explores negative restatements by state  
* Coronavirus_Statistics_CDC_v006 explores negative restatements by age group  
* Coronavirus_Statistics_CDC_v006 calculateRestatementFromRaw() written  
  
### Expansions week of 25-JUL-2022  
* Coronavirus_Statistics_CDC_v006 plotRestatementFromRaw() written  
* Coronavirus_Statistics_CDC_v006 plotRestatementFromRaw() includes stack by time period  
* Coronavirus_Statistics_CDC_v006 includes proportions of negative restatement  
* Coronavirus_Statistics_CDC_v006 plotRestatementFromRaw() creates proportions of negative restatement  
* Coronavirus_Statistics_CDC_v006 runs negative restatement using 2021 data  
* Coronavirus_Statistics_CDC_v006 plots percent restatement by week and state  
* Coronavirus_Statistics_CDC_v006 refines plots of percent restatement by week and state  
  
### Expansions week of 01-AUG-2022  
* Coronavirus_Statistics_CDC_v006 plots percent restatement by week and state, faceted by age  
* Coronavirus_Statistics_CDC_v006 plots trends by age for a specified state  
* Coronavirus_Statistics_CDC_v006 function plotCDCRestatement() started  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() includes plots by state and week  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() includes additional restatement plots  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 runs postProcessCDCDaily()  
  
### Expansions week of 08-AUG-2022  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs hospitalCapacityCDCDaily()  
* Coronavirus_CDC_Daily_v004 explores missing historical data  
* Coronavirus_CDC_Daily_v004 plots ICU metrics in current data  
* Coronavirus_CDC_Daily_v004 checkHospitalMetrics() written  
* Coronavirus_CDC_Daily_v004 checkHospitalMetrics() run for latest data  
* Coronavirus_CDC_Daily_v004 checkHospitalMetrics() run for previous data  
  
### Expansions week of 15-AUG-2022  
* Coronavirus_CDC_Daily_v004 checkHospitalMetrics() outputs data  
* Coronavirus_CDC_Daily_v004 compares 'total_beds'  
* Coronavirus_CDC_Daily_v004 includes percent comparisons  
* Coronavirus_CDC_Daily_v004 plotDeltaHospital() written for volume comparisons  
* Coronavirus_CDC_Daily_v004 plotDeltaHospital() includes percent comparisons  
* Coronavirus_CDC_Daily_v004 plotDeltaHospital() includes aggregation capability  
* Coronavirus_CDC_Daily_v004 aggregated calculation for each metric  
  
### Expansions week of 22-AUG-2022  
* Coronavirus_CDC_Daily_v004 explores change in reported 'total_beds' by NY hospital  
* Coronavirus_CDC_Daily_v004 exploreReportedChange() created  
* Coronavirus_CDC_Daily_v004 exploreReportedChange() updated with control total plot  
* Coronavirus_CDC_Daily_v004 exploreReportedChange() outputs change by hospital  
* Coronavirus_CDC_Daily_v004 explores one hospital  
* Coronavirus_CDC_Daily_v004 explores select metrics for one hospital  
* Coronavirus_CDC_Daily_v004 explores coverage metrics for one hospital  
  
### Expansions week of 29-AUG-2022  
* Coronavirus_CDC_Daily_v004 explores average usage metrics for one hospital  
* Coronavirus_CDC_Daily_v004 tempPlotHospitalMetrics() created  
* Coronavirus_CDC_Daily_v004 explores capacity using different metrics  
* Coronavirus_CDC_Daily_v004 explores aggregate capacity using different metrics  
* Coronavirus_CDC_Daily_v004 creates plots with updated metrics  
* Coronavirus_CDC_Daily_v004 downloads and processes latest data  
* Coronavirus_CDC_Daily_v004 runs postProcessCDCDaily()  
  
### Expansions week of 05-SEP-2022  
* Coronavirus_CDC_Daily_v004 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v004 runs hospitalCapacityCDCDaily()  
* Coronavirus_CDC_Daily_v004 updates hospitalCapacityCDCDaily() with blend of new and old data  
* Coronavirus_CDC_Daily_v005 created from v004  
* Coronavirus_CDC_Daily_v005 integrates new and old hospital data for capacity plots  
* Coronavirus_CDC_Daily_v005 plots new and old hospital data for disconnects  
* Coronavirus_CDC_Daily_v005 plots disconnect dates  
  
### Expansions week of 12-SEP-2022  
* Coronavirus_CDC_Daily_v005 multiSourceDataCombine() written  
* Coronavirus_CDC_Daily_v005 includes hospital capacity plots  
* Coronavirus_Statistics_USAF_v007 created  
* Coronavirus_Statistics_USAF_v007 updated with latest burden and vaccines data  
* Coronavirus_Statistics_USAF_v007 updates postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 updates additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v007 updates plotVaxBurdenData()  
  
### Expansions week of 19-SEP-2022  
* Coronavirus_Statistics_USAF_v007 explores counties with burden decline  
* Coronavirus_Statistics_USAF_v007 plots counties by reported death decline  
* Coronavirus_Statistics_USAF_v007 plots counties by reported case decline  
* Coronavirus_Statistics_USAF_v007 plots specific counties with reported death declines  
* Coronavirus_Statistics_USAF_v007 further explores specific counties with reported death declines  
* Coronavirus_Statistics_USAF_v007 explores state impact of reported death declines  
* Coronavirus_Statistics_USAF_v007 further explores state impact of reported death and case declines  

### Expansions week of 26-SEP-2022  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* Coronavirus_Statistics_CDC_v006 findDeltaFromMax() created  
* Coronavirus_Statistics_CDC_v006 findDeltaFromMax() tested for counties  
* Coronavirus_Statistics_CDC_v006 plotDeltaFromMax() created  
* Coronavirus_Statistics_USAF_v007 assesses reported dates for vaccines  
* Coronavirus_Statistics_USAF_v007 assesses reported completed series for vaccines  
  
### Expansions week of 03-OCT-2022  
* Coronavirus_CDC_Daily_v005 downloads and processes latest data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v005 checkHospitalDataComplete() written  
* Coronavirus_CDC_Daily_v005 checkHospitalDataComplete() updated  
* Coronavirus_CDC_Daily_v005 multiSourceDataCombine() run  
  
### Expansions week of 10-OCT-2022  
* Coronavirus_CDC_Daily_v005 updates hospitalCapacityCDCDaily() with blend of new and old data  
* Coronavirus_Statistics_USAF_v007 updated with latest burden data  
* Coronavirus_Statistics_USAF_v007 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v007 runs postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 updates makeBurdenDatePlot() and postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 runs additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v007 updates additionalCountyPostProcess()  
  
### Expansions week of 17-OCT-2022  
* Coronavirus_Statistics_USAF_v007 re-runs additionalCountyPostProcess()  
* Coronavirus_Statistics_USAF_v007 runs plotDeltaFromMax()  
* Coronavirus_Statistics_USAF_v007 plots select states using plotDeltaFromMax()  
* Coronavirus_Statistics_USAF_v007 explores states with high restatement  
* Coronavirus_Statistics_USAF_v007 explores key counties driving high restatement  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
  
### Expansions week of 24-OCT-2022  
* Coronavirus_Statistics_USAF_v007 explores key counties driving high case restatement  
* Coronavirus_Statistics_USAF_v007 explores case trends by restatement status  
* Coronavirus_Statistics_USAF_v007 plotByRestatement() created  
* Coronavirus_Statistics_USAF_v007 checkRestatementData() created  
* Coronavirus_Statistics_USAF_v007 checkRestatementData() run for states and counties  
* Coronavirus_Statistics_USAF_v007 checkRestatementData() run to create ratio data for counties  
* Coronavirus_Statistics_USAF_v007 checkRestatementData() run to create ratio data for states  
  
### Expansions week of 31-OCT-2022  
* Coronavirus_Statistics_USAF_v007 plots state ratio data  
* Coronavirus_Statistics_USAF_v007 plots county death restatement ratio data  
* Coronavirus_Statistics_USAF_v007 plots county case restatement ratio data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily()  
  
### Expansions week of 07-NOV-2022  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v007 updated with latest burden data  
* Coronavirus_Statistics_USAF_v007 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v007 runs postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 runs additionalCountyPostProcess()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  

### Expansions week of 14-NOV-2022  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* Coronavirus_CDC_Daily_v005 downloads weekly burden data  
* Coronavirus_CDC_Daily_v005 explores alignment of weekly and daily totals  
* Coronavirus_CDC_Daily_v005 explores alignment of weekly and daily totals  
* Coronavirus_CDC_Daily_v005 runs readQCRawCDCDaily() on dowloaded weekly data  
* Coronavirus_CDC_Daily_v005 uses updated mapping file to read data  
* Coronavirus_CDC_Daily_v005 uses updated mapping file to download data  
* Coronavirus_CDC_Daily_v005 tests comparison to previous data  
  
### Expansions week of 21-NOV-2022  
* Coronavirus_CDC_Daily_v005 explores new_historic_*  
* Coronavirus_CDC_Daily_v005 compares new weekly data to old daily data  
* Coronavirus_CDC_Daily_v005 runs processRawFile() on dowloaded weekly data  
* Coronavirus_CDC_Daily_v005 runs createPerCapita() on weekly data  
* Coronavirus_CDC_Daily_v005 convertWeeklyDaily() written  
* Coronavirus_CDC_Daily_v005 diagnoseClusters() run on weekly burden data  
* Coronavirus_CDC_Daily_v005 readRunCDCDaily() updated for weekly processing  
  
### Expansions week of 28-NOV-2022  
* Coronavirus_CDC_Daily_v005 diagnoseClusters() run with case, death, and hospital data  
* Coronavirus_CDC_Daily_v005 readRunCDCDaily() run for all elements  
* Coronavirus_CDC_Daily_v005 plots counts per million from weekly data  
* Coronavirus_CDC_Daily_v005 compares national burden in weekly and daily data  
* Coronavirus_CDC_Daily_v005 compares state burden in weekly and daily data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
  
### Expansions week of 05-DEC-2022  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v007 checks memory usage  
* Coronavirus_Statistics_USAF_v007 cleanMem() written to manage RStudio objects  
* Coronavirus_Statistics_USAF_v007 updated with latest burden data  
  
### Expansions week of 12-DEC-2022  
* Coronavirus_Statistics_USAF_v007 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v007 runs postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 runs additionalCountyPostProcess()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* Coronavirus_CDC_Daily_v005 explores behavior of findPeaks()  
* Coronavirus_CDC_Daily_v005 explores alternate process for peak identification  
  
### Expansions week of 19-DEC-2022  
* Coronavirus_CDC_Daily_v005 explores compares processes for peak identification  
* Coronavirus_CDC_Daily_v005 updatedFindPeaks() written  
* Coronavirus_CDC_Daily_v005 updatedFindPeaks() run on deaths data  
* Coronavirus_CDC_Daily_v005 updatedFindPeaks() updated for finding minima  
* Coronavirus_CDC_Daily_v005 makePeakValley() explored for double counting  
* Coronavirus_CDC_Daily_v005 updatedMakePeakValley() uses updatedFindPeaks() to address over-plotting  
* Coronavirus_CDC_Daily_v005 updatedMakePeakValley() for burden metrics  
  
### Expansions week of 26-DEC-2022  
* Coronavirus_CDC_Daily_v005 updatedMakePeakValley() for vaccine metrics  
* Coronavirus_CDC_Daily_v005 updatedMakePeakValley() with vaccines converted to daily  
* Coronavirus_CDC_Daily_v005 convenience function makeDaily() written to call convertWeeklyDaily()  
* Coronavirus_CDC_Daily_v005 readRunCDCDaily() updated for weekly vaccines data  
* Coronavirus_CDC_Daily_v005 updated readRunCDCDaily() run on existing data  
* Coronavirus_CDC_Daily_v005 updated readRunCDCDaily() checked against previous version  
* Coronavirus_CDC_Daily_v005 explores periodicity in post-update processed data  
  
### Expansions week of 02-JAN-2023  
* Coronavirus_CDC_Daily_v005 explores periodicity in hospital data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily() and updatedMakePeakValley()  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
  
### Expansions week of 09-JAN-2023  
* Coronavirus_Statistics_USAF_v007 checks memory usage  
* Coronavirus_Statistics_USAF_v007 updated with latest burden data  
* Coronavirus_Statistics_USAF_v007 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v007 runs postProcessCountyData()  
* Coronavirus_Statistics_USAF_v007 runs additionalCountyPostProcess()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
  
### Expansions week of 16-JAN-2023  
* InitialCardGameAnalysis_202301_v001 created to explore card-deck probabilities  
* InitialCardGameAnalysis_202301_v001 creates initial hand types  
* InitialCardGameAnalysis_202301_v001 analyzes initial hand types  
* InitialCardGameAnalysis_202301_v001 explores EV using DJ Wild trips table  
* InitialCardGameAnalysis_202301_v001 ranks hand types  
* InitialCardGameAnalysis_202301_v001 analyzes example hand  
* InitialCardGameAnalysis_202301_v001 creates list of impossible hands by unavailable card  
  
### Expansions week of 23-JAN-2023  
* InitialCardGameAnalysis_202301_v001 analyzes example hand without replacement  
* InitialCardGameAnalysis_202301_v001 analyzes example hands of type 1-4  
* InitialCardGameAnalysis_202301_v001 analyzes example hands of type 5-8  
* InitialCardGameAnalysis_202301_v001 analyzes example hands of type 9-10  
* InitialCardGameAnalysis_202301_v001 analyzes example hands of type 11 (0 wild)  
* InitialCardGameAnalysis_202301_v001 analyzes example hands of type 11 (1 wild) and type 99  
* InitialCardGameAnalysis_202301_v001 combines and saves results  
  
### Expansions week of 30-JAN-2023  
* InitialCardGameAnalysis_202301_v001 explores combined results  
* InitialCardGameAnalysis_202301_v001 simulates bonus outcomes  
* InitialCardGameAnalysis_202301_v001 simulates main outcomes  
* InitialCardGameAnalysis_202301_v001 makes simulation process parallel  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
  
### Expansions week of 06-FEB-2023  
* Coronavirus_CDC_Daily_v005 runs updatedMakePeakValley()  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v008 created and updated with latest burden data  
* Coronavirus_Statistics_USAF_v008 updated with latest vaccines data  
* Coronavirus_Statistics_USAF_v008 runs postProcessCountyData()  
* Coronavirus_Statistics_USAF_v008 runs additionalCountyPostProcess()  
  
### Expansions week of 13-FEB-2023  
* Coronavirus_Statistics_USAF_v008 checks memory usage  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* Coronavirus_Statistics_CDC_v006 updated parameters for 2023  
* InitialCardGameAnalysis_202301_v001 explores bonus EV given first card  
* InitialCardGameAnalysis_202301_v001 explores main EV given first card  
* InitialCardGameAnalysis_202301_v001 explores overall EV given first card  
  
### Expansions week of 20-FEB-2023  
* InitialCardGameAnalysis_202301_v001 explores main EV given first two cards include joker  
* InitialCardGameAnalysis_202301_v001 explores main EV given first two cards unsuited  
* InitialCardGameAnalysis_202301_v001 explores main EV given first two cards suited  
* InitialCardGameAnalysis_202301_v001 explores card exclusion algorithm  
* InitialCardGameAnalysis_202301_v001 explores timing of current card exclusion algorithm  
* InitialCardGameAnalysis_202301_v001 continues exploring timing of current card exclusion algorithm  
* InitialCardGameAnalysis_202301_v001 explores counts of hands by suit and number of wilds  
  
### Expansions week of 27-FEB-2023  
* InitialCardGameAnalysis_202301_v001 explores hands of type AKJxx  
* InitialCardGameAnalysis_202301_v001 explores hands of type AKxxx  
* InitialCardGameAnalysis_202301_v001 explores identical probability hands of type AKxxx  
* InitialCardGameAnalysis_202301_v001 explores hands of type JJxxx (no wild)  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
  
### Expansions week of 06-MAR-2023  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_USAF_v008 attempted update with latest burden data  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* InitialCardGameAnalysis_202301_v001 explores evPlay for hands of type JJxxx (no wild)  
  
### Expansions week of 13-MAR-2023  
* InitialCardGameAnalysis_202301_v001 explores hands of type JJxxx (with wild)  
* InitialCardGameAnalysis_202301_v001 explores evPlay for hands of type JJxxx (with wild)  
* InitialCardGameAnalysis_202301_v001 explores hands of type TTxxx (with wild)  
* InitialCardGameAnalysis_202301_v001 explores evPlay for hands of type TTxxx (with wild)  
* InitialCardGameAnalysis_202301_v001 explores hands of type QQxxx (no wild)  
* InitialCardGameAnalysis_202301_v001 explores evPlay for hands of type QQxxx (no wild)  
* InitialCardGameAnalysis_202301_v001 explores subsetting to non-duplicated (suit) hands  
  
### Expansions week of 20-MAR-2023  
* InitialCardGameAnalysis_202301_v001 explores counts of subsetted non-duplicated (suit) hands  
* InitialCardGameAnalysis_202301_v001 creates all non-duplicated (suit) zero-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates groups a and b of non-duplicated (suit) zero-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates groups c, d, and e of non-duplicated (suit) zero-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates groups f and g of non-duplicated (suit) zero-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates groups h and j of non-duplicated (suit) zero-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates non-duplicated (suit) one-wild hands  
  
### Expansions week of 27-MAR-2023  
* InitialCardGameAnalysis_202301_v001 evaluates non-duplicated (suit) two-wild hands  
* InitialCardGameAnalysis_202301_v001 evaluates non-duplicated (suit) three-plus-wild hands  
* InitialCardGameAnalysis_202301_v001 consolidates non-duplicated (suit) hand results  
* InitialCardGameAnalysis_202301_v001 plots win probability by rank  
* InitialCardGameAnalysis_202301_v001 plots win probability for non-paired hands  
* InitialCardGameAnalysis_202301_v001 plots win probability for one-pair hands  
* InitialCardGameAnalysis_202301_v001 plots win probability for two-pair hands  
  
### Expansions week of 03-APR-2023  
* Coronavirus_CDC_Daily_v005 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v005 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v005 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v005 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v005 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
  
### Expansions week of 10-APR-2023  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* Coronavirus_CDC_Daily_v006 created from v005  
* Generic_Added_Utility_Functions_202105_v001.R functions updated  
* Coronavirus_CDC_Daily_Functions_v002.R functions updated  
* Coronavirus_CDC_Daily_Default_Mappings_v003.R updated  
* InitialCardGameAnalysis_202301_v001 plots win probability for trips, straight, flush, and full house hands  
* InitialCardGameAnalysis_202301_v001 plots win probability for quads or better  
  
### Expansions week of 17-APR-2023  
* InitialCardGameAnalysis_202301_v001 explores hands of tied value  
* InitialCardGameAnalysis_202301_v001 explores EV ranges for zero-pair hands of type AKQxx and AKJxx  
* InitialCardGameAnalysis_202301_v001 explores EV by suit distribution for AKQJ9 and AKQJ8  
* InitialCardGameAnalysis_202301_v001 explores EV by suit distribution for zero-pair hands of type AKQxx and AKJxx  
* InitialCardGameAnalysis_202301_v001 explores range of EV by suit distribution and rank for zero-pair hands  
* InitialCardGameAnalysis_202301_v001 handTypesByExclusion() written to explore hands blocked by example cards  
* InitialCardGameAnalysis_202301_v001 explores hand types blocked by AKQ87 and AKQ93  
  
### Expansions week of 24-APR-2023  
* InitialCardGameAnalysis_202301_v001 explores hand types blocked by suit distribution for A7543  
* InitialCardGameAnalysis_202301_v001 handTypesByExclusion() updated for win/tie/loss  
* InitialCardGameAnalysis_202301_v001 explores A7543  
* InitialCardGameAnalysis_202301_v001 compareHandExclusion() written to automate process  
* InitialCardGameAnalysis_202301_v001 compares JJ543 and 2J543  
* InitialCardGameAnalysis_202301_v001 compares JJKQ3 and JJAT9  
* InitialCardGameAnalysis_202301_v001 compares TTAKQ and 2T985  
  
### Expansions week of 01-MAY-2023  
* InitialCardGameAnalysis_202301_v001 compares AKJ73 and AKJ74  
* InitialCardGameAnalysis_202301_v001 compares QQ543 and 2Q543  
* Coronavirus_CDC_Daily_v006 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v006 downloads and processes latest hospital data  
* Coronavirus_CDC_Daily_v006 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v006 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v006 runs multiSourceDataCombine()  
  
### Expansions week of 08-MAY-2023  
* Coronavirus_CDC_Daily_v006 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* InitialCardGameAnalysis_202301_v002 created from _v001  
* InitialCardGameAnalysis_202301_v002 includes key functions  
* InitialCardGameAnalysis_202301_v002 creates key objects  
* InitialCardGameAnalysis_202301_v002 simulates bonus bet  
  
### Expansions week of 15-MAY-2023  
* InitialCardGameAnalysis_202301_v002 calculates relative rank of two-card and one-card hands  
* InitialCardGameAnalysis_202301_v002 pre-processing for ranking suits by hand  
* InitialCardGameAnalysis_202301_v002 each hand includes counts and ranks by suit  
* InitialCardGameAnalysis_202301_v002 maps each hand number to a symmetric hand  
* InitialCardGameAnalysis_202301_v002 creates frame of unique hands  
* InitialCardGameAnalysis_202301_v002 runs all unique hands with 1-5 wilds  
* InitialCardGameAnalysis_202301_v002 runs all unique hands with suits 2-2-1  
  
### Expansions week of 22-MAY-2023  
* InitialCardGameAnalysis_202301_v002 runs all unique hands with suits 2-1-1-1  
* InitialCardGameAnalysis_202301_v002 runs all unique hands with suits 5, 4-1, and 3-2  
* InitialCardGameAnalysis_202301_v002 runs all unique hands with suits 3-1-1  
* InitialCardGameAnalysis_202301_v002 full database for hand mappings and results  
* InitialCardGameAnalysis_202301_v002 confirms results for sample of hands matches mapped unique hand results  
* InitialCardGameAnalysis_202301_v002 includes outcomes for each type of hand result  
* InitialCardGameAnalysis_202301_v002 includes EV by bet type  
  
### Expansions week of 29-MAY-2023  
* InitialCardGameAnalysis_202301_v002 simulates main bet  
* InitialCardGameAnalysis_202301_v002 includes bonus distribution by unique mapped hand  
* InitialCardGameAnalysis_202301_v002 simulates main bet and bonus at same time  
* InitialCardGameAnalysis_202301_v002 simulates EV for bet progression  
* InitialCardGameAnalysis_202301_v002 explores EV by bet type  
* Coronavirus_CDC_Daily_v006 downloads and processes latest case, death, and vaccine data  
* Coronavirus_CDC_Daily_v006 downloads and processes latest hospital data  
  
### Expansions week of 05-JUN-2023  
* Coronavirus_CDC_Daily_v006 runs postProcessCDCDaily()  
* Coronavirus_CDC_Daily_v006 runs peakValleyCDCDaily()  
* Coronavirus_CDC_Daily_v006 runs multiSourceDataCombine()  
* Coronavirus_CDC_Daily_v006 runs hospitalCapacityCDCDaily()  
* Coronavirus_Statistics_CDC_v006 updated with latest data  
* Coronavirus_Statistics_CDC_v006 plotCDCRestatement() run  
* InitialCardGameAnalysis_202301_v002 explores cumulative max and min  
  
### Expansions week of 12-JUN-2023  
* InitialCardGameAnalysis_202301_v002 explores cumulative min vs final  
* OpenMeteoEDA_202306_v001 created to explore historical open-source weather data  
* OpenMeteoEDA_202306_v001 partialCSVRead() written to read multiple CSV tables stored in a single flat file  
* OpenMeteoEDA_202306_v001 vecGaps(), flatFileGaps(), and readMultiCSV() written  
* OpenMeteoEDA_202306_v001 reads JSON returned from API  
* OpenMeteoEDA_202306_v001 confirms similarity of JSON and CSV for daily data  
* OpenMeteoEDA_202306_v001 confirms similarity of JSON and CSV for hourly data  
  
### Expansions week of 19-JUN-2023  
* OpenMeteoEDA_202306_v001 openMeteoURLCreate() creates URL formatted for API  
* OpenMeteoEDA_202306_v001 helperOpenMeteoURL() allows for using city name and metric indices  
* OpenMeteoEDA_202306_v001 readOpenMeteoJSON() reads JSON returned by Open-Meteo  
* OpenMeteoEDA_202306_v001 omProcessHourly() and omProcessDaily() for converting to date and time  
* OpenMeteoEDA_202306_v001 readOpenMeteoJSON() updated to process date and time
* OpenMeteoEDA_202306_v001 downloads a decade of daily data for one location  
* OpenMeteoEDA_202306_v001 daily data read as a list  
  
### Expansions week of 26-JUN-2023  
* OpenMeteoEDA_202306_v001 explores precipitation by month  
* OpenMeteoEDA_202306_v001 explores temperatures by month  
* OpenMeteoEDA_202306_v001 explores sunrise and sunset  
* OpenMeteoEDA_202306_v001 explores wind  
* OpenMeteoEDA_202306_v001 explores radiation and evapotranspiration
* OpenMeteoEDA_202306_v001 downloads a decade of hourly data for one location
* OpenMeteoEDA_202306_v001 reads hourly data  
  
### Expansions week of 03-JUL-2023  
* OpenMeteoEDA_202306_v001 compares daily and sum of hourly  
* OpenMeteoEDA_202306_v001 explores precipitation  
* OpenMeteoEDA_202306_v001 explores temperature
* OpenMeteoEDA_202306_v001 explores hour of day for max/min temperature and precipitation
* OpenMeteoEDA_202306_v001 explores wind
* OpenMeteoEDA_202306_v001 explores E/W and N/S wind frequency
* OpenMeteoEDA_202306_v001 explores dominant wind direction  
  
### Expansions week of 10-JUL-2023  
* OpenMeteoEDA_202306_v001 explores WMO weather codes
* OpenMeteoEDA_202306_v001 explores shortwave radiation  
* OpenMeteoEDA_202306_v001 explores evapotranspiration  
* OpenMeteoEDA_202306_v001 explores cloud cover  
* OpenMeteoEDA_202306_v001 explores cloud cover max/min
* OpenMeteoEDA_202306_v001 explores MSL and surface pressure
* OpenMeteoEDA_202306_v001 explores MSL and surface pressure max/min  
  
### Expansions week of 17-JUL-2023  
* OpenMeteoEDA_202306_v001 explores soil temperature
* OpenMeteoEDA_202306_v001 explores soil temperature max/min
* OpenMeteoEDA_202306_v001 explores soil moisture  
* OpenMeteoEDA_202306_v001 explores soil moisture max/min
* OpenMeteoEDA_202306_v001 explores predictive power of hourly temperature on month  
* OpenMeteoEDA_202306_v001 function simpleOneVarPredict() written
* OpenMeteoEDA_202306_v001 metrics scored by lift in predicting month  
  
### Expansions week of 24-JUL-2023  
* OpenMeteoEDA_202306_v001 metrics scored by lift in predicting hour of day
* OpenMeteoEDA_202306_v001 explores predictive power of random variable
* OpenMeteoEDA_202306_v001 function simpleOneVarPredict() includes test-train
* OpenMeteoEDA_202306_v001 function simpleOneVarFit() written
* OpenMeteoEDA_202306_v001 function simpleOneVarMapper() written
* OpenMeteoEDA_202306_v001 function simpleOneVarApplyMapper() written
* OpenMeteoEDA_202306_v001 function simpleOneVarConfusionData() written  
  
### Expansions week of 31-JUL-2023  
* OpenMeteoEDA_202306_v001 function simpleOneVarConfusionReport() written
* OpenMeteoEDA_202306_v001 chains simpleOneVar() functions
* OpenMeteoEDA_202306_v001 function simpleOneVarChain() written
* OpenMeteoEDA_202306_v001 simpleOneVarConfusionReport() updated to optionally return data
* OpenMeteoEDA_202306_v001 simpleOneVarChain() updated to optionally return data
* OpenMeteoEDA_202306_v001 simpleOneVarChain() run with train-test data
* OpenMeteoEDA_202306_v001 function simpleOneVarTrainTest() written  
  
### Expansions week of 07-AUG-2023  
* OpenMeteoEDA_202306_v001 runs simpleOneVarTrainTest() on each predictor vs. month
* OpenMeteoEDA_202306_v001 plots lift of each predictor vs. month
* OpenMeteoEDA_202306_v001 runs simpleOneVarTrainTest() on each predictor vs. hour  
* OpenMeteoEDA_202306_v001 plots lift of each predictor vs. hour
* OpenMeteoEDA_202306_v001 plots creates variables for season and night-day
* OpenMeteoEDA_202306_v001 runs simpleOneVarTrainTest() on each predictor vs. season
* OpenMeteoEDA_202306_v001 plots lift of each predictor vs. season  
  
### Expansions week of 14-AUG-2023  
* OpenMeteoEDA_202306_v001 runs simpleOneVarTrainTest() on each predictor vs. night-day
* OpenMeteoEDA_202306_v001 plots lift of each predictor vs. night-day
* OpenMeteoEDA_202306_v001 plots lift of each predictor on season vs. night-day
* OpenMeteoEDA_202306_v001 runs simpleOneVarTrainTest() on each predictor vs. night-day-season
* OpenMeteoEDA_202306_v001 plots lift of each predictor vs. night-day-season
* OpenMeteoEDA_202306_v001 assesses best predictor vs. night-day-season
* OpenMeteoEDA_202306_v001 runs k-means with 2 clusters  
  
### Expansions week of 21-AUG-2023  
* OpenMeteoEDA_202306_v001 assesses k-means with 2 clusters
* OpenMeteoEDA_202306_v001 function runKMeans() written
* OpenMeteoEDA_202306_v001 function plotClusterMeans() written
* OpenMeteoEDA_202306_v001 function plotClusterPct() written
* OpenMeteoEDA_202306_v001 runKMeans() updated to optionally run cluster plots
* OpenMeteoEDA_202306_v001 explores k-means with 2 clusters
* OpenMeteoEDA_202306_v001 explores sum-squares for 1-3 clusters  
  
### Expansions week of 28-AUG-2023  
* OpenMeteoEDA_202306_v001 saves k-means data for 1-15 clusters
* OpenMeteoEDA_202306_v001 plots sum-squares for 1-15 clusters
* OpenMeteoEDA_202306_v001 runKMeans() updated to plot existing cluster objects
* OpenMeteoEDA_202306_v001 assignKMeans() writtem to assign points to nearest centroid
* OpenMeteoEDA_202306_v001 explores k-means with 4 clusters
* OpenMeteoEDA_202306_v001 explores k-means with 5 clusters
* OpenMeteoEDA_202306_v001 explores PCA and variance explained
  
### Expansions week of 04-SEP-2023  
* OpenMeteoEDA_202306_v001 explores simple random forest
* OpenMeteoEDA_202306_v001 uses holdout year with random forest
* OpenMeteoEDA_202306_v001 explores random forest with 4 highest-importance variables
* OpenMeteoEDA_202306_v001 explores prediction accuracy for month by day of month
* OpenMeteoEDA_202306_v001 explores simple random forest for predicting year
* OpenMeteoEDA_202306_v001 explores random forest with only top-4 variables for predicting year
* OpenMeteoEDA_202306_v001 explores combinations of top-4 variables in training data

### Expansions week of 11-SEP-2023  
* OpenMeteoEDA_202306_v001 explores random forest excluding top-4 variables for predicting year
* OpenMeteoEDA_202306_v001 explores random forest excluding top-4 variables for predicting month
* OpenMeteoEDA_202306_v001 explores random forest excluding top-4 variables for predicting month on holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for temperature
* OpenMeteoEDA_202306_v001 explores random forest regression for temperature with holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for temperature with top-4 variables and holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for temperature excluding top-4 variables and with holdout year
  
### Expansions week of 18-SEP-2023  
* OpenMeteoEDA_202306_v001 explores random forest regression for temperature with variables of importance 2-5 and holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for surface (10m) wind speed
* OpenMeteoEDA_202306_v001 explores random forest regression for surface (10m) wind speed with holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for surface (10m) wind speed excluding top-4 importance variables and with holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression R-squared for surface (10m) wind speed across test/train data and modeled/holdout years
* OpenMeteoEDA_202306_v001 explores box plots for random forest regression for surface (10m) wind speed across test/train data and modeled/holdout years

### Expansions week of 25-SEP-2023  
* OpenMeteoEDA_202306_v001 explores random forest regression for shortwave radiation
* OpenMeteoEDA_202306_v001 explores random forest regression for shortwave radiation with holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression for shortwave radiation excluding top-4 importance variables and with holdout year
* OpenMeteoEDA_202306_v001 explores random forest regression R-squared for shortwave radiation across test/train data and modeled/holdout years
* OpenMeteoEDA_202306_v001 explores box plots for random forest regression for shortwave radiation across test/train data and modeled/holdout years
* OpenMeteoEDA_202306_v002 created from _v001
* OpenMeteoEDA_202306_v002 includes key functions and mapping files

### Expansions week of 02-OCT-2023  
* OpenMeteoEDA_202306_v002 downloads daily and hourly data
* OpenMeteoEDA_202306_v002 reads daily and hourly data
* OpenMeteoEDA_202306_v002 creates percentiles and other explanatory variables in hourly data
* OpenMeteoEDA_202306_v002 creates train-test from hourly data
* OpenMeteoEDA_202306_v002 runs k-means with 1-15 clusters
* OpenMeteoEDA_202306_v002 plots sum-squares for 1-15 clusters
* OpenMeteoEDA_202306_v002 tests assignKMeans()

### Expansions week of 09-OCT-2023  
* OpenMeteoEDA_202306_v002 explores k-means with 4 clusters
* OpenMeteoEDA_202306_v002 explores k-means with 5 clusters
* OpenMeteoEDA_202306_v002 explores PCA and variance explained
* OpenMeteoEDA_202306_v002 explores random forest classification for month
* OpenMeteoEDA_202306_v002 explores random forest classification for month with holdout year
* OpenMeteoEDA_202306_v002 function runSimpleRF() written
* OpenMeteoEDA_202306_v002 function plotRFImportance() written

### Expansions week of 16-OCT-2023  
* OpenMeteoEDA_202306_v002 function predictRF() written
* OpenMeteoEDA_202306_v002 function reportAccuracy() written
* OpenMeteoEDA_202306_v002 function plotConfusion() written
* OpenMeteoEDA_202306_v002 new functions run consecutively
* TCP_202310_v001 created
* TCP_202310_v001 explores suits and ranks
* TCP_202310_v001 ranks hands

### Expansions week of 23-OCT-2023  
* TCP_202310_v001 exclHands() returns hands blocked by set of cards
* TCP_202310_v001 runs EV for example hand
* TCP_202310_v001 function assessHand() written
* TCP_202310_v001 assessHand() run for all 52c3 hands
* TCP_202310_v001 converts results to single row per hand
* TCP_202310_v001 includes optimal decision
* TCP_202310_v001 plots optimal decision by highest two cards

### Expansions week of 30-OCT-2023  
* TCP_202310_v001 plots EV by pair and kicker
* TCP_202310_v001 explores EV by suit distribution
* TCP_202310_v001 assessHand() updated for greater flexibility
* TCP_202310_v001 explores impact of additional excluded card
* TCP_202310_v001 explores overall game EV
* TCP_202310_v001 simulates game
* TCP_202310_v001 simulation results assessed

### Expansions week of 06-NOV-2023  
* TCP_202310_v001 explores theoretical means and standard errors
* TCP_202310_v001 compares theoretical and simulated outcomes
* TCP_202310_v001 explores associations in bet outcomes
* TCP_202310_v001 explores correlation between pQ and main/bonus bet outcomes
* TCP_202310_v001 explores predictive power of pQ and bonus on main
* TCP_202310_v001 explores predictive power on holdout data
* TCP_202310_v001 explores predictive power on known linear relationship

### Expansions week of 13-NOV-2023  
* TCP_202310_v001 explores ECDF of main bet minimum
* TCP_202310_v001 explores ECDF of main bet final
* TCP_202310_v001 getBestMatch() finds closest match in vector x for each element in vector y
* TCP_202310_v001 getSimECDF() written
* TCP_202310_v001 getSimECDF() run for bonus
* TCP_202310_v001 getSimECDF() run for overall
* TCP_202310_v001 explores final vs. minimum for overall

### Expansions week of 20-NOV-2023  
* TCP_202310_v001 finalVsMin() written
* TCP_202310_v001 finalVsMin() run for bonus and main
* TCP_202310_v001 finalVsMin() run for bonus/main vs. overall
* TCP_202310_v001 finalVsMin() updated for better axis labeling
* TCP_202310_v001 further explores overall vs. bonus
* TCP_202310_v001 further explores overall vs. main
* TCP_202310_v001 explores minima for overall vs. bonus

### Expansions week of 27-NOV-2023  
* TCP_202310_v001 calculates first time for hitting minimum and maximum by simulation
* TCP_202310_v001 plots first time for hitting maximum by simulation
* TCP_202310_v001 plots first time for hitting minimum by simulation
* TCP_202310_v001 explores first time for hitting minimum vs. maximum (overall)
* TCP_202310_v001 explores first time for hitting minimum vs. maximum (facetted)
* TCP_202310_v001 creates data for all-time maximum and minimum
* TCP_202310_v001 plots frequency of all-time maximum by hand number

### Expansions week of 04-DEC-2023  
* TCP_202310_v001 plots frequency of all-time minimum by hand number
* TCP_202310_v001 plots frequency of all-time maximum by hand number (faceted)
* TCP_202310_v001 improves plot labels
* TCP_202310_v001 plots frequency of all-time minimum by hand number (faceted)
* TCP_202310_v001 plots likelihood of all-time minimum vs. cumulative at hand 100
* OpenMeteoEDA_202306_v002 new functions run on variable fct_hour
* TCP_202310_v001 boxplots for main cumulative max/min by hand number

### Expansions week of 11-DEC-2023  
* OpenMeteoEDA_202306_v002 reportAccuracy() updated for MSE/R-squared
* OpenMeteoEDA_202306_v002 plotConfusion() updated for continuous variables
* OpenMeteoEDA_202306_v002 runFullRF() updated for continuous variables
* OpenMeteoEDA_202306_v002 runFullRF() tested for categorical variables
* OpenMeteoEDA_202306_v002 runFullRF() tested for continuous variables
* OpenMeteoEDA_202306_v002 runFullRF() run for temperature
* OpenMeteoEDA_202306_v002 plotConfusion() includes optional rounding

### Expansions week of 18-DEC-2023  
* OpenMeteoEDA_202306_v002 runFullRF() includes optional rounding
* OpenMeteoEDA_202306_v002 runFullRF() run for temperature
* OpenMeteoEDA_202306_v002 runFullRF() run for temperature using 1-3 predictors
* OpenMeteoEDA_202306_v002 plotConfusion() includes optional y=x reference line
* OpenMeteoEDA_202306_v002 runFullRF() includes optional y=x reference line
* OpenMeteoEDA_202306_v002 updated runFullRF() run for temperature
* OpenMeteoEDA_202306_v002 updated runFullRF() run for temperature using 1-3 predictors

### Expansions week of 25-DEC-2023  
* OpenMeteoEDA_202306_v002 updated runFullRF() run for rainfall
* OpenMeteoEDA_202306_v002 updated runFullRF() run for month
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil temperature vs. month
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil temperature vs. day of year
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil temperature vs. all but month and day of year
* OpenMeteoEDA_202306_v002 explores predictions for deep soil temperature by month
* OpenMeteoEDA_202306_v002 explores predicted vs. actual for daily mean and sd for deep soil temperature by month

### Expansions week of 01-JAN-2024  
* OpenMeteoEDA_202306_v002 further explores predicted vs. actual for daily mean and sd for deep soil temperature by month
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil moisture vs. month
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil moisture vs. day of year
* OpenMeteoEDA_202306_v002 runFullRF() run for deep soil moisture vs. all but month and day of year
* OpenMeteoEDA_202306_v002 explores predictions for deep soil moisture by month
* OpenMeteoEDA_202306_v002 explores predicted vs. actual for daily mean and sd for deep soil temperature by month
* OpenMeteoEDA_202306_v002 further explores predicted vs. actual for daily mean and sd for deep soil moisture by month

### Expansions week of 08-JAN-2024  
* OpenMeteoEDA_202306_v002 runFullRF() includes option for not plotting
* OpenMeteoEDA_202306_v002 runFullRF() run for each continuous variable vs. month
* OpenMeteoEDA_202306_v002 R-squared on holdout for each continuous variable vs. month
* OpenMeteoEDA_202306_v002 runFullRF() run for each continuous variable vs. day of year
* OpenMeteoEDA_202306_v002 R-squared on holdout for each continuous variable vs. day of year
* OpenMeteoEDA_202306_v002 runFullRF() run for each continuous variable vs. hour of day
* OpenMeteoEDA_202306_v002 R-squared on holdout for each continuous variable vs. hour of day

### Expansions week of 15-JAN-2024  
* OpenMeteoEDA_202306_v002 runFullRF() run for each continuous variable vs. month, day of year, and hour of day
* OpenMeteoEDA_202306_v002 R-squared on holdout for each continuous variable vs. month, day of year, hour of day
* OpenMeteoEDA_202306_v002 R-squared on holdout vs. OOB training for each continuous variable
* OpenMeteoEDA_202306_v002 R-squared on holdout vs. OOB training for best variable vs. all three variables
* OpenMeteoEDA_202306_v002 runFullRF() run for each continuous variable vs. all variables other than self
* OpenMeteoEDA_202306_v002 R-squared on holdout for each continuous variable vs. all variables other than self
* OpenMeteoEDA_202306_v002 cumulative variable importance for top 4 predictors for each continuous variable

### Expansions week of 22-JAN-2024  
* OpenMeteoEDA_202306_v002 plots top 4 predictors for each continuous variable
* OpenMeteoEDA_202306_v002 runFullRF() run for temperature vs. top 4 importance variables
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() written
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() run for temperature
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() updated for rounding and reference line
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() run for temperature
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() updated for automated rounding

### Expansions week of 29-JAN-2024  
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() run for temperature
* OpenMeteoEDA_202306_v002 autoRound() written
* OpenMeteoEDA_202306_v002 plotConfusion() updated for auto-rounding
* OpenMeteoEDA_202306_v002 runFullRF() updated for auto-rounding
* OpenMeteoEDA_202306_v002 runPartialImportanceRF() updated for auto-rounding  
* OpenMeteoEDA_202306_v003 created from _v002
* OpenMeteoEDA_202306_v003 recreates core datasets

### Expansions week of 05-FEB-2024  
* OpenMeteoEDA_202306_v003 splits into test and train
* OpenMeteoEDA_202306_v003 runFullRF() run for month
* OpenMeteoEDA_202306_v003 runFullRF() run for temperature
* OpenMeteoEDA_202306_v003 runFullRF() run for soil temperature
* OpenMeteoEDA_202306_v003 runFullRF() extracts variable importance
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for month with 4 predictors
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for month with varying number of predictors

### Expansions week of 12-FEB-2024  
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for temperature with 4 predictors
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for temperature with varying number of predictors
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for soil temperature with 4 predictors
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for soil temperature with varying number of predictors
* OpenMeteoEDA_202306_v003 runFullRF() run for day of year as integer
* OpenMeteoEDA_202306_v003 runFullRF() run for day of year, rounded to nearest 10, as factor
* OpenMeteoEDA_202306_v003 runFullRF() run for day of year, rounded to nearest 10, as factor, with 4 predictors

### Expansions week of 19-FEB-2024  
* OpenMeteoEDA_202306_v003 runFullRF() run for day of year, rounded to nearest 10, as factor, with varying number of predictors
* OpenMeteoEDA_202306_v003 explores deep soil temperature
* OpenMeteoEDA_202306_v003 explores air temperature and dewpoint
* OpenMeteoEDA_202306_v003 explores deep soil moisture
* OpenMeteoEDA_202306_v003 runFullRF() run for year as factor
* OpenMeteoEDA_202306_v003 runPartialImportanceRF() run for year as factor with varying number of predictors
* OpenMeteoEDA_202306_v003 runFullRF() run for hour as factor

### Expansions week of 26-FEB-2024  
* OpenMeteoEDA_202306_v003 runFullRF() run for hour as factor with 4 predictors
* OpenMeteoEDA_202306_v003 runFullRF() run for hour as factor with varying number of predictors
* OpenMeteoEDA_202306_v003 autoPartialImportance() written
* OpenMeteoEDA_202306_v003 autoPartialImportance() tested on hour as factor
* OpenMeteoEDA_202306_v003 autoPartialImportance() tested on temperature
* OpenMeteoEDA_202306_v003 runFullRF() run for day-night/season
* OpenMeteoEDA_202306_v003 runFullRF() run for day-night/season with 4 predictors

### Expansions week of 04-MAR-2024  
* OpenMeteoEDA_202306_v003 autoPartialImportance() run on day-night/season
* OpenMeteoEDA_202306_v003 runFullRF() run for each standalone predictor for day-night/season
* OpenMeteoEDA_202306_v003 runFullRF() run for best predictor plus each other predictor for day-night/season
* OpenMeteoEDA_202306_v003 runFullRF() run for best two predictors plus each other predictor for day-night/season
* OpenMeteoEDA_202306_v003 runFullRF() run for best three predictors plus each other predictor for day-night/season
* OpenMeteoEDA_202306_v003 plots evolution of accuracy by number of next-best predictors
* OpenMeteoEDA_202306_v003 runNextBestPredictor() written

### Expansions week of 11-MAR-2024  
* OpenMeteoEDA_202306_v003 runNextBestPredictor() tested on categorical variable
* OpenMeteoEDA_202306_v003 runNextBestPredictor() results compared to previous
* OpenMeteoEDA_202306_v003 runNextBestPredictor() tested on continuous variable
* OpenMeteoEDA_202306_v003 getNextBestVar() written
* OpenMeteoEDA_202306_v003 getNextBestVar() run iteratively for 1-3 predictor for temperature
* OpenMeteoEDA_202306_v003 plots R2 for iteratively adding predictors for temperature
* OpenMeteoEDA_202306_v003 example 2 predictors for temperature

### Expansions week of 18-MAR-2024  
* OpenMeteoEDA_202306_v003 explores relationship between temperature, relative humidity, and dewpoint
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on temperature, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for each combination of 2 predictors on temperature, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for select combinations of 2 predictors on temperature, using the full training subset
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on todSeason, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for each combination of 2 predictors on todSeason, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for select combinations of 2 predictors on todSeason, using the full training subset

### Expansions week of 25-MAR-2024  
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on fct_hour, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for each combination of 2 predictors on fct_hour, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores R2 for select combinations of 2 predictors on fct_hour, using the full training subset
* OpenMeteoEDA_202306_v003 explores relationship among hour, month, and shortwave radiation
* OpenMeteoEDA_202306_v003 further explores relationship among hour, month, and shortwave radiation
* OpenMeteoEDA_202306_v003 downloads data for a new city
* OpenMeteoEDA_202306_v003 processes data for a new city

### Expansions week of 01-APR-2024  
* OpenMeteoEDA_202306_v003 uses existing model to predict new city temperature_2m
* OpenMeteoEDA_202306_v003 creates temperature_2m model using original city data with 3 exact predictors
* OpenMeteoEDA_202306_v003 newCityPredict() written
* OpenMeteoEDA_202306_v003 newCityPredict() original city temperature_2m model predicts new city
* OpenMeteoEDA_202306_v003 linear model on original city temperature_2m predicts new city
* OpenMeteoEDA_202306_v003 recreates temperature_2m model using original city data with 3 exact predictors as raw values rather than percentiles
* OpenMeteoEDA_202306_v003 newCityPredict() original city temperature_2m model (raw values) predicts new city

### Expansions week of 08-APR-2024  
* OpenMeteoEDA_202306_v003 compares error for temperature_2m predictions for new city
* OpenMeteoEDA_202306_v003 newCityPredict() original city month model predicts new city
* OpenMeteoEDA_202306_v003 explores accuracy of new city month predictions
* OpenMeteoEDA_202306_v003 further explores accuracy of new city month predictions
* OpenMeteoEDA_202306_v003 explores accuracy of new city month predictions using new city data for training
* OpenMeteoEDA_202306_v003 runFullRF() and newCityPredict() run to predict todSeason for new city
* OpenMeteoEDA_202306_v003 explores accuracy of new city todSeason predictions

### Expansions week of 15-APR-2024  
* OpenMeteoEDA_202306_v003 explores accuracy of new city todSeason predictions using new city data for modeling
* OpenMeteoEDA_202306_v003 runFullRF() and newCityPredict() run to predict deep soil temperature for new city
* OpenMeteoEDA_202306_v003 explores accuracy of new city deep soil temperature predictions
* OpenMeteoEDA_202306_v003 explores accuracy of new city deep soil temperature predictions using new city data for modeling
* OpenMeteoEDA_202306_v003 runFullRF() run for deep soil temperature for old city, without day-of-year and month
* OpenMeteoEDA_202306_v003 explores accuracy of new city deep soil temperature predictions using updated previous city model
* OpenMeteoEDA_202306_v003 further explores accuracy of new city deep soil temperature predictions using updated previous city model

### Expansions week of 22-APR-2024  
* OpenMeteoEDA_202306_v003 compares error for deep soil temperature predictions for new city
* OpenMeteoEDA_202306_v003 downloads data for a third city
* OpenMeteoEDA_202306_v003 processes data for a third city
* OpenMeteoEDA_202306_v003 explores key metric distributions for a third city
* OpenMeteoEDA_202306_v003 explores temperature vs. dewpoint for a third city
* OpenMeteoEDA_202306_v003 linear model on original city temperature_2m predicts third city
* OpenMeteoEDA_202306_v003 random forest model on original city temperature_2m predicts third city

### Expansions week of 29-APR-2024  
* OpenMeteoEDA_202306_v003 plots slope and intercept for temperature_2m ~ dewpoint_2m for each value of relative humidity
* OpenMeteoEDA_202306_v003 explores accuracy of third city month predictions
* OpenMeteoEDA_202306_v003 further explores accuracy of third city month predictions
* OpenMeteoEDA_202306_v003 explores accuracy of third city month predictions using third city data for training
* OpenMeteoEDA_202306_v003 runFullRF() and newCityPredict() run to predict todSeason for third city
* OpenMeteoEDA_202306_v003 explores accuracy of third city todSeason predictions
* OpenMeteoEDA_202306_v003 explores accuracy of third city todSeason predictions using third city data for modeling

### Expansions week of 06-MAY-2024  
* OpenMeteoEDA_202306_v003 integrates three city data to one train and one test file
* OpenMeteoEDA_202306_v003 predicts city based on numeric features
* OpenMeteoEDA_202306_v003 plots deep soil moisture and surface pressure by city
* OpenMeteoEDA_202306_v003 runFullRF() to predict city using only deep soil moisture
* OpenMeteoEDA_202306_v003 runFullRF() to predict city without soil moisture
* OpenMeteoEDA_202306_v003 explores surface pressure vs. MSL pressure by city
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on city, using a smaller training subset

### Expansions week of 13-MAY-2024  
* OpenMeteoEDA_202306_v003 explores accuracy for each combination of 2 predictors on city, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores accuracy for select combinations of 2 predictors on city, using the full training subset
* OpenMeteoEDA_202306_v003 downloads data for a fourth city
* OpenMeteoEDA_202306_v003 processes data for a fourth city
* OpenMeteoEDA_202306_v003 explores key metric distributions for a fourth city
* OpenMeteoEDA_202306_v003 explores temperature vs. dewpoint for a fourth city
* OpenMeteoEDA_202306_v003 applies previous three city model to predict "most similar" for fourth city

### Expansions week of 20-MAY-2024  
* OpenMeteoEDA_202306_v003 existing linear model for temperature_2m predicts fourth city
* OpenMeteoEDA_202306_v003 existing random forest model for temperature_2m predicts fourth city
* OpenMeteoEDA_202306_v003 explores accuracy of fourth city month predictions
* OpenMeteoEDA_202306_v003 further explores accuracy of fourth city month predictions
* OpenMeteoEDA_202306_v003 runFullRF() and newCityPredict() run to predict todSeason for fourth city
* OpenMeteoEDA_202306_v003 explores accuracy of fourth city todSeason predictions
* OpenMeteoEDA_202306_v003 explores accuracy of fourth city todSeason predictions using fourth city data for modeling

### Expansions week of 27-MAY-2024  
* OpenMeteoEDA_202306_v003 integrates four city data to one train and one test file
* OpenMeteoEDA_202306_v003 predicts city based on numeric features
* OpenMeteoEDA_202306_v003 plots deep soil moisture and surface pressure by city
* OpenMeteoEDA_202306_v003 predicts two most similar cities based on numeric features
* OpenMeteoEDA_202306_v003 plots deep soil moisture and deep soil temperature by city
* OpenMeteoEDA_202306_v003 runFullRF() to predict city using only deep soil moisture
* OpenMeteoEDA_202306_v003 runFullRF() to predict city using deep soil moisture and deep soil temperature

### Expansions week of 03-JUN-2024  
* OpenMeteoEDA_202306_v003 runFullRF() to predict city excluding soil moisture and soil temperature
* OpenMeteoEDA_202306_v003 explores surface pressure by city
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on city, using a smaller training subset
* OpenMeteoEDA_202306_v003 explores accuracy for each combination of 2 predictors on city, using a smaller training subset
* OpenMeteoEDA_202306_v003 runs every combination of 2 predictors on city, using a smaller training subset with only the 2 most similar cities
* OpenMeteoEDA_202306_v003 explores accuracy for every combination of 2 predictors on city, using a smaller training subset with only the 2 most similar cities
* OpenMeteoEDA_202306_v003 explores accuracy for select combinations of 2 predictors on city, using the full training subset

### Expansions week of 10-JUN-2024  
* OpenMeteoEDA_202306_v004 created from _v003
* OpenMeteoEDA_202306_v004 copies mapping tables from _v003
* OpenMeteoEDA_202306_v004 formatOpenMeteoJSON() written to load and process saved files
* OpenMeteoEDA_202306_v004 formatOpenMeteoJSON() loads previous daily data
* OpenMeteoEDA_202306_v004 formatOpenMeteoJSON() loads previous hourly data for NYC and LA
* OpenMeteoEDA_202306_v004 formatOpenMeteoJSON() loads previous hourly data for Chicago and Houston
* OpenMeteoEDA_202306_v004 creates integrated all-city test and train data

### Expansions week of 17-JUN-2024  
* OpenMeteoEDA_202306_v004 plots distributions by city of key variables
* OpenMeteoEDA_202306_v004 plots bivariate distributions by city of key variables
* OpenMeteoEDA_202306_v004 runFullRF() to predict city based on numeric features
* OpenMeteoEDA_202306_v004 applies city predictions to new city
* OpenMeteoEDA_202306_v004 runFullRF() to predict four cities based on numeric features
* OpenMeteoEDA_202306_v004 runFullRF() to predict temperature based on two cities
* OpenMeteoEDA_202306_v004 model applied to two holdout cities

### Expansions week of 24-JUN-2024  
* OpenMeteoEDA_202306_v004 runFullRF() updated for option to use existing RF
* OpenMeteoEDA_202306_v004 runFullRF() update tested on existing city data
* OpenMeteoEDA_202306_v004 basic linear model for temperature based on two cities
* OpenMeteoEDA_202306_v004 applies basic linear model for temperature to new city
* OpenMeteoEDA_202306_v004 applies basic linear model for temperature to second new city
* OpenMeteoEDA_202306_v004 explores key linear model predictors by city
* OpenMeteoEDA_202306_v004 downloads data for fifth city

### Expansions week of 01-JUL-2024  
* OpenMeteoEDA_202306_v004 processes data for fifth city
* OpenMeteoEDA_202306_v004 updates integrated all-city test and train data
* OpenMeteoEDA_202306_v004 explores distributions of key variables by city
* OpenMeteoEDA_202306_v004 explores temperature vs. dewpoint by city
* OpenMeteoEDA_202306_v004 applies previous four city models to predict "most similar" for fifth city
* OpenMeteoEDA_202306_v004 applies basic linear model for temperature to fifth city
* OpenMeteoEDA_202306_v004 explores key linear model predictors by city

### Expansions week of 08-JUL-2024  
* OpenMeteoEDA_202306_v004 applies random forest model for temperature to fifth city
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on temperature, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores R-squared for every combination of 2 predictors on temperature, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combination of 2 predictors on temperature, using the full training data
* OpenMeteoEDA_202306_v004 runs best 2 predictors on temperature using NYC, tests on non-NYC
* OpenMeteoEDA_202306_v004 explores dewpoint vs. vapor pressure deficit by city
* OpenMeteoEDA_202306_v004 explores relationships among temperature, dewpoint, relative humidity, and vapor pressure deficit

### Expansions week of 15-JUL-2024  
* OpenMeteoEDA_202306_v004 runs best 2 predictors on temperature using NYC and Las Vegas, tests on all cities
* OpenMeteoEDA_202306_v004 explores temperature vs. dewpoint density by city
* OpenMeteoEDA_202306_v004 explores accuracy of predictions by actual temperature in first non-training city
* OpenMeteoEDA_202306_v004 explores accuracy of predictions by actual temperature in second non-training city
* OpenMeteoEDA_202306_v004 explores accuracy of predictions by actual temperature in third non-training city
* OpenMeteoEDA_202306_v004 explores formula for RH ~ f(T, D)
* OpenMeteoEDA_202306_v004 explores simulated training data using RH ~ f(T, D) and mtry=1

### Expansions week of 22-JUL-2024  
* OpenMeteoEDA_202306_v004 explores weighted simulated training data using RH ~ f(T, D) and mtry=1
* OpenMeteoEDA_202306_v004 explores weighted, expanded simulated training data using RH ~ f(T, D) and mtry=1
* OpenMeteoEDA_202306_v004 explores underlying data behind very high and very low RH observations
* OpenMeteoEDA_202306_v004 uses 0.2 degree precision for T, D training data with mtry=1
* OpenMeteoEDA_202306_v004 uses 0.2 degree precision for T, D training data with mtry=2
* OpenMeteoEDA_202306_v004 predicts RH using f(T, D) with mtry=1
* OpenMeteoEDA_202306_v004 predicts RH using f(T, D) with mtry=2

### Expansions week of 29-JUL-2024  
* OpenMeteoEDA_202306_v004 explores formula for VPD ~ f(T, D)
* OpenMeteoEDA_202306_v004 explores simulated training data using VPD ~ f(T, D) and mtry=1
* OpenMeteoEDA_202306_v004 explores simulated training data using VPD ~ f(T, D) and mtry=2
* OpenMeteoEDA_202306_v004 uses 0.2 degree precision for T, D training data for VPD ~ f(T, D) and mtry=2
* OpenMeteoEDA_202306_v004 predicts VPD using f(T, D) with mtry=2
* OpenMeteoEDA_202306_v004 runFullRF() to predict cloud cover based on all predictors
* OpenMeteoEDA_202306_v004 explores cloud clover and weather code

### Expansions week of 05-AUG-2024  
* OpenMeteoEDA_202306_v004 runFullRF() to predict cloud cover based on weather code
* OpenMeteoEDA_202306_v004 runFullRF() to predict cloud cover based on three cloud cover sub-type predictors
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on cloud cover, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores R-squared for every combination of 2 predictors on cloud cover, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combinations of 3 predictors on cloud cover, using the full training data
* OpenMeteoEDA_202306_v004 runs linear model using 3 cloud cover subtypes as predictors for cloud cover
* OpenMeteoEDA_202306_v004 plots histograms of cloud cover errors by cloudiness of observation

### Expansions week of 12-AUG-2024  
* OpenMeteoEDA_202306_v004 runs random forest model using 3 cloud cover subtypes as predictors for cloud cover
* OpenMeteoEDA_202306_v004 plots histograms of cloud cover errors by cloudiness of observation
* OpenMeteoEDA_202306_v004 explores impact of mtry=1, 2, 3
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for rain
* OpenMeteoEDA_202306_v004 runs linear model using all predictors for rain
* OpenMeteoEDA_202306_v004 runs linear model using best two predictors for rain
* OpenMeteoEDA_202306_v004 runs random forest model using best two predictors for rain

### Expansions week of 19-AUG-2024  
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on rain, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores R-squared for every combination of 2 predictors on rain, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on rain, using the full training data
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for snowfall
* OpenMeteoEDA_202306_v004 runs linear model using all predictors for snowfall
* OpenMeteoEDA_202306_v004 runs linear model using best 2 predictors for snowfall
* OpenMeteoEDA_202306_v004 runs linear model using precipitation and weathercode for snowfall

### Expansions week of 26-AUG-2024  
* OpenMeteoEDA_202306_v004 explores relationships among weathercode, precipitation, and snowfall
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for weathercode
* OpenMeteoEDA_202306_v004 explores relationships among cloud cover, rain, snowfall, and weathercode
* OpenMeteoEDA_202306_v004 runs random forest using cloud cover, rain, snowfall, and precipitation as predictors for weathercode
* OpenMeteoEDA_202306_v004 runs random forest using four predictors for weathercode, with mtry=1 and mtry=4
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on weathercode, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores accuracy for every combination of 2 predictors on weathercode, using a smaller training subset

### Expansions week of 02-SEP-2024  
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on weathercode, using the full training data
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using cloud cover and rain
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using cloud cover and snow
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using rain and snow
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using cloud cover, rain, and snow (mtry=1)
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using cloud cover, rain, and snow (mtry=2)
* OpenMeteoEDA_202306_v004 explores accuracy by precipitation type for predictions of weathercode using cloud cover, rain, and snow (mtry=3)

### Expansions week of 09-SEP-2024  
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for ground wind speed
* OpenMeteoEDA_202306_v004 explores correlations between ground wind speed and wind gusts / high-level wind speed
* OpenMeteoEDA_202306_v004 runs linear model using all predictors for ground level wind speed
* OpenMeteoEDA_202306_v004 runs linear model using best four predictors for ground level wind speed
* OpenMeteoEDA_202306_v004 runs linear model using each of best four predictors standalone for ground level wind speed
* OpenMeteoEDA_202306_v004 runs random forest model using each predictor standalone for ground level wind speed
* OpenMeteoEDA_202306_v004 runs random forest model using only city, month, and day/night for ground level wind speed

### Expansions week of 16-SEP-2024  
* OpenMeteoEDA_202306_v004 runs linear model using only city, month, and day/night for ground level wind speed
* OpenMeteoEDA_202306_v004 runs random forest model excluding wind gusts and high-level wind speed for ground wind speed
* OpenMeteoEDA_202306_v004 runs linear model excluding wind gusts and high-level wind speed for ground wind speed
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on ground wind speed, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on ground wind speed, using the full training data
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for evapotranspiration
* OpenMeteoEDA_202306_v004 runs linear model using all predictors for evapotranspiration

### Expansions week of 23-SEP-2024  
* OpenMeteoEDA_202306_v004 explores correlation between select variables and evapotranspiration
* OpenMeteoEDA_202306_v004 creates correlation heatmap
* OpenMeteoEDA_202306_v004 creates function makeHeatMap()
* OpenMeteoEDA_202306_v004 tests makeHeatMap()
* OpenMeteoEDA_202306_v004 runs random forest model using each predictor standalone for evapotranspiration
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on evapotranspiration, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores R2 for every combination of 2 predictors on evapotranspiration, using a smaller training subset

### Expansions week of 30-SEP-2024  
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on evapotranspiration, using the full training data
* OpenMeteoEDA_202306_v004 runs random forest model using all predictors for relative humidity
* OpenMeteoEDA_202306_v004 runs linear model using all predictors for relative humidity
* OpenMeteoEDA_202306_v004 explores correlation between select variables and relative humidity
* OpenMeteoEDA_202306_v004 explores correlation between select variables and relative humidity, grouped by city
* OpenMeteoEDA_202306_v004 runs random forest model using surface pressure and city for relative humidity
* OpenMeteoEDA_202306_v004 runs linear model using surface pressure and city for relative humidity

### Expansions week of 07-OCT-2024  
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on relative humidity, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores R2 for every combination of 2 predictors on relative humidity, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on relative humidity, using full training data
* OpenMeteoEDA_202306_v004 downloads data for sixth city
* OpenMeteoEDA_202306_v004 processes data for sixth city
* OpenMeteoEDA_202306_v004 updates integrated all-city test and train data
* OpenMeteoEDA_202306_v004 explores distributions of key variables by city

### Expansions week of 14-OCT-2024  
* OpenMeteoEDA_202306_v004 explores temperature vs. dewpoint by city
* OpenMeteoEDA_202306_v004 explores city predictions using rpart
* OpenMeteoEDA_202306_v004 explores single-city prediction using GLM
* OpenMeteoEDA_202306_v004 singleCityGLM() written
* OpenMeteoEDA_202306_v004 singleCityGLM() run for each of six cities
* OpenMeteoEDA_202306_v004 singleCityGLM() deviance calculated for each of six cities
* OpenMeteoEDA_202306_v004 singleCityGLM() accuracy by city assessed using 0.5 threshold

### Expansions week of 21-OCT-2024  
* OpenMeteoEDA_202306_v004 singleCityGLM() overall accuracy assessed using maximum predicted probability
* OpenMeteoEDA_202306_v004 singleCityGLM() models for five cities run to predict sixth city
* OpenMeteoEDA_202306_v004 explores todSeason predictions using rpart
* OpenMeteoEDA_202306_v004 explores todSeason predictions using rpart with only 'hour' and 'doy'
* OpenMeteoEDA_202306_v004 explores todSeason predictions using rpart excluding 'hour' and 'doy'
* OpenMeteoEDA_202306_v004 explores todSeason predictions using rpart excluding 'hour' and 'doy', but with 'src'
* OpenMeteoEDA_202306_v004 explores todSeason predictions using random forest

### Expansions week of 28-OCT-2024  
* OpenMeteoEDA_202306_v004 explores todSeason predictions using random forest with only 'hour' and 'doy'
* OpenMeteoEDA_202306_v004 explores todSeason predictions using random forest excluding 'hour' and 'doy'
* OpenMeteoEDA_202306_v004 explores todSeason predictions using random forest excluding 'hour' and 'doy', but with 'src'
* OpenMeteoEDA_202306_v004 runs every combination of 2 predictors on todSeason, using a smaller training subset
* OpenMeteoEDA_202306_v004 explores accuracy for every combination of 2 predictors on todSeason, using a smaller training subset
* OpenMeteoEDA_202306_v004 runs select combinations of 2 predictors on todSeason, using full training data
* OpenMeteoEDA_202306_v004 comboVarRF() written

### Expansions week of 04-NOV-2024  
* OpenMeteoEDA_202306_v004 comboVarRF() tested on categorical data
* OpenMeteoEDA_202306_v004 comboVarRF() tested on continuous data
* OpenMeteoEDA_202306_v004 comboVarRF() tested on categorical data using smaller training data
* OpenMeteoEDA_202306_v004 comboVarRF() tested on continuous data using smaller training data
* OpenMeteoEDA_202306_v004 mtxToDFComboVar() written
* OpenMeteoEDA_202306_v004 mtxToDFComboVar() tested on existing matrix
* OpenMeteoEDA_202306_v004 accComboVarRF() written

### Expansions week of 11-NOV-2024  
* OpenMeteoEDA_202306_v004 accComboVarRF() updated for variable exclusions
* OpenMeteoEDA_202306_v004 accComboVarRF() tested
* OpenMeteoEDA_202306_v004 comboVarRF() full process tested for all 2-variable combinations on smaller training data
* OpenMeteoEDA_202306_v004 comboVarRF() full process tested for select 2-variable combinations on full training data
* OpenMeteoEDA_202306_v004 downloads data for seventh city
* OpenMeteoEDA_202306_v004 processes data for seventh city
* OpenMeteoEDA_202306_v004 updates integrated all-city test and train data

### Expansions week of 18-NOV-2024  
* OpenMeteoEDA_202306_v004 explores distributions of key variables by city
* OpenMeteoEDA_202306_v004 explores temperature vs. dewpoint by city
* OpenMeteoEDA_202306_v004 explores city predictions using rpart
* OpenMeteoEDA_202306_v004 singleCityGLM() run for each of seven cities
* OpenMeteoEDA_202306_v004 singleCityGLM() deviance calculated for each of seven cities
* OpenMeteoEDA_202306_v004 singleCityGLM() accuracy by city assessed using 0.5 threshold
* OpenMeteoEDA_202306_v004 singleCityGLM() accuracy by city assessed using maximum predicted probability

### Expansions week of 25-NOV-2024  
* OpenMeteoEDA_202306_v004 singleCityGLM() models for six cities used to predict seventh city
* OpenMeteo_Functions_202411_v001.R created
* Generic_Added_Utility_Functions_202105_v001.R functions updated  
* SimpleOneVar_Functions_202411_v001.R created
* Generic_Analysis_Functions_202411_v001.R updated
* OpenMeteo_NextBest_202411_v001.R created
* OpenMeteo_Functions_202411_v001.R updated

### Expansions week of 02-DEC-2024  
* OpenMeteoEDA_202306_v005 created from _v004
* OpenMeteoEDA_202306_v005 sources key functions
* OpenMeteoEDA_202306_v005 copies mapping tables
* OpenMeteoEDA_202306_v005 loads existing dataset
* OpenMeteoEDA_202306_v005 creates correlation heatmap with all cities combined
* OpenMeteoEDA_202306_v005 creates correlation heatmap for a single city
* OpenMeteoEDA_202306_v005 compares a single city correlation to all cities combined correlation

### Expansions week of 09-DEC-2024  
* OpenMeteoEDA_202306_v005 runs correlations for each individual city
* OpenMeteoEDA_202306_v005 compares correlations for all city vs. aggregate of individual cities
* OpenMeteoEDA_202306_v005 creates boxplots of delta (all city vs. individual) by metric
* OpenMeteoEDA_202306_v005 explores example large difference in correlation
* OpenMeteoEDA_202306_v005 tmpSmoothPlot() written
* OpenMeteoEDA_202306_v005 tmpSmoothPlot() tested
* OpenMeteoEDA_202306_v005 tmpSmoothPlot() updated for rounding

### Expansions week of 16-DEC-2024  
* OpenMeteoEDA_202306_v005 tmpSmoothPlot() rounding tested
* OpenMeteoEDA_202306_v005 explores predictions for surface pressure ~ dewpoint
* OpenMeteoEDA_202306_v005 explores predictions for surface pressure ~ dewpoint, controlling for city
* OpenMeteoEDA_202306_v005 downloads daily data for a new city
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types
* OpenMeteoEDA_202306_v005 plots select continuous variables by month

### Expansions week of 23-DEC-2024  
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature

### Expansions week of 30-DEC-2024  
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year

### Expansions week of 06-JAN-2025  
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount by decade
* OpenMeteoEDA_202306_v005 explores precipitation trend break in 2017
* OpenMeteoEDA_202306_v005 explores pre-2017 precipitation by month
* OpenMeteoEDA_202306_v005 explores post-2017 precipitation by month

### Expansions week of 13-JAN-2025  
* OpenMeteoEDA_202306_v005 explores pre/post-2017 precipitation volume by month on same plot
* OpenMeteoEDA_202306_v005 explores pre/post-2017 days of precipitation by month on same plot
* OpenMeteoEDA_202306_v005 explores pre/post-2017 mean/median precipitation (on days with precipitation > 0) by month on same plot
* OpenMeteoEDA_202306_v005 explores pre/post-2017 maximum 3-day precipitation by year on same plot
* OpenMeteoEDA_202306_v005 downloads daily data for a new city
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types

### Expansions week of 20-JAN-2025  
* OpenMeteoEDA_202306_v005 plots select continuous variables by month
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year
* OpenMeteoEDA_202306_v005 further explores wind direction by year
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month

### Expansions week of 27-JAN-2025  
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month

### Expansions week of 03-FEB-2025  
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount by decade
* OpenMeteoEDA_202306_v005 downloads daily data for a new city

### Expansions week of 10-FEB-2025  
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types
* OpenMeteoEDA_202306_v005 plots select continuous variables by month
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month

### Expansions week of 17-FEB-2025  
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month
* OpenMeteoEDA_202306_v005 boxplot for snowfall by month
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month

### Expansions week of 24-FEB-2025  
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount

### Expansions week of 03-MAR-2025  
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount by decade
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year, for three cities
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year, for three cities
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year, for three cities
* OpenMeteoEDA_202306_v005 explores cumulative percent of total precipitation by daily precipitation amount, for three cities
* OpenMeteoEDA_202306_v005 explores frequency of precipitation by change in temperature
* OpenMeteoEDA_202306_v005 explores frequency of precipitation by change in temperature, facetted by month

### Expansions week of 10-MAR-2025  
* OpenMeteoEDA_202306_v005 downloads daily data for a new city
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types
* OpenMeteoEDA_202306_v005 plots select continuous variables by month
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year

### Expansions week of 17-MAR-2025  
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month

### Expansions week of 24-MAR-2025  
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 downloads daily data for a new city

### Expansions week of 31-MAR-2025  
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types
* OpenMeteoEDA_202306_v005 plots select continuous variables by month
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month

### Expansions week of 07-APR-2025  
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month
* OpenMeteoEDA_202306_v005 boxplot for snowfall by month
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month

### Expansions week of 14-APR-2025  
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 downloads daily data for a new city

### Expansions week of 21-APR-2025  
* OpenMeteoEDA_202306_v005 loads daily data for a new city
* OpenMeteoEDA_202306_v005 converts variables to proper types
* OpenMeteoEDA_202306_v005 plots select continuous variables by month
* OpenMeteoEDA_202306_v005 plots select categorical variables by month
* OpenMeteoEDA_202306_v005 plots select continuous variables by year
* OpenMeteoEDA_202306_v005 plots select categorical variables by year
* OpenMeteoEDA_202306_v005 boxplot for windspeed by month

### Expansions week of 28-APR-2025  
* OpenMeteoEDA_202306_v005 boxplot for precipitation by month
* OpenMeteoEDA_202306_v005 boxplot for temperature by month
* OpenMeteoEDA_202306_v005 ACF/PACF for temperature
* OpenMeteoEDA_202306_v005 ACF/PACF for precipitation
* OpenMeteoEDA_202306_v005 ACF/PACF for wind speed
* OpenMeteoEDA_202306_v005 boxplot for daily temperature change by month
* OpenMeteoEDA_202306_v005 boxplot for daily wind speed change by month

### Expansions week of 05-MAY-2025  
* OpenMeteoEDA_202306_v005 boxplot for daily precipitation change by month
* OpenMeteoEDA_202306_v005 rolling 21-day means by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day standard deviation by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SD by metric and day of year
* OpenMeteoEDA_202306_v005 rolling 21-day means +/- 1 SEM by metric and day of year
* OpenMeteoEDA_202306_v005 helperNewCityDailyDownload() written
* OpenMeteoEDA_202306_v005 helperNewCityDailyDownload() run for a new city

### Expansions week of 12-MAY-2025  
* OpenMeteoEDA_202306_v005 createDailyDF() written
* OpenMeteoEDA_202306_v005 createDailyDF() run for a new city
* OpenMeteoEDA_202306_v005 plotContVarMean() written
* OpenMeteoEDA_202306_v005 plotContVarMean() run for a new city
* OpenMeteoEDA_202306_v005 plotCatVarMean() written
* OpenMeteoEDA_202306_v005 plotCatVarMean() run for a new city
* OpenMeteoEDA_202306_v005 omCreateBoxPlot() written

### Expansions week of 19-MAY-2025  
* OpenMeteoEDA_202306_v005 omCreateBoxPlot() run for a new city
* OpenMeteoEDA_202306_v005 omACFPACF() written
* OpenMeteoEDA_202306_v005 omACFPACF() run for a new city
* OpenMeteoEDA_202306_v005 omCreateBoxPlot() updated for lagged variable option
* OpenMeteoEDA_202306_v005 omCreateBoxPlot() with one-day lag run for a new city
* OpenMeteoEDA_202306_v005 omDailyMeanSD() written
* OpenMeteoEDA_202306_v005 omDailyMeanSD() run for a new city

### Expansions week of 26-MAY-2025  
* OpenMeteoEDA_202306_v005 functions run in combination for a new city
* OpenMeteoEDA_202306_v005 omRunAllSteps() written
* OpenMeteoEDA_202306_v005 omRunAllSteps() modified for increased modularity
* OpenMeteoEDA_202306_v005 omRunAllSteps() tested for file loading only
* OpenMeteoEDA_202306_v005 omRunAllSteps() tested for plots on existing file
* OpenMeteoEDA_202306_v005 omRunAllSteps() tested for downloading new file only
* OpenMeteoEDA_202306_v005 omRunAllSteps() tested for integrating data across cities

### Expansions week of 02-JUN-2025  
* OpenMeteoEDA_202306_v005 plots average max temperature by day of year by city
* OpenMeteoEDA_202306_v005 plots average precipitation by day of year by city
* OpenMeteoEDA_202306_v005 plots average wind speed by day of year by city
* OpenMeteoEDA_202306_v005 omMultiCityCont() written
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for solar radiation
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for evapotranspiration
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for snowfall

### Expansions week of 09-JUN-2025  
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for apparent temperature
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for daily max-min temperature spread
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for delta daily mean temperature
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for wind gusts
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for sunrise
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for sunset
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for daylight length

### Expansions week of 16-JUN-2025  
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for delta daily daylight length
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for delta daily sunrise
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for delta daily sunset
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for solar noon
* OpenMeteoEDA_202306_v005 omMultiCityCont() tested for delta daily solar noon
* OpenMeteoEDA_202306_v005 explores dominant wind direction by city
* OpenMeteoEDA_202306_v005 explores dominant wind direction by month

### Expansions week of 23-JUN-2025  
* OpenMeteoEDA_202306_v005 converts dominant wind exploration to ratios from absolute counts
* OpenMeteoEDA_202306_v005 explores dominant wind direction for a single city by month
* OpenMeteoEDA_202306_v005 explores dominant wind direction for a single month by city
* OpenMeteoEDA_202306_v005 calculates distance metric for dominant wind direction by city
* OpenMeteoEDA_202306_v005 calculates distance metric for dominant wind direction by month
* OpenMeteoEDA_202306_v005 calculates distance metric for dominant wind direction by month-city
* OpenMeteoEDA_202306_v005 explores dominant wind direction for select city-month

### Expansions week of 30-JUN-2025  
* OpenMeteoEDA_202306_v005 further explores dominant wind direction for select city-month
* OpenMeteoEDA_202306_v005 calculates distance metric for daily WMO weather code by city
* OpenMeteoEDA_202306_v005 calculates distance metric for daily WMO weather code by month
* OpenMeteoEDA_202306_v005 calculates distance metric for daily WMO weather code by month-city
* OpenMeteoEDA_202306_v005 explores dominant WMO weather code for select city-month
* OpenMeteoEDA_202306_v005 further explores dominant WMO weather code for select city-month
* OpenMeteoEDA_202306_v005 sources additional functions

### Expansions week of 07-JUL-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric variables
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict city based on numeric variables
* OpenMeteoEDA_202306_v005 runs random forest to predict city based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict maximum temperature based on numeric variables
* OpenMeteoEDA_202306_v005 runs random forest to predict maximum temperature based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict maximum temperature excluding temperature variables as predictors

### Expansions week of 14-JUL-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict maximum temperature excluding temperature variables as predictors, but with city and month
* OpenMeteoEDA_202306_v005 runs kmeans with 2 centers based on numeric variables
* OpenMeteoEDA_202306_v005 runs kmeans with 3 centers based on numeric variables
* OpenMeteoEDA_202306_v005 runs kmeans with 4 centers based on numeric variables
* OpenMeteoEDA_202306_v005 runs kmeans with 5 centers based on numeric variables
* OpenMeteoEDA_202306_v005 runs kmeans with 6 centers based on numeric variables
* OpenMeteoEDA_202306_v005 runs PCA based on numeric variables

### Expansions week of 21-JUL-2025  
* OpenMeteoEDA_202306_v005 assesses loadings of first 3 components
* OpenMeteoEDA_202306_v005 explores correlations among numeric variables
* OpenMeteoEDA_202306_v005 assesses loadings of first 4 components
* OpenMeteoEDA_202306_v005 loads previously downloaded daily data for a new city
* OpenMeteoEDA_202306_v005 predicts city for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model, modified to use most similar city

### Expansions week of 28-JUL-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables, focused on 3 similar cities
* OpenMeteoEDA_202306_v005 runs random forest to predict temperature based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 loads previously downloaded daily data for a new city
* OpenMeteoEDA_202306_v005 predicts city for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model, modified to use most similar city

### Expansions week of 04-AUG-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict city based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict temperature based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 loads previously downloaded daily data for a new city
* OpenMeteoEDA_202306_v005 predicts city for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model, modified to use most similar city

### Expansions week of 11-AUG-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict city based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict temperature based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 loads previously downloaded daily data for a new city
* OpenMeteoEDA_202306_v005 predicts city for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model
* OpenMeteoEDA_202306_v005 predicts temperature for new data based on existing RF model, modified to use most similar city

### Expansions week of 18-AUG-2025  
* OpenMeteoEDA_202306_v005 runs random forest to predict city based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict month based on numeric and factorial variables
* OpenMeteoEDA_202306_v005 runs random forest to predict temperature based on numeric and factorial variables
* OpenMeteo_Functions_202411_v001.R updated with functions written in OpenMeteoEDA_202306_v005
* Generic_Analysis_Functions_202411_v001.R updated with functions written in OpenMeteoEDA_202306_v005
* OpenMeteoEDA_202306_v006 created from _v005
* OpenMeteoEDA_202306_v006 sources key functions

### Expansions week of 25-AUG-2025  
* OpenMeteoEDA_202306_v006 copies mapping tables
* OpenMeteoEDA_202306_v006 loads existing hourly dataset
* OpenMeteoEDA_202306_v006 creates daily dataset from existing files
* OpenMeteoEDA_202306_v006 aligns city names between daily and hourly data
* OpenMeteoEDA_202306_v006 compares maximum temperature between daily and hourly data
* OpenMeteoEDA_202306_v006 explores differences in maximum temperature between daily and hourly data
* OpenMeteoEDA_202306_v006 further explores differences in maximum temperature between daily and hourly data

### Expansions week of 01-SEP-2025  
* OpenMeteoEDA_202306_v006 continues exploring differences in maximum temperature between daily and hourly data
* OpenMeteoEDA_202306_v006 explores time zone impact on differences in maximum temperature between daily and hourly data
* OpenMeteoEDA_202306_v006 explores differences in precipitation between daily and hourly data
* OpenMeteoEDA_202306_v006 explores time zone impact on differences in precipitation between daily and hourly data
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() written to automate comparisons
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() updated for greater flexibility
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() tested on maximum temperature

### Expansions week of 08-SEP-2025  
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() tested on apparent temperature
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() tested on precipitation and snowfall
* OpenMeteoEDA_202306_v006 tmpDailyVsHourly() tested on precipitation hours
* OpenMeteoEDA_202306_v006 explores dewpoint estimates from hourly data
* OpenMeteoEDA_202306_v006 calculates dewpoint mean, max, min from hourly data
* OpenMeteoEDA_202306_v006 explores average dewpoint by city and year
* OpenMeteoEDA_202306_v006 explores average dewpoint by city and month

### Expansions week of 15-SEP-2025  
* OpenMeteoEDA_202306_v006 explores average dewpoint by city and day of year
* OpenMeteoEDA_202306_v006 merges dewpoint into daily data
* OpenMeteoEDA_202306_v006 explores apparent temperature vs. temperature
* OpenMeteoEDA_202306_v006 explores apparent temperature vs. dewpoint
* OpenMeteoEDA_202306_v006 explores temperature vs. dewpoint
* OpenMeteoEDA_202306_v006 explores temperature vs. dewpoint by apparent temperature
* OpenMeteoEDA_202306_v006 runs single-varable linear model for apparent temperature vs. each of temperature and dewpoint

### Expansions week of 22-SEP-2025  
* OpenMeteoEDA_202306_v006 runs linear model for apparent temperature vs. temperature and dewpoint
* OpenMeteoEDA_202306_v006 runs linear model for apparent temperature vs. city, temperature, and dewpoint
* OpenMeteoEDA_202306_v006 explores dewpoint extremes by city and month
* OpenMeteoEDA_202306_v006 cumulative days per year with high dewpoint by city
* OpenMeteoEDA_202306_v006 cumulative days per year with low dewpoint by city
* OpenMeteoEDA_202306_v006 days per month with high dewpoint by city
* OpenMeteoEDA_202306_v006 days per month with low dewpoint by city

### Expansions week of 29-SEP-2025  
* OpenMeteoEDA_202306_v006 proportion of days per month with high dewpoint by city
* OpenMeteoEDA_202306_v006 proportion of days per month with low dewpoint by city
* OpenMeteoEDA_202306_v006 explores ACF for dewpoint for a single city
* OpenMeteoEDA_202306_v006 calculates ACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 creates tibble of ACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 plots ACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 explores PACF for dewpoint for a single city

### Expansions week of 06-OCT-2025  
* OpenMeteoEDA_202306_v006 calculates PACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 creates tibble of PACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 plots PACF for dewpoint for each city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for dewpoint by city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for dewpoint by city
* OpenMeteoEDA_202306_v006 corrects date sorting for ARIMA(1, 0, 0) for dewpoint by city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for dewpoint by city

### Expansions week of 13-OCT-2025  
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for dewpoint by city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for dewpoint by city
* OpenMeteoEDA_202306_v006 runs auto.arima() for dewpoint for a single city
* OpenMeteoEDA_202306_v006 runs auto.arima() for dewpoint for all cities
* OpenMeteoEDA_202306_v006 pulls optimal p, d, q for dewpoint for all cities
* OpenMeteoEDA_202306_v006 explores sigma**2 FOR optimal p, d, q for dewpoint for all cities
* OpenMeteoEDA_202306_v006 caluclates long-term rolling 21-day mean dewpoint by day of year and city

### Expansions week of 20-OCT-2025  
* OpenMeteoEDA_202306_v006 calculates daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for a single city

### Expansions week of 27-OCT-2025  
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 plots sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 runs auto.arima() for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 pulls auto.arima() parameters for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 plots parameters for daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 plots parameters for daily dewpoint, baseline and vs. long-term rolling 21-day mean dewpoint by day of year and city
* OpenMeteoEDA_202306_v006 plots current vs. next daily dewpoint vs. long-term rolling 21-day mean dewpoint by day of year and city

### Expansions week of 03-NOV-2025  
* OpenMeteoEDA_202306_v006 calculates daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 plots current vs. next daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city

### Expansions week of 10-NOV-2025  
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 plots sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 runs auto.arima() for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 pulls auto.arima() parameters for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily temperature vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily temperature, baseline and vs. long-term rolling 21-day mean temperature by day of year and city
* OpenMeteoEDA_202306_v006 calculates daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city

### Expansions week of 17-NOV-2025  
* OpenMeteoEDA_202306_v006 plots current vs. next daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for all cities

### Expansions week of 24-NOV-2025  
* OpenMeteoEDA_202306_v006 plots sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 runs auto.arima() for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 pulls auto.arima() parameters for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily maximum wind speed vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily maximum wind speed, baseline and vs. long-term rolling 21-day mean of maximum wind speed by day of year and city
* OpenMeteoEDA_202306_v006 calculates daily precipitation vs. long-term rolling 21-day mean precipitation by day of year and city
* OpenMeteoEDA_202306_v006 plots current vs. next daily precipitation vs. long-term rolling 21-day mean of precipitation by day of year and city

### Expansions week of 01-DEC-2025  
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for daily precipitation vs. long-term rolling 21-day mean of daily precipitation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for daily precipitation vs. long-term rolling 21-day mean of daily precipitation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for daily precipitation vs. long-term rolling 21-day mean of daily precipitation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for daily precipitation vs. long-term rolling 21-day mean of daily precipitation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for daily precipitation vs. long-term rolling 21-day mean of daily precipitation by day of year and city
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 plots sigma-squared for ARIMA models for all cities

### Expansions week of 08-DEC-2025  
* OpenMeteoEDA_202306_v006 runs auto.arima() for daily precipitation vs. long-term rolling 21-day mean precipitation by day of year and city
* OpenMeteoEDA_202306_v006 pulls auto.arima() parameters for daily precipitation vs. long-term rolling 21-day mean precipitation by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily precipitation vs. long-term rolling 21-day mean of precipitation by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily precipitation, baseline and vs. long-term rolling 21-day mean of precipitation by day of year and city
* OpenMeteoEDA_202306_v006 calculates daily shortwave radiation vs. long-term rolling 21-day mean shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 plots current vs. next daily shortwave radiation vs. long-term rolling 21-day mean of shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 0) for daily shortwave radiationb vs. long-term rolling 21-day mean of daily shortwave radiation by day of year and city

### Expansions week of 15-DEC-2025  
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 0) for daily shortwave radiationb vs. long-term rolling 21-day mean of daily shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(0, 0, 1) for daily shortwave radiationb vs. long-term rolling 21-day mean of daily shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(1, 0, 1) for daily shortwave radiationb vs. long-term rolling 21-day mean of daily shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 runs ARIMA(2, 0, 0) for daily shortwave radiationb vs. long-term rolling 21-day mean of daily shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 compiles sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 plots sigma-squared for ARIMA models for all cities
* OpenMeteoEDA_202306_v006 runs auto.arima() for daily shortwave radiation vs. long-term rolling 21-day mean shortwave radiation by day of year and city

### Expansions week of 22-DEC-2025  
* OpenMeteoEDA_202306_v006 pulls auto.arima() parameters for daily shortwave radiation vs. long-term rolling 21-day mean shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily shortwave radiation vs. long-term rolling 21-day mean of shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 plots sigma-squared by model for daily shortwave radiation, baseline and vs. long-term rolling 21-day mean of shortwave radiation by day of year and city
* OpenMeteoEDA_202306_v006 creates tibble of ACF for shortwave radiation for each city
* OpenMeteoEDA_202306_v006 plots ACF for shortwave radiation for each city
* OpenMeteoEDA_202306_v006 creates tibble of PACF for shortwave radiation for each city
* OpenMeteoEDA_202306_v006 plots PACF for shortwave radiation for each city

### Expansions week of 29-DEC-2025  
* OpenMeteoEDA_202306_v006 creates and plots ACF for seasonally adjusted shortwave radiation for each city
* OpenMeteoEDA_202306_v006 creates and plots PACF for seasonally adjusted shortwave radiation for each city
* OpenMeteoEDA_202306_v006 creates and plots ACF for seasonally adjusted temperature for each city
* OpenMeteoEDA_202306_v006 creates and plots PACF for seasonally adjusted temperature for each city
* OpenMeteoEDA_202306_v006 makeACFPlot() written  
* OpenMeteoEDA_202306_v006 makeACFPlot() updated  
* OpenMeteoEDA_202306_v006 makeACFPlot() tested  

### Expansions week of 05-JAN-2026  
* OpenMeteoEDA_202306_v006 relative ACF for mean temperature by city plotted  
* OpenMeteoEDA_202306_v006 relative PACF for mean temperature by city plotted  
* OpenMeteoEDA_202306_v006 relative ACF for mean dewpoint by city plotted  
* OpenMeteoEDA_202306_v006 relative PACF for mean dewpoint by city plotted  
* OpenMeteoEDA_202306_v006 relative ACF for mean maximum wind speed by city plotted  
* OpenMeteoEDA_202306_v006 relative PACF for mean maximum wind speed by city plotted  
* OpenMeteoEDA_202306_v006 further explores mean maximum wind speed  

### Expansions week of 12-JAN-2026  
* OpenMeteoEDA_202306_v006 further explores mean maximum wind speed by city and year  
* OpenMeteoEDA_202306_v006 further explores mean maximum wind speed by month and year for a single city
* OpenMeteoEDA_202306_v006 further explores mean maximum wind speed by month and year for a second city
* OpenMeteoEDA_202306_v006 explores differences in mean maximum wind speed by month for pre/post-2017  
* OpenMeteoEDA_202306_v006 adds error bars to differences in mean maximum wind speed by month for pre/post-2017  
* OpenMeteoEDA_202306_v006 explores mean maximum wind speed by year, faceted by month, for a single city
* OpenMeteoEDA_202306_v006 explores mean maximum wind speed by year, faceted by month, for a second city

### Expansions week of 19-JAN-2026  
* OpenMeteoEDA_202306_v006 further explores mean temperature by city and year  
* OpenMeteoEDA_202306_v006 tmpMetricByYear() written    
* OpenMeteoEDA_202306_v006 tmpMetricByYear() tested on temperature  
* OpenMeteoEDA_202306_v006 tmpMetricByYear() tested on wind  
* OpenMeteoEDA_202306_v006 tmpMetricByYear() tested on dewpoint  
* OpenMeteoEDA_202306_v006 tmpMetricByYear() tested on precipitation  
* OpenMeteoEDA_202306_v006 tmpMetricByYear() tested on shortwave radiation  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() written    

### Expansions week of 26-JAN-2026  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() tested on temperature  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() tested on wind  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() tested on dewpoint  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() tested on precipitation  
* OpenMeteoEDA_202306_v006 tmpMetricByMonthYear() tested on shortwave radiation  
* OpenMeteoEDA_202306_v006 explores random forest for snowfall  
* OpenMeteoEDA_202306_v006 explores random forest for precipitation  

### Expansions week of 02-FEB-2026  
* OpenMeteoEDA_202306_v006 explores random forest, trained on a single city, for precipitation  
* OpenMeteoEDA_202306_v006 explores random forest, trained on a second city, for precipitation  
* OpenMeteoEDA_202306_v006 explores random forest to predict city  
* OpenMeteoEDA_202306_v006 explores random forest with additional variables to predict city  
* OpenMeteoEDA_202306_v006 further explores random forest with additional variables to predict city  
* OpenMeteoEDA_202306_v006 explores random forest to predict cold vs. warm city  
* OpenMeteoEDA_202306_v006 explores random forest to predict grouped cold vs. individual warm city  

### Expansions week of 09-FEB-2026  
* OpenMeteoEDA_202306_v006 explores random forest to predict cold cities  
* OpenMeteoEDA_202306_v006 explores random forest to predict warm cities  
* OpenMeteoEDA_202306_v006 saves random forest models  
* OpenMeteoEDA_202306_v006 predicts warm vs. cold in the test dataset  
* OpenMeteoEDA_202306_v006 predicts warm grouped vs. cold individually in the test dataset  
* OpenMeteoEDA_202306_v006 predicts cities individually using two-stage process  
* OpenMeteoEDA_202306_v006 compares predictions by model  

### Expansions week of 16-FEB-2026  
* OpenMeteoEDA_202306_v006 re-runs models using same seed and test data  
* OpenMeteoEDA_202306_v006 compares models using same seed and test data  
* OpenMeteoEDA_202306_v006 compares model predictions on test and train data  
* OpenMeteoEDA_202306_v006 explores random forest to predict month  
* OpenMeteoEDA_202306_v006 calculates accuracy of month predictions by city  
* OpenMeteoEDA_202306_v006 plots accuracy by city and month  
* OpenMeteoEDA_202306_v006 explores accuracy by city and month  

### Expansions week of 23-FEB-2026  
* OpenMeteoEDA_202306_v006 explores accuracy for a single city by month  
* OpenMeteoEDA_202306_v006 explores accuracy for a second city by month  
* OpenMeteoEDA_202306_v006 explores highest inaccuracies for predicting month  
* OpenMeteoEDA_202306_v006 explores second-highest inaccuracies for predicting month  
* OpenMeteoEDA_202306_v006 explores third-highest inaccuracies for predicting month  
* OpenMeteoEDA_202306_v006 explores accuracy for predicting season  
* OpenMeteoEDA_202306_v006 further explores accuracy for predicting season  

### Expansions week of 02-MAR-2026  
* OpenMeteoEDA_202306_v006 continues exploring accuracy for predicting season  
* OpenMeteoEDA_202306_v006 explores season predictions for a lower accuracy city  
* OpenMeteoEDA_202306_v006 explores season predictions for a higher accuracy city  
* OpenMeteoEDA_202306_v006 explores season predictions for all cities  
* OpenMeteoEDA_202306_v006 explores season predictions using different season definitions  
* OpenMeteoEDA_202306_v006 explores season predictions using a third season definition  
* OpenMeteoEDA_202306_v006 compares season prediction accuracy vs. season definition  

### Expansions week of 09-MAR-2026  
* OpenMeteoEDA_202306_v006 explores random forest to predict season  
* OpenMeteoEDA_202306_v006 calculates accuracy of season predictions by city  
* OpenMeteoEDA_202306_v006 explores accuracy for a single city by season  
* OpenMeteoEDA_202306_v006 explores accuracy for a second city by season  
* OpenMeteoEDA_202306_v006 explores highest inaccuracies for predicting season  
* OpenMeteoEDA_202306_v006 further explores highest inaccuracies for predicting season  
* OpenMeteoEDA_202306_v006 plots accuracy by month for predicting season  

### Expansions week of 16-MAR-2026  
* OpenMeteoEDA_202306_v006 plots accuracy by city and month for predicting season  
* OpenMeteoEDA_202306_v006 plots season predictions by city and month  
* OpenMeteoEDA_202306_v006 explores random forest to predict season for a single city  
* OpenMeteoEDA_202306_v006 projects random forest to cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 further explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 continues exploring accuracy for cities not in the training data  

### Expansions week of 23-MAR-2026  
* OpenMeteoEDA_202306_v006 explores random forest to predict season for a second city  
* OpenMeteoEDA_202306_v006 projects second random forest to cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 further explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 continues exploring accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy by source and prediction  
* OpenMeteoEDA_202306_v006 combines predictions by source  

### Expansions week of 30-MAR-2026  
* OpenMeteoEDA_202306_v006 explores random forest to predict season for a third city  
* OpenMeteoEDA_202306_v006 projects third random forest to cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 further explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 continues exploring accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy by source and prediction  
* OpenMeteoEDA_202306_v006 explores random forest to predict season for a fourth city  

### Expansions week of 06-APR-2026  
* OpenMeteoEDA_202306_v006 projects fourth random forest to cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 further explores accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 continues exploring accuracy for cities not in the training data  
* OpenMeteoEDA_202306_v006 explores accuracy by source and prediction  
* OpenMeteoEDA_202306_v006 explores most and least accurate predictions  
* OpenMeteoEDA_202306_v006 explores most common source of mispredictions  

### Expansions week of 13-APR-2026  
* OpenMeteoEDA_202306_v006 creates tibble for negative predictive power  
* OpenMeteoEDA_202306_v006 explores negative predictive power  
* OpenMeteoEDA_202306_v006 explores negative predictive power for a single city  
* OpenMeteoEDA_202306_v006 updates associated plots  
* OpenMeteoEDA_202306_v006 explores precision-recall for a single city  
* OpenMeteoEDA_202306_v006 explores precision-recall for all cities  
* OpenMeteoEDA_202306_v006 explores F1 score for all cities  

### Expansions week of 20-APR-2026  
* OpenMeteoEDA_202306_v006 explores accuracy by source, month, and prediction  
* OpenMeteoEDA_202306_v006 creates tibble for accuracy by source, month, and prediction  
* OpenMeteoEDA_202306_v006 explores season accuracy by month for a single city  
* OpenMeteoEDA_202306_v006 explores season accuracy by month for all cities  
* OpenMeteoEDA_202306_v006 plots season accuracy by month for all cities  
* OpenMeteoEDA_202306_v006 creates initial tibble for kmeans  
* OpenMeteoEDA_202306_v006 standardizes predictors for kmeans  

### Expansions week of 27-APR-2026  
* OpenMeteoEDA_202306_v006 plots correlation heatmap for predictors  
* OpenMeteoEDA_202306_v006 runs hierarchical clustering on a subset  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=2)  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=3)  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=4)  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=5)  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=6)  

### Expansions week of 04-MAY-2026  
* OpenMeteoEDA_202306_v006 explores segments with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores city-season by segment with cutree(k=3)  
* OpenMeteoEDA_202306_v006 adds labels to plot  
* OpenMeteoEDA_202306_v006 adds plot with cluster as denominator  
* OpenMeteoEDA_202306_v006 explores city-season by segment with cutree(k=4)  
* OpenMeteoEDA_202306_v006 explores city-season by segment with cutree(k=5)  
* OpenMeteoEDA_202306_v006 explores city-season by segment with cutree(k=6)  

### Expansions week of 11-MAY-2026  
* OpenMeteoEDA_202306_v006 explores city-season by segment with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores temperature by segment with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores precipitation by segment with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores solar metrics by segment with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores dewpoint and length of day by segment with cutree(k=7)  
* OpenMeteoEDA_202306_v006 explores sunrise and sunset by segment with cutree(k=7)  

### Expansions week of 18-MAY-2026  
* OpenMeteoEDA_202306_v006 tmpDistElement() written  
* OpenMeteoEDA_202306_v006 tmpDistElement() tested for 100 elements  
* OpenMeteoEDA_202306_v006 tmpDistElement() tested for training dataset  
* OpenMeteoEDA_202306_v006 tmpDistElement() tested for non-training dataset  
* OpenMeteoEDA_202306_v006 attaches segment of closest data point  
* OpenMeteoEDA_202306_v006 tmpDistElement() tested on randomized non-training data  
* OpenMeteoEDA_202306_v006 attaches segment of closest data point to randomized non-training data  

### Expansions week of 25-MAY-2026  
* OpenMeteoEDA_202306_v006 combines train and test data  
* OpenMeteoEDA_202306_v006 explores train vs. test percentiles for a single segment  
* OpenMeteoEDA_202306_v006 explores train vs. test percentiles for two segments  
* OpenMeteoEDA_202306_v006 explores train vs. test percentiles for an additional two segments  
* OpenMeteoEDA_202306_v006 explores train vs. test percentiles for the final two segments  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=2)  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=3)  

### Expansions week of 01-JUN-2026  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=4)  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=5)  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=6)  
* OpenMeteoEDA_202306_v006 runs kmeans(centers=7)  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=2)  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=3)  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=4)  

### Expansions week of 08-JUN-2026  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=5)  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=6)  
* OpenMeteoEDA_202306_v006 tests assignKMeans(k=7)  
* OpenMeteoEDA_202306_v006 corrects calculations and plots for assignKMeans(k=3)  
* OpenMeteoEDA_202306_v006 corrects calculations and plots for assignKMeans(k=4)  
* OpenMeteoEDA_202306_v006 corrects calculations and plots for assignKMeans(k=5)  
* OpenMeteoEDA_202306_v006 corrects calculations and plots for assignKMeans(k=6)  

### Expansions week of 15-JUN-2026  
* OpenMeteoEDA_202306_v006 corrects calculations and plots for assignKMeans(k=7)  
* OpenMeteoEDA_202306_v006 creates tibble for distance to closest cluster (k=2 thru k=7)  
* OpenMeteoEDA_202306_v006 calculates mean/sd for distance to closest cluster (k=2 thru k=7)  
* OpenMeteoEDA_202306_v006 plots histogram for distance to closest cluster (k=2 thru k=7)  
* OpenMeteoEDA_202306_v006 plots density for distance to closest centroid by cluster (k=2 thru k=7)  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=2)  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=3)  

### Expansions week of 22-JUN-2026  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=4)  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=5)  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=6)  
* OpenMeteoEDA_202306_v006 explores percentiles by centroid (k=7)  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=2)  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=3)  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=4)  

### Expansions week of 29-JUN-2026  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=5)  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=6)  
* OpenMeteoEDA_202306_v006 boxplot for percentiles by cluster (k=7)  
* OpenMeteoEDA_202306_v006 explores cumulative precipitation by year for a single city  
* OpenMeteoEDA_202306_v006 explores percent of cumulative precipitation by year for a single city  
* OpenMeteoEDA_202306_v006 explores cumulative precipitation by year for a second city  
* OpenMeteoEDA_202306_v006 explores percent of cumulative precipitation by year for a second city  

### Expansions week of 06-JUL-2026  
* OpenMeteoEDA_202306_v006 explores cumulative precipitation by year for a third city  
* OpenMeteoEDA_202306_v006 explores percent of cumulative precipitation by year for a third city  
* OpenMeteoEDA_202306_v006 explores cumulative precipitation by year - mean +/- 1 SD by day of year
* OpenMeteoEDA_202306_v006 explores cumulative precipitation for three cities by year - mean +/- 1 SD by day of year
* OpenMeteoEDA_202306_v006 explores cumulative precipitation for all cities by year - mean +/- 1 SD by day of year
* OpenMeteoEDA_202306_v006 explores cumulative precipitation for all cities by year - mean, max, min by day of year
* OpenMeteoEDA_202306_v006 explores precipitation events and volumes by threshold for a single city  

### Expansions week of 13-JUL-2026  
* OpenMeteoEDA_202306_v006 plots precipitation events and volumes by threshold for a single city  
* OpenMeteoEDA_202306_v006 plots precipitation events and volumes by threshold for a second city  
* OpenMeteoEDA_202306_v006 plots precipitation events and volumes by threshold for a third city  
* OpenMeteoEDA_202306_v006 plots precipitation events and volumes by threshold faceted for three cities  
* OpenMeteoEDA_202306_v006 plots precipitation events and volumes by threshold faceted for four cities  
* OpenMeteoEDA_202306_v006 plots density of precipitation per day  
* OpenMeteoEDA_202306_v006 plots density (excluding zero) of precipitation per day  

### Expansions week of 20-JUL-2026  
* OpenMeteoEDA_202306_v006 explores cumulative heating degree days for all cities by year - mean, max, min by day of year  
* OpenMeteoEDA_202306_v006 explores cumulative cooling degree days for all cities by year - mean, max, min by day of year  
* OpenMeteoEDA_202306_v006 explores cumulative total degree days for all cities by year - mean, max, min by day of year  
* OpenMeteoEDA_202306_v006 explores degree days histogram by city  
* OpenMeteoEDA_202306_v006 explores degree days histogram by month  
* OpenMeteoEDA_202306_v006 explores degree days histogram for a single city by month  
* OpenMeteoEDA_202306_v006 explores degree days histogram for a second city by month  

### Expansions week of 27-JUL-2026  
* OpenMeteoEDA_202306_v006 explores degree days histogram for a third city by month  
* OpenMeteoEDA_202306_v006 explores degree days density histogram for a single city by month  
* OpenMeteoEDA_202306_v006 explores degree days density histogram for a second city by month  
* OpenMeteoEDA_202306_v006 explores degree days density histogram for a third city by month  
* OpenMeteoEDA_202306_v006 explores degree days density vs. overall for a single city by month  
* OpenMeteoEDA_202306_v006 explores degree days density vs. overall for a second city by month  
* OpenMeteoEDA_202306_v006 explores degree days density vs. overall for a third city by month  

### Expansions week of 03-AUG-2026  
* OpenMeteoEDA_202306_v006 explores degree days density vs. overall for a fourth city by month  
* OpenMeteoEDA_202306_v006 explores degree days histogram for 7 cities combined by month  
* OpenMeteoEDA_202306_v006 explores degree days histogram for 12 months combined by city  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by year for a single city  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by year for a second city  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by year for a third city  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by day of year for a single city  

### Expansions week of 10-AUG-2026  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by day of year for a second city  
* OpenMeteoEDA_202306_v006 explores cumulative net degree days by day of year for a third city  
* OpenMeteoEDA_202306_v006 explores averages for cumulative net degree days by day of year for a single city  
* OpenMeteoEDA_202306_v006 explores averages for cumulative net degree days by day of year for a second city  
* OpenMeteoEDA_202306_v006 explores averages for cumulative net degree days by day of year for a third city  
* OpenMeteoEDA_202306_v006 explores averages for cumulative net degree days by day of year for all cities  
* OpenMeteoEDA_202306_v006 explores hourly precipitation for a single city  

### Expansions week of 17-AUG-2026  
* OpenMeteoEDA_202306_v006 explores hourly precipitation for a second city  
* OpenMeteoEDA_202306_v006 explores hourly precipitation for a third city  
* OpenMeteoEDA_202306_v006 plots hourly precipitation histogram for a single city  
* OpenMeteoEDA_202306_v006 plots hourly precipitation histogram for a second city  
* OpenMeteoEDA_202306_v006 plots hourly precipitation histogram for a third city  
* OpenMeteoEDA_202306_v006 plots hourly precipitation histogram for all cities  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram for a single city  

### Expansions week of 24-AUG-2026  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram for a second city  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram for a third city  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram for all cities  
* OpenMeteoEDA_202306_v006 updates maximum hourly precipitation by day histogram for a single city  
* OpenMeteoEDA_202306_v006 updates maximum hourly precipitation by day histogram for a second city  
* OpenMeteoEDA_202306_v006 updates maximum hourly precipitation by day histogram for a third city  
* OpenMeteoEDA_202306_v006 updates maximum hourly precipitation by day histogram for all cities  

### Expansions week of 31-AUG-2026  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram by month for a single city  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram by month for a second city  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram by month for a third city  
* OpenMeteoEDA_202306_v006 plots maximum hourly precipitation by day histogram by month for a fourth city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. daily total precipitation histogram for a single city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. daily total precipitation histogram for a second city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. daily total precipitation histogram for a third city  

### Expansions week of 07-SEP-2026  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. daily total precipitation histogram for a fourth city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. daily total precipitation histogram for all cities  
* OpenMeteoEDA_202306_v006 boxplot for daily total vs. maximum hourly precipitation for a single city  
* OpenMeteoEDA_202306_v006 boxplot for daily total vs. maximum hourly precipitation for a second city  
* OpenMeteoEDA_202306_v006 boxplot for daily total vs. maximum hourly precipitation for a third city  
* OpenMeteoEDA_202306_v006 boxplot for daily total vs. maximum hourly precipitation for all cities  
* OpenMeteoEDA_202306_v006 updates boxplot for daily total vs. maximum hourly precipitation for all cities  

### Expansions week of 14-SEP-2026  
* OpenMeteoEDA_202306_v006 boxplot for daily hours vs. maximum hourly precipitation for a single city  
* OpenMeteoEDA_202306_v006 boxplot for daily hours vs. maximum hourly precipitation for a second city  
* OpenMeteoEDA_202306_v006 boxplot for daily hours vs. maximum hourly precipitation for a third city  
* OpenMeteoEDA_202306_v006 boxplot for daily hours vs. maximum hourly precipitation for all cities  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total daily precipitation for a single city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total daily precipitation for a second city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total daily precipitation for a third city  

### Expansions week of 21-SEP-2026  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for a single city  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for a second city  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for a third city  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for a fourth city  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for a fifth city  
* OpenMeteoEDA_202306_v006 updates maximum hourly vs. total daily precipitation for all cities  
* OpenMeteoEDA_202306_v006 further updates maximum hourly vs. total daily precipitation for all cities  

### Expansions week of 28-SEP-2026  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total hours of precipitation for a single city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total hours of precipitation for a second city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total hours of precipitation for a third city  
* OpenMeteoEDA_202306_v006 plots maximum hourly vs. total hours of precipitation for all cities  
* OpenMeteoEDA_202306_v006 plots total daily precipitation vs. hours of precipitation for a single city  
* OpenMeteoEDA_202306_v006 plots total daily precipitation vs. hours of precipitation for a second city  
* OpenMeteoEDA_202306_v006 plots total daily precipitation vs. hours of precipitation for a third city  

### Expansions week of 05-OCT-2026  
* OpenMeteoEDA_202306_v006 plots total daily precipitation vs. hours of precipitation for a fourth city  
* OpenMeteoEDA_202306_v006 plots total daily precipitation vs. hours of precipitation for all cities  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by month for a single city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by month for a second city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by month for a third city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by month for all cities  
* OpenMeteoEDA_202306_v006 further explores maximum daily precipitation buckets by month for all cities  

### Expansions week of 12-OCT-2026  
* OpenMeteoEDA_202306_v006 explores updated maximum daily precipitation buckets by month for all cities  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by year for a single city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by year for a second city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by year for a third city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by year for a fourth city  
* OpenMeteoEDA_202306_v006 explores maximum daily precipitation buckets by year for all cities  
* OpenMeteoEDA_202306_v006 further explores maximum daily precipitation buckets by year for all cities  

### Expansions week of 19-OCT-2026  
* OpenMeteoEDA_202306_v006 explores updated maximum daily precipitation buckets by year for all cities  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a single city  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a second city  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a third city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared for a single city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared for a second city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared for a third city  

### Expansions week of 26-OCT-2026  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a single city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a second city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a third city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a fourth city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a fifth city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a sixth city  
* OpenMeteoEDA_202306_v006 updates plots of contribution to chi-squared for a seventh city  

### Expansions week of 02-NOV-2026  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a single city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a second city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a third city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a fourth city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a fifth city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a sixth city  

### Expansions week of 09-NOV-2026  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (month x bucket) for a seventh city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (year x bucket) for a fourth city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (year x bucket) for a fifth city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (year x bucket) for a sixth city  
* OpenMeteoEDA_202306_v006 plots contribution to chi-squared (year x bucket) for a seventh city  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a fourth city  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a fifth city  

### Expansions week of 16-NOV-2026  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a sixth city  
* OpenMeteoEDA_202306_v006 plots maximum daily precipitation buckets by year for a seventh city  
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.50+ inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.30-0.49 inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.20-0.29 inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.10-0.19 inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.05-0.09 inch)

### Expansions week of 23-NOV-2026  
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.02-0.04 inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.01 inch)
* OpenMeteoEDA_202306_v006 explores frequency of maximum hourly precipitation (0.00 inch)
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a single city  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a second city  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a third city  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a fourth city  

### Expansions week of 30-NOV-2026  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a fifth city  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a sixth city  
* OpenMeteoEDA_202306_v006 explores linear model for maximum precipitation bucket change for a seventh city  
* OpenMeteoEDA_202306_v006 plots hourly dewpoint for a single city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a single city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a single city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a single city  

### Expansions week of 07-DEC-2026  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a second city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a second city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a second city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a third city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a third city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a third city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a fourth city  

### Expansions week of 14-DEC-2026  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a fourth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a fourth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a fifth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a fifth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a fifth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a sixth city  

### Expansions week of 21-DEC-2026  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a sixth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a sixth city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by hour of day for a seventh city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by month for a seventh city  
* OpenMeteoEDA_202306_v006 plots average hourly dewpoint by year for a seventh city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a single city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a second city  

### Expansions week of 28-DEC-2026  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a third city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a fourth city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a fifth city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a sixth city  
* OpenMeteoEDA_202306_v006 plots average dewpoint change by hour and month for a seventh city  
* OpenMeteoEDA_202306_v006 plots dewpoint change (mean +/- 1 SD) by hour of day and month for a single city  

