# Simulation Development Diary


# 11.22 (20:47): Part one panelA
Firstly, I wrote the R code needed for the graph based on the requirements of part one, and then used ai to refine my code. My steps are as follows: Set the model parameters: Use the matrix provided by the teacher. Set the initial conditions: 10 and 100 adult individuals. Deterministic simulation: Run each initial condition once. Random simulation: Run each initial condition 10 times. Successfully, I generated part1_panelA.pdf and part1_panelA_data.RDA. Next, I will start working on panel B.
1. Deterministic population dynamics
- Population size changes in a relatively stable and predictable manner.
- Under the same initial conditions, the population follows the same trajectory of change.
2. Stochastic population dynamics
- There will be significant fluctuations in population size.
- Even if the initial population size is the same, different simulation results may vary.
- The smaller the initial population, the more obvious the impact of random fluctuations usually is.
3. Initial population size
- When the initial population is 10, the random fluctuations are relatively large, and there may even be a significant decrease in population size.
- When the initial population is 100, the fluctuations are relatively small, and the overall situation is more stable.
Therefore, my conclusion is Small populations are more vulnerable to stochastic fluctuations and extinction.

# 11.23（12:00）：Part one panelB
I reorganized the structure of my entire assignment. I created folders named RDA, code, and results, and placed the corresponding files in the respective folders.
I also completed the simulation work for part one, panel B. First, I prepared an R script for the HPC simulation based on the requirements of the problem. Each task used a different random seed. Then, I submitted these tasks to the HPC. The results ran smoothly. Next, I used AI to write an independent R script for merging the simulation results. At step 120, I calculated the extinction probability and generated the charts for Group B. Next, I plan to run the analysis script to check the extinction probability, view the charts, and combine Panels A and B into the required double-panel graph.

# 11.24(23:02) : part one PanelB
I noticed that there were overlapping parts between the graphics and the text in my panel A chart, and there was too much blank space above the chart in panel B, which made it look very unattractive. So I changed the maximum value of the y-axis to make the chart clearer and more understandable. Then I used AI to combine the two charts. Next, I will proceed to further complete the content of part one. Based on the charts and the obtained data, I will analyze and summarize, and then start writing.

# 11.25(15:00) : part one
## Completed Tasks
Since no .e and .o files were uploaded previously, today I submitted 20 PBS array job-generated .o and .e output files.
I checked the log files. The .e files were empty, indicating that no error messages were recorded. I merged the 20 individual .o files into one output log file and the 20 .e files into one error log file.
- `Part1PanelB_combined.o` – Combined standard output log.
- `Part1PanelB_combined.e` – Combined standard error log.
- `part1_submit.pbs` – PBS job submission script.

# 11.26(20:31) : Part one

Combines Panel A and Panel B into a single publication figure and complete the writing for Part One.

## Files
input: plot_figure_AB.R RDA/part1_panelA_data.RDA | Panel A data RDA/part1_hpc_results_1.RDA 20.RDA
output: Figure_AB_combined.pdf

# 11.28(22:50) Part two panelA

Let me clarify at the beginning that there was an error in the date mentioned in the readme yesterday. The actual date is 11.27.
# Part Two: Neutral Model of an Ecological Community

This project uses an individual-based neutral model to simulate changes in species richness within an ecological community.

Panel A compares two initial community structures:
- Maximum initial richness: each individual belongs to a different species.
- Minimum initial richness: all individuals belong to the same species.

The simulation records species richness over time and produces a time-series plot comparing the two initial conditions.

## Requirements

- R

## Parameters

The default simulation parameters are:

- Community size (J): 100 individuals
- Simulation duration (T): 200 generations
- Speciation rate (nu): 0.1

These parameters can be changed at the beginning of the R script.

## How to run

Set the working directory to the project root (Simulation), then run:

R:
source("code/part2_panelA.R")

Alternatively, run the script from the terminal:

bash:
Rscript code/part2_panelA.R


## Outputs

The script generates:

- results/part2_panelA.pdf: species richness time-series plot.
- RDA/part2_panelA_data.RDA: saved simulation data for later use.

I use AI to assist me in writing the required code and the readme.

# 11.29（20:00）： part two panelB
Today I completed Panel B of Part Two. I reused the neutral model functions from Panel A and added functions to calculate species abundance octaves and collect community data at dynamic equilibrium.

The simulation used a burn-in period of 500 generations, followed by 1000 generations of data collection. I calculated the average octave distribution for both initial community conditions and plotted the results as a bar chart.

The mean species richness was 26.250 for maximum initial richness and 26.471 for minimum initial richness. The two average abundance distributions were very similar.


How to run

Set the working directory to the project root, then run:

source("code/part2_panelB.R")

Alternatively, run each script from the terminal:

Rscript code/part2_panelB.R

Outputs

results/part2_panelB.pdf: species abundance distribution.

RDA/part2_panelB_data.RDA: Panel B simulation data.

I use AI to assist me in writing the required code and the readme.

# 12.1（12:09）：part two 
Today, I combined Figure A and Figure B into a two-graph combined chart for the second part. Figure A shows the change of species richness over time under two different initial conditions, while Figure B compares the differences in the average species abundance distribution under the dynamic equilibrium state.

I checked the final PDF file and confirmed that both graphs were displayed correctly. I also prepared the chart description text and explanatory content to interpret the phenomenon of species richness convergence and similar abundance distribution.
Moreover, I found that the PDF file I submitted for part 1 was not correct. I changed it to a PDF file. 
Artificial intelligence was used to assist in organizing the final chart and writing the readme.

# 12.8 part three
Today, I have completed the general topic selection for Part 3. My direction is: "How does habitat loss affect species richness and extinction risk in an individual-based ecological community?" And I was provided with three ideas by the AI.Specifically: 1. How does the number of species in the community change after the reduction of habitat area? 
2. Will the rate of habitat loss affect species extinction? 
3. Do communities with different initial species richness have different resistance capabilities to habitat loss?
Tomorrow, I will continue with Part 3 in the same direction as today.

# 12.9 part three
# Part 3 - Spatial Ecological Model

## Work completed (9 December 2026)

Today, I developed the spatial ecological model for Part 3.

The model includes:
- Initialisation of a spatial community on a two-dimensional grid.
- Local reproduction and dispersal between neighbouring cells.
- Speciation, where offspring can either inherit the parent's species or form a new species.
- Habitat loss under three conditions: no habitat loss, gradual habitat loss and abrupt habitat loss.
- Measurement of species richness, occupied cells and extinction of initial species.

I also updated the model to record the species actually present in the initial community and corrected the model testing functions.

## Testing

The model was tested using a smaller 10 × 10 grid. The tests checked community initialisation, spatial reproduction and habitat removal.

All basic model tests passed. A small gradual habitat-loss simulation was also completed successfully.

## Files

- `code/part3_model.R`: Main spatial model and testing functions.

## Next steps

- Finalise the experimental design.
- Run repeated simulations under different habitat-loss conditions.
- Analyse the results and produce figures for the report.
I use AI to refine the code and write the README.

# 12.10 part three

Today, I completed the main simulations and analysis for Part 3.

I first transferred the project files to the Imperial HPC system and prepared the PBS submission script. I submitted the simulations as an array job with 14 tasks and monitored the jobs until all tasks completed successfully.

The simulation results were saved as separate RDA files and then combined for further analysis. In total, 140 simulations were completed across the seven experimental conditions.

I also analysed the results, focusing on species richness and extinction dynamics under different levels and rates of habitat loss. I produced summary tables and a four-panel figure to compare the different treatments.

## Files and outputs

- `code/part3_model.R`: Main spatial ecological model.
- `code/part3_hpc_run.R`: Script for running simulations on HPC.
- `code/part3_analysis.R`: Analysis of simulation results.
- `code/part3_conceptual_diagram.R`: Script for producing the conceptual diagram.
- `part3_submit.pbs`: PBS script for submitting the simulations.
- `RDA/`: Simulation data and combined results.
- `results/part3_all_summary.csv`: Summary of simulation results.
- `results/part3_all_timeseries.csv`: Time-series data from all simulations.
- `results/part3_analysis_summary.txt`: Summary of statistical analysis.
- `results/part3_conceptual_diagram.pdf`: Conceptual diagram of the model.
- `results/part3_final_figure.pdf`: Final four-panel results figure.
- `results/Part 3.docx`: Part 3 report.

## Next steps

- Check the final report, figures and references.
- Check that the README and development diary are complete.
- Make sure the required code, data and HPC output files are included in the project.

AI was used to help with HPC troubleshooting, code organisation, data analysis and report writing.

# 12.11 final
Today, I reviewed and corrected multiple file references and output settings in the second and third sections.

For the second section, I corrected the source file references in the final chart script. Now the script points to the existing part2_neutral_model.R file instead of the missing Panel A script.

For the third section, I updated the HPC simulation script to save the batch results in the .RDA format, which is consistent with the existing simulation output files. At the same time, I also modified the PBS submission script, removing the redirection of the .log file output, so that PBS can manage the standard output (.o) and error output (.e) files. I also converted the previous part three docx file to a pdf file.

AI Assistance: AI assisted in identifying incorrect file references, reviewed HPC output settings, and checked the organizational structure of the analysis workflow.