This folder contains all of the code and data necessary to replicate the findings in Ratkovic and Eng,
"Finding Jumps in Otherwise Smooth Curves: Identifying Critical Events in Political Processes."

All files are written to be run in R.  The library "gss" is required to conduct all analyses.  Please contact
Marc Ratkovic at ratkovic@wisc.edu if there are any questions or problems.

Run the files in the following order:

1)  EmptyPlot_PA contains a generic plotting function designed to handle dates.

2)  Mixpen_PA contains the function using the algorithm described in Ratkovic and Eng.

3)  Bush_Analysis_PA loads and analyzes the data from Bush's popularity, in file "allpolls.dta."

4)  Nominate1_PA loads and analyzes the data from median NOMINATE Congress scores, in file NOMINATE_house.txt.

5)  Graphs_PA produces the figures in the text.