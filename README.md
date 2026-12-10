# Variogram

MoveApps

GitHub repository: https://github.com/movestore/ctmm_variogram

<p align="center">
  <img alt="Screenshot of the App's UI" src="readme_thumbnail.png" width="700">
</p>

## Description
Calculates and plots variograms of movement tracks to visualize autocorrelation
structure. Exploring autocorrelation structures with this app is highly
recommended before fitting a continuous-time movement model (CTMM).

## Documentation
A variogram visualizes the autocorrelation structure present in a movement
track. It shows the semi-variance between pairs of locations as a function
of the time lag between them. That is, if locations separated by a given time
lag tend to be close together, the semi-variance at that lag is low, and
vice versa.

Generating and investigating a variogram is an initial step when fitting
a continuous-time movement model, as it helps identify whether
tracking data exhibit range resident behavior as well as plausible model
structures to use when fitting a CTMM to the data. Individuals that e.g. do not 
show range resident behavior can be dropped, preventing them from being passed
to subsequent Apps.

For help interpreting variograms, the [CTMM cheat-sheet](ctmm_cheat_sheet.pdf)
shows several examples of variograms for different types of movement tracks
along with their interpretation, focusing in particular on the calculation of
home ranges (AKDEs).

The App calculates one variogram per selected
animal and displays them in a grid. It can also be toggled to show a single
population variogram, which averages the variograms of all the selected animals.

The **Zoom** slider allows you to zoom in or out to view the autocorrelation
structure at shorter or longer time lags. By default, the first half of the
variogram for each animal is shown; data beyond these lags are often noisy and
of limited utility.

See the [ctmm vignette on variograms][1] for more information on interpreting
the variograms.

[1]: https://cran.r-project.org/web/packages/ctmm/vignettes/variogram.html

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group.

#### Required data properties
The App works for any location data.

### Input type
`ctmm-telemetry-list`

### Output type
`ctmm-telemetry-list`

### Artefacts
None

### Settings
**View**: "Per individual" shows one variogram per animal. "Population variogram"
shows a single variogram averaged over the selected animals. Defaults to
"Per individual".

**Use same axes for all animals**: If selected, all panels use the same x- and
y-axis. Only applies when **View** is set to "Per individual".

**Max columns**: The maximum number of columns to use in the grid of plots. The
grid uses fewer columns if fewer animals are selected, or if the window
is too narrow for the panels to stay readable. Fewer columns give larger
panels. Defaults to 3 columns. Only applies when **View** is set to
"Per individual".

**Zoom**: The range of time lags to show on the x-axis of the variogram
plots. Moving the slider to the left shows shorter time lags and vice versa.
The ticks under the slider give the proportion of each variogram's time lags
that is shown (e.g. 0.1 shows the first 10% of each animal's variogram).
By default, the first half is shown, as longer lags can be highly noisy and of
limited utility. The **Reset to default** button returns the zoom slider to
this value.

**Animals**: The animals to show in the grid of plots, or to average in the
population variogram. By default, all animals are selected.

**Remove unselected animals from output**: If this option is selected, only the
animals that are checked will be included in the data passed to the next App.
You can use this option to drop animals that do not show range-resident
behavior. By default, all animals are included in the output, even if their
variogram is not displayed.

**Store settings**: Click to store the current settings of the App for future
Workflow runs.

**Restore default settings**: Click to restore the App's default settings.

### Changes in output data
By default, the input data remain unchanged. If **Remove unselected animals
from output** is selected, only the selected animals are passed on.

### Errors and null handling
**Animals selection:** If no animals are selected, no plot is shown. If
**Remove unselected animals from output** is also selected, the App returns
NULL.

**Performance:** The variograms of all animals are calculated once, when the
App's window is opened. Changing the settings afterwards only redraws the
plots. For large data sets (long tracks with frequent locations) this first
calculation can take a while.
Drawing the plots also takes longer the more time lags are shown, so the plots
redraw faster when zoomed in on shorter time lags.

**Legibility:** Sampling gaps or changes in sampling schedules can make
variograms appear noisy (this noise can also carry over into the population
variogram). These artifacts don't imply that the variogram was calculated
incorrectly or that a CTMM cannot be fit to the data. The overall shape of the
variogram is still useful in evaluating the presence of range-residence
behavior.

### Technical details
Variograms are calculated with [`ctmm::variogram()`][2] separately for each
animal. The function's default settings are used. This means that time lags
are binned by each animal's median sampling interval and that location error
is not accounted for.

Plots are drawn with ctmm's `plot()` method for variograms.

When **View** is set to "Population variogram", the displayed variogram is
the number-weighted average of all of the selected animals' variograms,
calculated with ctmm's `mean()` method for variograms.

The variogram method is described in Fleming, C. H., Calabrese, J. M.,
Mueller, T., Olson, K. A., Leimgruber, P., & Fagan, W. F. (2014). From
fine-scale foraging to home ranges: A semivariance approach to identifying
movement modes across spatiotemporal scales. *The American Naturalist*,
183(5), E154–E167. https://doi.org/10.1086/675504

The `ctmm` package is described in Calabrese, J. M., Fleming, C. H., &
Gurarie, E. (2016). ctmm: An R package for analyzing animal relocation data as
a continuous-time stochastic process. *Methods in Ecology and Evolution*,
7(9), 1124–1132. https://doi.org/10.1111/2041-210X.12559

[2]: https://ctmm-initiative.github.io/ctmm/reference/variogram.html
