# On sharpness diagrams

Alexander I. Jordan

## Description

We illustrate that the average length of the central prediction interval
can be a misleading measure of sharpness, and propose sharpness diagrams based
on two forecast uncertainties that are close in spirit to the length
of the central prediction interval used in traditional
sharpness diagrams - the interval score entropy and
the modal interval tail probability.

## Content

- script files (``figures.R`` and ``functions.R``)
- result files (``Fig1.pdf`` and ``Fig2.pdf``)

Running ``figures.R`` creates the result files (approx. runtime < 20 seconds).

## Environment

The code was run on R 4.5.2, explicitly using the following packages:
``ggplot2`` (4.0.2), ``gridExtra``(2.3)

For more details, see the ``renv.lock`` file. For convenient setup in a (local) R session,
we recommed using the ``renv`` package. The following steps are required once:


```
# install.packages("renv")
renv::activate()
renv::restore() # install dependencies
renv::status() # check environment
```
