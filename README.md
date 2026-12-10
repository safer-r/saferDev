# saferDev <a href="https://safer-r.github.io/saferDev/">[<img src="man/figures/saferDev.png" align="right" height="140" />](https://safer-r.github.io/saferDev/)</a></a>

<br />

<!-- badges: start -->

[![CRAN status](https://img.shields.io/cran/v/saferDev.svg)](https://cran.r-project.org/package=saferDev)
[![R Version](<https://img.shields.io/badge/R-%3E%3D%204.5.0-blue?logo=R>)](https://cran.r-project.org/)
[![Downloads](https://cranlogs.r-pkg.org/badges/saferDev)](https://r-pkg.org/pkg/saferDev)
[![Rworkflows](https://github.com/safer-r/saferDev/actions/workflows/rworkflows.yml/badge.svg)](https://github.com/safer-r/saferDev/actions/workflows/rworkflows.yml)
[![Codecov](https://codecov.io/github/safer-r/saferDev/coverage.svg?branch=main)](https://app.codecov.io/github/safer-r/saferDev?branch=main)
[![safer-R Status](<https://img.shields.io/badge/Safer--R%20status-backbone%20v21.2-brightgreen>)](https://github.com/safer-r/saferMake/tree/main/inst)
[![](https://img.shields.io/badge/license-GPL3.0-lightgrey.svg)](https://opensource.org/license/gpl-3.0)

<!-- badges: end -->

<br />

## Table of contents

- [Description](#description)
- [Content](#content)
- [Versions](#versions)
- [Installation](#installation)
- [Docker images](#docker-images)
- [License](#license)
- [Citation](#citation)
- [Credits](#credits)
- [Acknowledgments](#acknowledgments)

<br />

## Description

Set of functions for the development of R functions and pipelines, written according to the [safer-r project](https://github.com/safer-r) specifications.

<br />

## Content

<br />

Read this [webpage](https://safer-r.github.io/saferDev/) for more details.

<br />

| Function                        | Description                                                                                                                                                                                                                                                                                                                                                                                                        |
| :------------------------------ | :----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **all_args_here()**       | Check that all the functions used inside a function are written with all their arguments. For instance: `base::paste0(letters[1:2], collapse = NULL, recycle0 = FALSE)` and not `base::paste0(letters[1:2])`.                                                                                                                                                                                                  |
| **arg_check()**           | Check the expected features of an argument: class, type, mode, length, allowed values. Additonal possible checks for numeric values: proportions, negative values, infinite values and integers stored as double.                                                                                                                                                                                                  |
| **colons_check()**        | Check that the functions called inside a function are preceded by their package (e.g., `base::mean()` and not `mean()`).                                                                                                                                                                                                                                                                                       |
| **curly_bracket_check()** | Check that the bodies of the `if`/`else`, `for`, `while`, `repeat` and `function` constructs are delimited by curly brackets `{ }`.                                                                                                                                                                                                                                                                 |
| **env_check()**           | Check whether the object names of an environment are also present in the frames of the calling functions and in the environments of the search path (global environment, attached packages), where objects of the same name could be confused.                                                                                                                                                                    |
| **for_loop_nb_check()**   | Check the sequence expression of every `for` loop of a function. If the number of iterations is not fixed by the writing itself (e.g., `1:length(x)`), a checking line is added before the loop, which issues a warning at execution if the sequence is empty, contains `NA` or infinite values, has a single value, has only negative values, or starts decreasing (first value greater than the second).  |
| **get_message()**         | Catch the error, the last warning or the standard messages of an instruction written as a character string, which is evaluated once.                                                                                                                                                                                                                                                                               |
| **is_function_here()**    | Check that the required functions are present in the installed packages (e.g., not removed or renamed in another version of the package).                                                                                                                                                                                                                                                                          |
| **is_package_here()**     | Check that the required packages are installed, without loading them.                                                                                                                                                                                                                                                                                                                                              |
| **lambda_check()**        | Check that no lambda function is written with the `\(x)` shorthand (like `\(x) x * 2`), and replace it by the standard `function(x)` writing.                                                                                                                                                                                                                                                                |
| **report()**              | Write a character string or a data object into a log file (added at the end of the file with `append = TRUE`).                                                                                                                                                                                                                                                                                                   |
| **super_assign_check()**  | Check that the superassignment operators `<<-` and `->>` are not used in a function.                                                                                                                                                                                                                                                                                                                           |
| **true_false_check()**    | Check that the `TRUE` and `FALSE` logical constants are written in full, and not abbreviated as `T` or `F`.                                                                                                                                                                                                                                                                                                |

<br />

## Versions

The different *saferDev* releases are tagged [here](https://github.com/safer-r/saferDev/releases).

<br />

## Installation

```r
install.packages("saferDev")
```

Older versions can be installed from their GitHub [tag](https://github.com/safer-r/saferDev/tags), like this:

```r
remotes::install_github(repo = "safer-r/saferDev@CRAN_v2.0.0") # CRAN version 2.0.0
```

## Docker images

saferDev v1.0.0 alone in R 4.6.0: [gmillot/r_v4.6.0_safer_v1.0:gitlab_v11.7](https://hub.docker.com/repository/docker/gmillot/r_v4.6.0_safer_v1.0/general)

saferDev v1.0.0 and [295 other packages](https://gitlab.pasteur.fr/gmillot/dockerfiles/-/blob/master/R/v4.6.0/extended/v1.0/installed_r_packages.csv) in R 4.6.0: [gmillot/r_v4.6.0_extended_v1.0:gitlab_v11.7](https://hub.docker.com/repository/docker/gmillot/r_v4.6.0_extended_v1.0/general)

<br />

## License

This package can be redistributed and/or modified under the terms of the GNU General Public License version 3, as published by the Free Software Foundation.
Distributed in the hope that it will be useful, but without any warranty; without even the implied warranty of merchantability or fitness for a particular purpose.
See the GNU General Public License for more details at https://www.gnu.org/licenses or in the attached Licence.txt file.

<br />

## Citation

If you are using functions of *saferDev*, please cite:

> Wang H, Han Y, Legras M, Millot GA (2026). _The R saferDev package_.
> [https://github.com/safer-r/saferDev/](https://github.com/safer-r/saferDev/).

<br />

## Credits

[Haiding Wang](https://github.com/Tintin2710), Bioinformatics and Biostatistics Hub, Institut Pasteur, Paris, France

[Yushi Han](https://github.com/yushiHn), Bioinformatics and Biostatistics Hub, Institut Pasteur, Paris, France

[Mia Legras](https://github.com/mialgrs), Bioinformatics and Biostatistics Hub, Institut Pasteur, Paris, France

[Jacques Serizay](https://github.com/js2264), Spatial Regulation of Genomes team, Institut Pasteur, Paris, France

[GLM-5.3](https://docs.z.ai/guides/llm/glm-5.3), hosted at Institut Pasteur, Paris, France

[Claude](https://claude.ai), Institut Pasteur account, Paris, France

[Gael A. Millot](https://github.com/gael-millot), Bioinformatics and Biostatistics Hub, Institut Pasteur, Paris, France

<br />

## Acknowledgments

The developers & maintainers of the mentioned software and packages, including:

- [R](https://www.r-project.org/)
- [Git](https://git-scm.com/)
- [GitHub](https://github.com/)
- [rworkflows](https://github.com/neurogenomics/rworkflows)
- [ggplot2](https://ggplot2.tidyverse.org/)
- [Claude](https://claude.ai)
- [opencode](https://opencode.ai/)
- [GLM-5.3](https://docs.z.ai/guides/llm/glm-5.3)

The Information Technology team of Institut Pasteur.
