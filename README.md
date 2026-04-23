# Data and code for Bauer et al. (submitted) GREEEN prairie

*Markus Bauer* <a href="https://orcid.org/0000-0001-5372-4174"><img src="https://info.orcid.org/wp-content/uploads/2019/11/orcid_16x16.png" width="16" height="16"/></a>
*Anna M. Groves* <a href="https://orcid.org/0000-0002-4063-197X"><img src="https://info.orcid.org/wp-content/uploads/2019/11/orcid_16x16.png" width="16" height="16"/></a>
*Rufus Isaacs* <a href="https://orcid.org/0000-0001-7523-4643"><img src="https://info.orcid.org/wp-content/uploads/2019/11/orcid_16x16.png" width="16" height="16"/></a>
*Douglas A. Landis* <a href="https://orcid.org/0000-0003-4943-6000"><img src="https://info.orcid.org/wp-content/uploads/2019/11/orcid_16x16.png" width="16" height="16"/></a>
*Lars A. Brudvig* <a href="https://orcid.org/0000-0002-3857-2165"><img src="https://info.orcid.org/wp-content/uploads/2019/11/orcid_16x16.png" width="16" height="16"/></a>

Data and code for:

Bauer M, Groves AM, Isaacs R, Landis DA, Brudvig LA (submitted) __xxx__ &ndash; *xxx* xxx, xxx&ndash;xxx.

[![DOI:xxx](http://img.shields.io/badge/DOI-xxx-informational.svg)](https://doi.org/xxx)

**Study region**: [Three experimental sites in Michigan/USA](https://www.openstreetmap.org/#map=8/43.361/-84.809&layers=P)
<br>
<br>

## Content of the repository

1.  **Data**: the folder `data` contains
    -   `Raw` and `processed` data of the sites variables (.csv)
    -   `Raw` and `processed` data of the species' abundances (.csv)
    -   `Raw` and `processed` data of the species' traits (.csv)
    -   `Photos` of the scanned leaves (.jpg)
    -   `Raw` and `processed` data of measured leaf areas and measured traits (SLA and height) (.csv)
    -   `Raw` data of GRooT and TRY database as well as data from Zierbel et al. (2017) and Zirbel & Brudvig (2020)
2.  **Outputs**: the folder `outputs` contains
    -   The `figures` generated (.tiff)
    -   The `tables` of the manuscript (.csv)
    -   The `models` (.Rdata) and the scores of the NMDS calculated (.csv)
    -   The `model_checks` with plots of raw data and test statistics (.pdf)
3.  **R**: the folder `R` contains
    -   Scripts to calculate all models (.R)
    -   Scripts to check models (.Rmd). The PDF file are stored in `Outputs/model_checks` 
    -   Scripts to generate all figures (.R)
    -   Metadata script for creating EML file (.R)

#### Package versioning

The used versions of R and the packages are saved in `2025_greeen_prairie/renv.lock`.

You can restore this state by executing `renv::restore()` in the console.

## Citation

[![CC BY 4.0](https://img.shields.io/badge/License-CC%20BY%204.0-lightgrey.svg)](http://creativecommons.org/licenses/by/4.0/)

This work is licensed under a [Creative Commons Attribution 4.0 International License](http://creativecommons.org/licenses/by/4.0/).

When using the **data available** in this repository, please cite the original publication and the dataset.

**Publication**

> Bauer M, Groves AM, Isaacs R, Landis DA, Brudvig LA (submitted) xxx. &ndash; *xxx* xx, xxx&ndash;xxx.. <https://doi.org/xxx>

**Dataset**

> Bauer M, Groves AM, Isaacs R, Landis DA, Brudvig LA (2026) Data and code for Bauer et al. (submitted) (v0.2.0) [Data set]. &ndash; *Zenodo*. [https://doi.org/10.5281/zenodo.18760447](https://doi.org/10.5281/zenodo.18760447)

This dataset will also be linked to PANGAEA
> Bauer M, Groves AM, Isaacs R, Landis DA, Brudvig LA (xxx) xxx. &ndash; *PANGAEA*. https://doi.org/xxx

Contact [markus1.bauer\@tum.de](mailto:markus1.bauer@tum.de) for any further information.
