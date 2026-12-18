# WhatsR
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.7875621.svg)](https://doi.org/10.5281/zenodo.7875621)
[![R-CMD-check](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml/badge.svg)](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml)
[![CRAN status](https://www.r-pkg.org/badges/version/WhatsR)](https://www.r-pkg.org/badges/version/WhatsR)
[![Downloads](https://cranlogs.r-pkg.org/badges/WhatsR)](https://cran.r-project.org/package=WhatsR)
[![TotalDownloads](https://cranlogs.r-pkg.org/badges/grand-total/WhatsR?color=orange)](https://CRAN.R-project.org/package=WhatsR)

**Overview** | [Setup](guides/setup.md) | [Languages & Timestamps](guides/languages-and-timestamps.md) | [Explore chats](guides/explore-chats.md) | [Visualization](guides/visualization.md) | [Data Donations](guides/data-donations.md)

## Overview

<img src="docs/reference/figures/WhatsR_sticker.png" align="right" alt="WhatsR logo" width="120">

WhatsR turns individual and group WhatsApp exports into R data frames. Each row represents a message or a system notice. You can compare when people write, how quickly they reply and which emoji they use.

The parser recognizes exports from 82 Android and 60 iPhone language settings. It runs on Windows, macOS and Linux. You can explore a chat interactively, create plots in R or save a searchable HTML transcript.

Start with [Setup](guides/setup.md) to try a simulated chat. If you’re planning a study, see [Data Donations](guides/data-donations.md) for how participants can share selected data through ChatDashboard.

## Citation

If you use WhatsR in your research, please cite the paper describing the original framework. WhatsR has since added support for more export formats, time zones and interactive analysis.

Kohne, J., & Montag, C. (2024). [ChatDashboard: A Framework to collect, link, and process donated WhatsApp Chat Log Data](https://doi.org/10.3758/s13428-023-02276-1). *Behavior Research Methods, 56*, 3658–3684.

```r
# Show the citation in R
citation("WhatsR")
```

### BibTeX

```bibtex
@article{kohne2024chatdashboard,
  title={Chat{D}ashboard: {A} {F}ramework to collect, link, and process donated {W}hats{A}pp {C}hat {L}og {D}ata},
  author={Kohne, Julian and Montag, Christian},
  journal={Behavior Research Methods},
  volume={56},
  number = {4},
  pages={3658--3684},
  year={2024},
  publisher={Springer},
  doi={10.3758/s13428-023-02276-1}
}
```

---

[Setup →](guides/setup.md)
