# The EZ diffusion recovery, one design at a time

The [ezdm recovery
article](https://www.gfrischkorn.org/bmmtools/articles/recovery-ezdm.md)
reads its study through figures that span the grid: each point is the
mean over a design’s replications. This page shows one design at a time.
Pick a number of subjects, a number of trials, a level and a parameter,
and it draws that design’s estimates against the values that generated
them, lists its numbers, and marks the design on the profiles of the
article. The study has 2 numbers of subjects (20 and 50), 3 numbers of
trials per subject (30, 100 and 300) and 60 fits; the data are the same
stored results the article reads, and nothing is refitted.

**Reading the cell view.** In the scatter, a point is one fit’s estimate
of the chosen parameter against its generating value, with its 95 % CrI
as a vertical line: blue when the interval covered the generating value,
orange when it missed. The dashed line is the identity, where an
estimate equals its truth. At the subject level a point is one person of
one replication. The table gives each profile metric of the design with
the bar
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
draws for it, and the panels below repeat the profiles of the article
with the chosen design ringed. The help page of
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
states the source of every bar.

## The profiles

These are the article’s figures, drawn by
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md);
they need no JavaScript.

``` r

plot_design(out)
```

![](recovery-ezdm-explorer_files/figure-html/population-1.png)

``` r

plot_design(out, level = "subject")
```

![](recovery-ezdm-explorer_files/figure-html/subject-1.png)

## One design

The cell view needs JavaScript, which is turned off in this browser. The
figures above show every design.

## The data

The page carries its data in the HTML, written by
[`write_explorer_data()`](https://www.gfrischkorn.org/bmmtools/reference/write_explorer_data.md)
from the stored results:

``` r

res <- readRDS("vignettes/articles/assets/recovery-ezdm.rds")
write_explorer_data(
  res$out, "ezdm-explorer.json",
  run_info = res$run_info, model = "ezdm"
)
```

The file is 451 KB. Its help page describes every key, so the same file
can serve a page on another site.

## Session information

The results were produced with bmm 1.4.1 and bmmtools 0.2.0; this page
was built with:

``` r

sessionInfo()
#> R version 4.6.2 (2026-10-29)
#> Platform: x86_64-pc-linux-gnu
#> Running under: Ubuntu 26.04.1 LTS
#> 
#> Matrix products: default
#> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
#> 
#> locale:
#>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
#>  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
#>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
#> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
#> 
#> time zone: UTC
#> tzcode source: system (glibc)
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] bmmtools_0.3.1.9000
#> 
#> loaded via a namespace (and not attached):
#>  [1] gtable_0.3.6       jsonlite_2.0.0     dplyr_1.2.1        compiler_4.6.2    
#>  [5] tidyselect_1.2.1   jquerylib_0.1.4    systemfonts_1.3.6  scales_1.4.0      
#>  [9] textshaping_1.1.0  yaml_2.3.12        fastmap_1.2.0      ggplot2_4.0.5     
#> [13] R6_2.6.1           labeling_0.4.3     generics_0.1.4     knitr_1.52        
#> [17] tibble_3.3.1       desc_1.4.3         bslib_0.12.0       pillar_1.11.1     
#> [21] RColorBrewer_1.1-3 rlang_1.3.0        cachem_1.1.0       xfun_0.63         
#> [25] fs_2.1.0           sass_0.5.0         S7_1.0.1           otel_0.3.0        
#> [29] cli_3.6.6          pkgdown_2.2.1      withr_3.0.3        magrittr_2.0.5    
#> [33] digest_0.6.39      grid_4.6.2         lifecycle_1.0.5    vctrs_0.7.4       
#> [37] evaluate_1.0.5     glue_1.8.1         farver_2.1.2       ragg_1.6.0        
#> [41] rmarkdown_2.32     tools_4.6.2        pkgconfig_2.0.3    htmltools_0.5.9
```
