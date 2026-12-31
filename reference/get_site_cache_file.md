# Resolve Cached Site Datasets

Resolves file paths for pre-computed site datasets under
\`extdata/\[site\]\`, checking installed packages (\`ewingGIS\`,
\`ewing\`) and local \`inst/extdata/\[site\]\`.

## Usage

``` r
get_site_cache_file(
  filename,
  site = "isle_royale",
  packages = c("ewingGIS", "ewing")
)
```

## Arguments

- filename:

  File name string (e.g. \`"isle_royale_layer.rds"\`).

- site:

  Target site/landscape directory name under \`extdata/\` (default:
  \`"isle_royale"\`).

- packages:

  Character vector of package names to search (default: \`c("ewingGIS",
  "ewing")\`).

## Value

Path to target cached dataset file.
