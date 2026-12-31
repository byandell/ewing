# Internal Suggested Package Guard

Verifies that optional packages listed in \`Suggests\` are installed
before running interactive Shiny, GIS (\`sf\`), or envelope (\`GET\`)
features.

## Usage

``` r
check_suggested(pkgs, caller = NULL)
```

## Arguments

- pkgs:

  Character vector of required package names.

- caller:

  Optional character string describing the calling function.

## Value

Invisibly returns \`TRUE\` if all packages are installed; otherwise
throws an informative error.
