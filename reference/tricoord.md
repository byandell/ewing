# Tridiagonal (Isometric) Coordinate System

Constructs a \`tricoord\` S3 object representing 3-axis triangular
coordinates \`(a, b, c)\` satisfying \`a + b + c = 0\`, with S3 \`+\`
and \`-\` vector arithmetic.

## Usage

``` r
tricoord(a, b = NULL, c = NULL)

# S3 method for class 'tricoord'
e1 + e2

# S3 method for class 'tricoord'
e1 - e2
```

## Arguments

- a:

  Numeric vector, 3-column matrix, data frame with columns \`a, b, c\`,
  or length-3 numeric vector.

- b:

  Optional numeric vector for the \`b\` axis.

- c:

  Optional numeric vector for the \`c\` axis.

- e1, e2:

  \`tricoord\` objects or length-3 numeric offset vectors.

## Value

An object of class \`c("tricoord", "data.frame")\`.
