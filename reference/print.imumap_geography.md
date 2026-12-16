# Print Canonical Geography Summary

Prints an `imumap_geography` object as its source and target layers,
each in the abbreviated format of
[`sf::print.sf()`](https://r-spatial.github.io/sf/reference/sf.html): a
header (features, fields, geometry type, bounding box, CRS) and the
first few features.

## Usage

``` r
# S3 method for class 'imumap_geography'
print(x, ..., n = 3)
```

## Arguments

- x:

  an `imumap_geography` object.

- ...:

  ignored.

- n:

  an integer, the number of features to print from each layer (default:
  3).

## Value

`x`, invisibly.
