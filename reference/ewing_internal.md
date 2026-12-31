# Internal Engine Accessors (Exported for Companion Packages)

Low-level community, organism metadata, temperature, and coordinate
helpers exported with \`@keywords internal\` for use by companion
packages (\`ewingGIS\`, \`ewingApp\`) without \`:::\` calls.

## Usage

``` r
get_organisms(datafile = "")

get_species(community, species)

get_temp(community, element, sub)

set_temp(community, element, value)

get_org_feature(community, species, feature = names(OrgFeature))

get_org_future(
  community,
  species,
  feature,
  current,
  future = OrgFuture[[species]]
)

get_org_interact(
  community,
  org1name = get_org_feature(community, org2name, "substrate"),
  org2name,
  event = NULL
)

get_org_names(datafile = "")

get_org_data_simple(community, dataname, datafile = "")

active_temp(
  community,
  lo.hour = min(get_temp(community, "DegreeDay", "knots")),
  hi.hour = max(get_temp(community, "DegreeDay", "knots")),
  degreeday,
  messages = TRUE
)

tri2car(tri, xmult = 2/(2 + sq3), ymult = 6/(3 + 2 * sq3), sq3 = sqrt(3))
```

## Arguments

- datafile:

  Optional character path to data directory or workbook.

- community:

  A \`ewing\` simulation community object.

- species:

  Character species name.

- element:

  Character temperature list element name.

- sub:

  Optional sub-element name/index.

- value:

  Value to assign to temperature element.

- feature:

  Character feature column name(s).

- current:

  Optional current stage index or name.

- future:

  Optional future-events data frame.

- org1name, org2name:

  Character organism/substrate names for interaction lookup.

- event:

  Optional event column name.

- dataname:

  Character dataset table name.

- lo.hour, hi.hour:

  Numeric hour bounds for active temperature window.

- degreeday:

  Numeric starting degree-day offset.

- messages:

  Logical; print diagnostic messages if \`TRUE\`.

- tri:

  Matrix or \`tricoord\` object of triangular coordinates.

- xmult, ymult, sq3:

  Numeric coordinate projection constants.

## Value

Requested metadata, species matrix, coordinate data frame, or updated
community object.
