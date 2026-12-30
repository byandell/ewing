# Predator-Prey Datasets

This guide surveys well-documented, open predator-prey ecological
datasets with **individual-level age and high-resolution spatial
location data**, sourced from long-term GPS/VHF radio-collar and
capture-mark-recapture studies.

**To start immediately:** Go to [Movebank](https://www.movebank.org/)
and use their map viewer to search for active, published Wolf & Elk or
Lion & Zebra datasets. Movebank allows downloading flat `.csv` files
mapping `timestamp`, `location_lat`, `location_long`, `individual_id`,
and `age_class`.

## 1. The Yellowstone Wolf Project & Elk Data

Perhaps the most famous modern dataset for individual-level tracking.
Biologists have tracked wolves and elk in Yellowstone since wolves were
reintroduced in 1995.

- **The Data:** Radio-collared wolves provide daily movement locations
  alongside pedigree models tracking each individual’s birth year and
  age across packs. Kill sites record exact geographic locations,
  species, and prey age (estimated via teeth/bones, primarily elk).
- **Where to find it:**
  - Spatial tracking datasets on [Movebank](https://www.movebank.org/).
  - Supplementary individual life-history CSVs on the [Dryad Data
    Repository](https://datadryad.org/) (e.g., *“Data from: Wolf (Canis
    lupus) and elk (Cervus elaphus) dynamics in Yellowstone National
    Park”*).

## 2. Isle Royale Wolf and Moose Study

The longest-running continuous study of a predator-prey system in the
world (over 60 years) on an isolated island in Lake Superior. This
system serves as the prototype spatial case study in `ewing`
([`IsleRoyaleApp()`](https://byandell-syseth.github.io/ewing/reference/IsleRoyaleApp.md)).

- **The Data:** Modern iterations track individual radio-collared wolves
  (location, age, and lineage), while moose data come from winter aerial
  surveys and recovered carcasses recording kill location and age via
  bone/tooth analysis.
- **Where to find it:**
  - Project data portal at
    [isleroyalewolf.org](https://isleroyalewolf.org).
  - Archived datasets via the [Environmental Data Initiative
    (EDI)](https://edirepository.org/).

## 3. The Serengeti Lion Project (and Snapshot Serengeti)

The University of Minnesota’s Lion Center has followed individual lions
in the Serengeti since the 1960s, maintaining records for over 5,000
individuals across 12 generations.

- **What it contains:** Individual life histories (age, pride
  affiliation) and location data. Snapshot Serengeti complements this
  with millions of geolocated camera-trap images across a grid that can
  be cross-referenced with lion pride territories.
- **Data Access:**
  - Lions: Individual demographic data through the [Lion Research
    Center](https://lioncenter.umn.edu/our-work/lion-research).
  - Prey: [Snapshot Serengeti dataset on
    Dryad](https://datadryad.org/dataset/doi:10.5061/dryad.5pt92) with
    timestamps and locations for prey species.

## 4. The Kluane Boreal Forest Project (Snowshoe Hare & Canada Lynx)

A 40+ year terrestrial ecology project in the Yukon, Canada.

- **The Data:** Intensive capture-mark-recapture trapping grids
  providing individual IDs, trap-station locations, body weight, and age
  class (juvenile vs. adult) over time for both lynx and snowshoe hare.
- **Where to find it:** Openly published in
  [Dryad](https://datadryad.org/) and [Zenodo](https://zenodo.org/)
  under lead researchers (e.g., Charles Krebs, Stan Boutin).

## 5. Movebank (The Universal Resource)

[Movebank.org](https://www.movebank.org/) is a publicly accessible
database where field researchers publish raw animal tracking CSVs
containing exact timestamps, latitude/longitude coordinates, and
individual metadata (`Individual_ID`, `Sex`, `Life_Stage` or `Age`).

- **How to use it:** Search for predator species (e.g., *Panthera leo*,
  *Canis lupus*) and prey species (e.g., *Equus quagga*, *Rangifer
  tarandus*), or search `"Predator"` and specific pairings (e.g.,
  `"Great White Shark and Seal"`, `"Cougar and Mule Deer"`).

## 6. Other Resources

- [Wildlife MoveTools](https://wildlifemovetools.org)
- [Conservation Corridor: ECODATA and
  MoveApps](https://conservationcorridor.org/digests/2023/05/ecodata-and-moveapps-new-tools-for-animating-wildlife-movements-across-corridors/)
- [Global Biodiversity Information Facility
  (GBIF)](https://www.gbif.org/)
- [Ocean Biodiversity Information System (OBIS)](https://obis.org/)
- [USGS Western Migrations
  Database](https://apps.usgs.gov/western-migrations/)
