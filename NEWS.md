# frazil 0.1.0.9000 (development)

* `fig_extent_daily()` and `talking_numbers()` now compare five-day means with a
  baseline of five-day means, from the new `five_day_climatology()`. They had
  used NSIDC's climatology, which describes single-day extent, and a trailing
  mean lags by about two days. The shortfall was therefore understated by about
  0.44 million km2 in an average December and overstated by up to about 0.2
  while ice grows in autumn. Single-day comparisons, ranks and records are
  unchanged, and so is the animation, which draws single-day extent.

* `north_arrow_circle()` is the BRI north arrow: a glyph inside a ring with the
  letter N above it, as a style for `ggspatial::annotation_north_arrow()`. The
  region map now draws it in place of `ggspatial::north_arrow_minimal()`. Any
  glyph can be drawn open or with the ring filled, and `halo` backs it against
  whatever the map puts underneath. The defaults are the house map colors and
  the slide's 14 pt floor.
* Three glyphs. `"blade"` is the default, a five-cornered sail with a hollow
  luff and a broken leech, drawn with straight edges. `"sastrugi"` is the
  curved alternative, a wind-carved snow ridge with a sharp crest, a short
  scoured windward face and a long drift to leeward. `"dart"` is a plain
  arrowhead. Each is scaled so its furthest point from the ring's center
  reaches the same radius, rather than to its own height, so all three sit
  inside the ring with identical clearance.
* The glyph these replaced is gone, and asking for it by its old name is an
  error rather than a silent substitution. It was the Star Trek Starfleet
  insignia, a registered Paramount trademark, and it was retired for that
  reason and not on taste. Every variant tried on the way to the replacements
  is in the design-library repository under
  `cartography/symbols/north-arrows`, that one included, as SVG with its own
  measurements.
* The same arrow is in the landfall package and in the design library's
  `bri_figure_style.R`, and the geometry is identical in all three, checked
  vertex by vertex rather than by reading the files side by side. Three
  families of BRI map drawing three slightly different arrows is the kind of
  drift nobody notices until the sheets sit next to each other.

* `save_slide()` now declares sRGB inside both files it writes, and
  `declare_srgb()` does the same for a PNG or a PDF written any other way.
  Neither export device says what its numbers mean, so until now a print shop
  had to be told in writing to read the files as sRGB, and that instruction
  does not survive the files being forwarded. A PNG gets an iCCP chunk with
  the compressed pixel data copied byte for byte, and a PDF gets an output
  intent on the catalog plus a `/DefaultRGB` entry in the page resources,
  appended so its content streams are untouched. It needs Python with PyMuPDF;
  without them the files are still written and a warning names them as
  unprofiled. Pass `srgb = FALSE` to skip it.

* `relief_preset()` gives the two settled relief looks, `"quiet"` and
  `"rema"`, so the project's sheets agree on a treatment rather than each
  carrying its own four numbers. `"rema"` is the look of the Reference
  Elevation Model of Antarctica's published poster: a shadow floor of 0.16
  against 0.42, which is what lets the ice streams read as flow lines, light
  concentrated on the northwest, and a near-neutral ramp.
* `build_priority_terrain()` gained `lights` and `ice_ramp`, which were
  hard-coded, and now writes a signature of every setting beside its cached
  rasters. The cache is named by the caller, so changing the exaggeration, the
  shadow floor, the lights or the ramp while keeping the name used to return
  the old image; a mismatched signature now rebuilds.

# frazil 0.1.0

First release. The package ports the sea ice figure scripts written for the
BRI shipboard talk of October 2026 into functions that take a date and a map
window:

* `nsidc_download()` mirrors the NSIDC Sea Ice Index, Version 4, in parallel
  batches and fetches only new or changed files.
* `record_year()` applies the AMSR2 record rule.
* `build_priority_terrain()` builds the Imhof-style terrain of the BRI
  priority map from REMA elevation and the SCAR Antarctic Digital Database.
* `check_alignment()` stops a map when the sea ice grid and the coastline do
  not line up.
* Eleven figure functions and `fig_animation()` render the slide set at
  13.333 by 7.5 inches and 600 dpi.
