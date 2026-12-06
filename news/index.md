# Changelog

## floodchlorinationsurvey 0.1.1

### Data protection

- `latitude` and `longitude` are rounded to two decimal places (about
  one kilometre). Earlier versions held the position of each water point
  at a precision of about one metre.
- `water_point_name`: seven water points (eight rows) whose name read as
  the name of a private person now carry a neutral label. Names of
  villages, schools and other institutions are unchanged.
- `broken_parts_comments`: three comments that referred to private
  persons are reworded.
- The raw file in `data-raw/` is the reduced one. The number of
  rows (328) and of variables (118) is unchanged.

## floodchlorinationsurvey 0.1.0

### New Features

- Initial release of the floodchlorinationsurvey package
- Contains data from USAID Flood Response Rehabilitation and
  Chlorination Survey (2019-2020)
- 328 observations with 118 variables documenting handpump
  rehabilitation in Mulanje, Malawi

### Data Quality Improvements

- Date columns properly formatted as Date type
- Rating variables standardized to numeric type
- Missing values properly coded as NA
- Data validation checks implemented

### Documentation

- Comprehensive variable documentation for all 118 variables
- README with installation instructions and usage example
- pkgdown website with Plausible analytics
- CITATION.cff file for proper academic citation

### Infrastructure

- GitHub Actions CI/CD workflow configured
- R CMD check passes with 0 errors, 0 warnings
- Multi-platform testing enabled (Ubuntu, macOS, Windows)
- CC BY 4.0 license
