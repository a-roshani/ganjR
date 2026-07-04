# ganjR

<p align="center">
  <img src="man/figures/logo.png" width="200" alt="ganjR logo" />
</p>

`ganjR` is a small R package for accessing Persian literary texts from the public Ganjoor API and creating simple text-mining outputs such as word-frequency tables and word clouds.

This package is currently experimental and retrieves data from the Ganjoor API at runtime.
## Installation

```r
# install.packages("remotes")
remotes::install_github("YOUR-GITHUB-USERNAME/ganjR")
```

## Main functions

```r
library(ganjR)

# 1. Get all published poets from Ganjoor
poets <- ganj_poets()
head(poets)

# 2. Find a poet by English URL slug or Persian name
hafez <- ganj_find_poet("haf", lang = "en", poets = poets)
hafez

# 3. Download poem lines/verses for a poet
hafez_poems <- ganj_author_poems(
  query = "haf",
  lang = "en",
  poets = poets,
  max_poems = 5,
  verbose = TRUE
)

head(hafez_poems)

# 4. Create word-frequency table
freq <- ganj_word_freq(hafez_poems, n = 30)
freq

# 5. Draw a word cloud
ganj_wordcloud(hafez_poems, max_words = 80)
```

## Use with `poet_id`

```r
poets <- ganj_poets()
hafez <- ganj_find_poet("hafez", lang = "en", poets = poets, exact = TRUE)

hafez_id <- hafez$poet_id[1]

hafez_poems <- ganj_author_poems(
  poet_id = hafez_id,
  poets = poets,
  max_poems = 3
)
```
## Plot word frequencies

```r
poets <- ganj_poets()

hafez_poems <- ganj_author_poems(
  query = "haf",
  lang = "en",
  poets = poets,
  max_poems = 5
)

ganj_plot_word_freq(hafez_poems, n = 20)
```

## Data source

Data are retrieved from the public Ganjoor API. Users should cite Ganjoor as the source of the retrieved literary texts and should follow Ganjoor's terms and attribution practices.

## Authors

- Amin Roshani
- Abbas Tavassoli

## License

MIT
