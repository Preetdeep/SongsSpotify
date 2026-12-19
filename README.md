# Spotify songs: what makes a track popular, and do artists learn?

Two related analyses of Spotify audio features.

1. **Danceable songs at studio quality** (2020). Using the Kaggle "Ultimate Spotify Tracks DB", danceable, studio-quality songs are the most popular; energy is positively related to popularity, while instrumentalness and acousticness are negatively related.
2. **Do musicians learn from feedback?** (2021). Using 586,672 songs, the draft tests whether an artist's later songs become more popular as they respond to how earlier songs did.

**Author:** Dr Preet Deep Singh.

## Files
| File | What it is |
|---|---|
| `20200504OldPaper.Rnw` | The 2020 paper (Sweave/LaTeX) |
| `20211107Spotify3.Rmd` / `.pdf` | The 2021 draft on learning from feedback |
| `20211107Spotify3-preetsingh.Rmd` / `.pdf` | A variant of the same draft |
| `20211106SongsOpening.R` | Data loading and the list of research questions explored |

## Data
Kaggle Spotify datasets (the 2020 paper names `UltimateSpotifyTracksDB.csv` and https://www.kaggle.com/iamsumat/spotify-top-2000s-mega-dataset). Scripts read them from a Google Drive path; update the path before running.

## Reproduce
Install `tidyverse`, `stargazer`, `bookdown` and `ARTofR`, then knit the Rmd files (or compile the `.Rnw` with Sweave). The Rmd files expect a `references.bib` and `apa.csl` that are not in this repository.
