
# mth

<!-- badges: start -->
<!-- badges: end -->

This repo contains the `R` and `python` code to create this wordcloud of the top 200 most frequent words in Man the Hunter (Lee and DeVore, 1968):

![](wordcloud.basic.svg)

And this semantic map:

![](wordcloud.t2v.svg)

## How to use

Download the repo. To install the `python` dependencies, first install [uv](https://docs.astral.sh/uv/) (a python package and project manager). Then in a terminal:

```
cd /path/to/mth
uv sync
uv run python -m spacy download en_core_web_sm
```

Then render the quarto file `wordcloud.qmd` (first install any missing packages), which will create the files `wordcloud.basic.pdf` and `wordcloud.t2v.pdf`.

## Notes

* The `python` code is called from the `R` script, using the `reticulate` package.
* Running the `R` code in RStudio will cause a crash. Use [Positron](https://positron.posit.co) or a terminal.
* The text of *Man the Hunter* was obtained from the [Internet Archive](https://archive.org/details/ManTheHunter), and will be downloaded automatically by the `R` script.
* The text contains misc errors, presumably due to errors in converting the original to text.
* Misc text cleaning included an attempt to "de-hyphenate" words hyphenated at the ends of lines, e.g., "compara-tive", as well as several manual fixes.
* Stop words removed using the `tidytext` package, but without the onix stop words, and with the larger stopwords-iso list from the `stopwords` package. See code for details.
* Some stop words that are meaningful in MTH were *not* removed (see code).
* Words were [tokenized](https://en.wikipedia.org/wiki/Text_segmentation#Word_segmentation) and [lemmatized](https://en.wikipedia.org/wiki/Lemmatization) using the [udpipe](https://cran.r-project.org/web/packages/udpipe/index.html) `R` package, and lemmatized with the [spaCy](https://spacy.io) python package.
* Word embeddings were computed using the GloVe algorithm from the [`text2vec`](https://text2vec.org/glove.html) package.
* Reduction of the high dimensional word embedding space to 2D for visualization was done with [PaCMAP](https://github.com/YingfanWang/PaCMAP).
* The wordcloud and semantic maps were plotted using the `ggwordcloud` and `ggrepel` packages, respectively.
* Neither the `PaCMAP` nor `ggrepel` algorithms are deterministic. A seed was set for reproducibility, but differences in hardware and operating systems can cause differences in the final appearence of the wordcloud.