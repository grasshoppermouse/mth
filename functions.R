# Try to un-hyphenate words hyphenated at the
# end of a line but keeping hyphens in hyphenated compound words
dehyphenate <- function(chr_vec) {
  # If the de-hyphenated version is a word, then de-hyphenate
  dehyphenatedisword <- hunspell_check(str_remove_all(chr_vec, "[:punct:]"))
  chr_vec[dehyphenatedisword] <- str_remove_all(
    chr_vec[dehyphenatedisword],
    "-"
  )

  # Otherwise, if the hyphenated word isn't a word then de-hyphenate and hope for the best
  isaword <- hunspell_check(str_remove_all(chr_vec, "[^[:alnum:]-]"))
  ishyphenated <- str_detect(chr_vec, "-")
  chr_vec[!isaword & ishyphenated] <- str_remove(
    chr_vec[!isaword & ishyphenated],
    "-"
  )
  return(chr_vec)
}

# Function to clean lemmas
# Manual fixes based on discrepancies among lemmatizers
# and some odd position-of-speech annotations
clean_lemmas <- function(lemmas) {
  lemmas |>
    mutate(
      lemma = str_to_lower(lemma),
      lemma = case_when(
        str_to_lower(word) == "gathering" ~ "gather",
        lemma == "men" ~ "man",
        lemma == "males" ~ "male",
        lemma == "all-male" ~ "male",
        lemma == "women" ~ "woman",
        lemma == "per-women" ~ "woman", # This section of the text (lines 17270-17484) is mangled
        lemma == "wive" ~ "wife",
        lemma == "co-wive" ~ "wife",
        lemma == "hunting" ~ "hunt",
        lemma == "hunters" ~ "hunter",
        lemma == "gathering" ~ "gather",
        lemma == "gatherers" ~ "gatherer",
        lemma == "gathere" ~ "gatherer",
        lemma == "hunter-gatherers" ~ "hunter-gatherer",
        lemma == "hunters-gatherer" ~ "hunter-gatherer",
        lemma == "hunter-gather" ~ "hunter-gatherer",
        lemma == "hunting-gathering" ~ "hunter-gatherer",
        lemma == "hunting-gather" ~ "hunter-gatherer",
        lemma == "net-hunter" ~ "hunter",
        lemma == "net-hunt" ~ "hunt",
        lemma == "societies" ~ "society",
        lemma == "resources" ~ "resource",
        lemma == "groups" ~ "group",
        lemma == "datum" ~ "data",
        lemma == "models" ~ "model",
        lemma == "!kung" ~ "kung",
        lemma == "eskimos" ~ "eskimo",
        lemma == "specie" ~ "species",
        lemma == "bushmen" ~ "bushman",
        lemma == "aboriginal" ~ "aborigine",
        lemma == "indians" ~ "indian",
        lemma == "neighbors" ~ "neighbor",
        lemma == "neighboring" ~ "neighbor",
        lemma == "ty" ~ "tie", # udpipe: ties -> ty
        lemma == "eating" ~ "eat",
        lemma == "numb" ~ "number",
        lemma == "fishing" ~ "fish", # match Sisk
        lemma == "foodstuff" ~ "food",
        lemma == "assum" ~ "assume",
        lemma == "offspr" ~ "offspring",
        .default = lemma
      ),
      pos = case_when(
        lemma == "pleistocene" ~ "NOUN",
        lemma == "sex" ~ "NOUN",
        lemma == "man" ~ "NOUN",
        lemma == "moiety" ~ "NOUN",
        .default = pos
      )
    ) |>
    dplyr::filter(
      pos != "PUNCT",
      pos != "SYM",
      pos != "NUM",
      lemma != "-", # spaCy categorizes this as a word & lemma
      !str_detect(lemma, "@card@"),
      !str_detect(lemma, "\\d+|°|=|'|\\.")
    )
}

# Function to plot word vectors
plot_vectors <- function(d, fn, ggrepel = T, colorize = T) {
  if (colorize) {
    d <- assign_cvd_safe_2d(d)
    p <-
      ggplot(d, aes(x, y, label = lemma, size = n, color = color)) +
      guides(colour = guide_none())
  } else {
    p <- ggplot(d, aes(x, y, label = lemma, size = n))
  }
  p <- p +
    geom_point(alpha = 0.1) +
    scale_size_area(max_size = 10, transform = 'sqrt') +
    coord_fixed() +
    theme_void()

  if (ggrepel) {
    p <-
      p +
      geom_text_repel(
        seed = seed,
        max.overlaps = Inf,
        max.iter = 400000,
        max.time = 60,
        min.segment.length = 0.5,
        show.legend = F,
        verbose = T
      )
  } else {
    p <-
      p +
      geom_text()
  }
  ggsave(fn, p, width = 14, height = 14)
}

# Text processing pipeline from Sisk
# https://github.com/msisk1/MtH_NLP/blob/main/MtH_2026.qmd
sisk_lemmas <- function(mth_unmodified) {
  # Line number limits for the main text in the file
  preface_starts <- 75 # start of the prefac (not used)
  part1_starts <- 746 # start of main text (after front matter)
  references_starts <- 36991 # end of main text (before references)

  raw <- mth_unmodified[part1_starts:references_starts]

  modified_text <- paste(raw, collapse = "\n") %>%
    gsub("['\u2018\u2019\u201A\u201B\u0060\u00B4]", "'", .) %>% # standardize apostrophes
    gsub("\r\n", "\n", .) %>% # fix line endings
    gsub("([a-z])-\\s*\n\\s*([a-z])", "\\1\\2", .) %>% # rejoin hyphenated linebreaks
    gsub("(?m)^\\s*\\d+\\s*$", "", ., perl = TRUE) %>% # remove page numbers
    gsub("huntergatherers?\\b", "hunter gatherer", .) %>% # split inaccurate compound
    gsub("huntinggathering", "hunting gathering", .) # split inaccurate compound

  bag_of_words <- tibble(text = modified_text) %>%
    unnest_tokens(word_orig, text) %>%
    mutate(word_orig = gsub("'s$", "", word_orig)) %>% # strip possessives
    filter(nchar(word_orig) > 2) %>% # minimum 3 characters
    mutate(word = lemmatize_words(word_orig)) %>%
    filter(!str_detect(word, "[0-9]")) # remove numeric tokens after lemmatizing to avoid e.g."tenth" becoming "10"

  return(bag_of_words)
}
