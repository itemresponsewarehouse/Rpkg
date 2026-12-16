# Test fixture: a synthetic recipe in the shape of the real ones. The data are
# invented. The ids are chosen so that a locale-dependent sort would order them
# differently from the byte order the helper uses.
source("irw_recipe_helpers.R", local = TRUE)

raw <- recipe_input("raw/toy/toy.csv",
                    sha256 = "facbcc469d2e98e79dbc505c029743d988ad9a82add4eebc48c4cd46b5bc8f9a",
                    how = "Put toy.csv in raw/toy/.")
d <- utils::read.csv(raw, colClasses = c(id = "character"))

recipe_output(d[d$item %in% c("a", "b"), ], "toy_ab",
  list(rows = 8, ids = 4, items = 2, resp_sum = 6, resp_na = 1,
       sha256 = "69c291ffa105f147f725e959088f7634fdb8172b50d69eb77819dd5feadee8e5"))
recipe_output(d[d$item == "c", ], "toy_c",
  list(rows = 4, ids = 4, items = 1, resp_sum = 6, resp_na = 1,
       sha256 = "38cc8e5fb4ced89a2467f27a7cd5f93e27415a24d26da41f0911405444f91a3e"))
