# linnetlabs.org

The site of Linnet Labs: a home page and the docs of
[Linnet Explorer and linnetIO](https://linnetlabs.org/linnetio/),
[Concord](https://github.com/linnetlabs/concord), and
[Squawkbox](https://github.com/linnetlabs/squawkbox).

`docs/` is the finished site. It is plain HTML with one stylesheet and one small
script, and it loads nothing from other servers.

## Change something

| To change | Edit |
| --- | --- |
| The home page | `src/home.html` |
| The Explorer page | `src/explorer.html` |
| The two plots on the linnetIO page | `src/plots.Rmd` |
| A guide, help page, or the news of linnetIO | the linnetIO repository |
| The Concord or Squawkbox docs | their repositories |
| Colors and layout | `docs/assets/site.css` |

Then build the site. Keep the repositories `concord` and `squawkbox` beside this
one.

```bash
Rscript build.R ../../linnetio
```

The build runs the example of every help page, writes all pages, and stops when
a link inside the site leads nowhere. It needs R with linnetIO, pkgdown's helper
`downlit`, `knitr`, `rmarkdown`, `ragg`, `xml2`, `yaml`, and `jsonlite`, and it
needs pandoc.

Two switches at the top of `build.R` follow linnetIO: set `on_cran` to `TRUE`
when the package is on CRAN, and `repo_public` to `TRUE` when its repository is
public.

`src/answers.R` makes the example answers and their figures. `src/card.html` is
the picture that other sites show beside a link. `local.R` holds settings of the
maintainer and is not in the repository.

## Publish

GitHub Pages serves the folder `docs/` of the branch `main`, and `docs/CNAME`
names the domain. A push to `main` publishes the site.
