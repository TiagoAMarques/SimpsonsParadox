# Simpson's paradox in ecology

An interactive teaching app that illustrates Simpson's paradox using a simulated ecological survey of vegetation cover and ground-beetle abundance across three habitat conditions.

## Open the app

**[Launch the Simpson's paradox ecology app](https://tiagoamarques.github.io/SimpsonsParadox/)**

The source code is available in this [GitHub repository](https://github.com/TiagoAMarques/SimpsonsParadox).

The app contrasts:

- a pooled regression that ignores habitat;
- habitat-specific regressions; and
- a regression adjusted for habitat.

Students can change the strength of habitat confounding, the true within-habitat slope, sampling variation, sample size and simulation seed.

## Why Shinylive?

An ordinary Shiny app requires a continuously running R server. This repository uses [Shinylive](https://posit-dev.github.io/r-shinylive/), which runs Shiny and R inside the visitor's browser through WebAssembly. The exported site is therefore compatible with GitHub Pages.

The first load is larger than a conventional static page because the browser must download the WebAssembly runtime. After loading, the simulation runs locally and no observations are sent to a server.

## Run locally as an ordinary Shiny app

```r
shiny::runApp()
```

## Preview the Shinylive version locally

```r
install.packages("shinylive")
shinylive::export(".", "site")
httpuv::runStaticServer("site")
```

Do not export into the application directory itself. The generated `site/` directory is ignored by Git because GitHub Actions creates it during deployment.

## Deploy with GitHub Pages

1. Create a GitHub repository and copy these files into its root.
2. Commit and push to the `main` branch.
3. In the repository, open **Settings > Pages**.
4. Under **Build and deployment**, choose **GitHub Actions** as the source.
5. Open **Actions** and follow the `Deploy Shinylive app to GitHub Pages` workflow.

The workflow also supports manual runs through **Actions > Deploy Shinylive app to GitHub Pages > Run workflow**.

## Teaching prompts

- What ecological question does the pooled slope answer?
- Why does adding habitat change the estimated vegetation-cover effect?
- Is habitat a nuisance variable, a design variable, or part of the ecological question?
- What happens to the reversal when habitats overlap strongly in vegetation cover?
- How do sample size and sampling variation affect the stability of the apparent paradox?

## Repository structure

```text
.
|-- app.R
|-- README.md
|-- LICENSE
|-- .gitignore
`-- .github/
    `-- workflows/
        `-- deploy-pages.yml
```

## Licence

MIT. See `LICENSE`.
