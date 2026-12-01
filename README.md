Home: https://thenitinprakash.com

Build: `bundle exec jekyll build`

Server: `bundle exec jekyll serve`

## Deployment

The site is built and deployed by `.github/workflows/pages.yml` on pushes to
`master` (or manually through the Actions tab). The workflow uses the latest
Ruby 3.2 patch release supported by the runner and `Gemfile.lock` for the
Ruby dependencies. Local Ruby is selected separately by `.ruby-version`.

In GitHub **Settings → Pages → Build and deployment**, set **Source** to
**GitHub Actions**. Do not use the built-in branch-based Jekyll build: its legacy
Sass compiler does not support this theme's `@use` and `@forward` rules.
