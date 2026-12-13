# Elm interest calculator

An app for calculating compounded interest combined with monthly saving.

A copy of [Rikatillsammans compunded interest calculator](https://rikatillsammans.se/verktyg/kalkylator-rakna-pa-ranta-pa-ranta/), with the added functionality to store your settings as query parameters, mening you can bookmark the site with your settings and share them with anyone.

Built using [Elm](https://elm-lang.org/)

## Development

```sh
npm install
npm run dev      # start the Vite dev server
npm test         # run the Elm tests
npm run review   # run elm-review
npm run build    # build a minified app into dist/
```

## Keeping this repo up to date with the template

This repo was made from [elm-template](https://github.com/Qluxzz/elm-template). The `upstream` remote is already added.

```sh
git fetch upstream
git config rerere.enabled true    # remembers conflict resolutions between merge

# Only the first merge needs --allow-unrelated-histories
git merge upstream/main --allow-unrelated-histories
```

After the first merge, update with `git merge upstream/main`.
