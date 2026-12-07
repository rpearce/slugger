# slugger

Clean URI slugs for Haskell

Convert multi-language text to a US-ASCII, lowercase, hyphenated, URI-friendly "slug".

[![built with nix](https://builtwithnix.org/badge.svg)](https://builtwithnix.org)

## Usage

### Library

There are `Data.Text` and `Data.String` library interfaces to `slugger` that
have plenty of examples in [`the test file`](./test/SluggerTest.hs), and here
are some simple examples.

Example of `Data.String.Slugger`:

```haskell
import qualified Data.String.Slugger as SluggerString

SluggerString.toSlug "Hey there,   world!"
-- "hey-there-world"

SluggerString.toSlug "GARÇON - déjà , Forêt — Zoë"
-- "garcon-deja-foret-zoe"
```

Example of `Data.Text.Slugger`:

```haskell
import qualified Data.Text as T
import qualified Data.Text.Slugger as SluggerText

SluggerText.toSlug (T.pack "Hey there,   world!")
-- "hey-there-world"

SluggerText.toSlug (T.pack "GARÇON - déjà , Forêt — Zoë")
-- "garcon-deja-foret-zoe"
```

### Executable

```sh
λ slugger "Hey there,   world!"
hey-there-world

λ slugger "Pijamalı hasta yağız şoföre çabucak güvendi"
pijamali-hasta-yagiz-sofore-cabucak-guvendi
```

## Language Support

These are the languages that are currently tested and therefore marked as
supported. Contributions are welcome for more extensive tests or tests for
additional languages.

* Dansk    (Danish)
* Deutsch  (German)
* English
* Español  (Spanish)
* Français (French)
* Íslenska (Icelandic)
* Italiano (Italian)
* Polski   (Polish)
* Suomi    (Finnish)
* Svenska  (Swedish)
* Türkçe   (Turkish)

## Development

You need [nix](https://nixos.org/download.html) with
[flakes](https://nixos.wiki/wiki/Flakes) enabled. Everything comes from the
pinned nixpkgs and its binary cache, so there are no extra caches to trust.

Try the project executable via a nix flake app:

```sh
λ nix run . "Testing 1,2,3"
testing-1-2-3
```

Get into a nix dev environment (GHC with slugger's dependencies, `cabal`,
Haskell Language Server, `hlint`, `ormolu` and a Hoogle database for `.ghci`'s
`:hoogle` and `:doc`):

```sh
λ nix develop
[nix]λ
```

Build the project, which also runs the tests and builds the Haddock docs:

```sh
[nix]λ nix build
```

Check the flake (builds and tests slugger) and format the Nix files:

```sh
[nix]λ nix flake check
[nix]λ nix fmt
```

After changing dependencies in `slugger.cabal`, regenerate the Nix derivation
that `flake.nix` builds:

```sh
[nix]λ cabal2nix . > slugger.nix
```

Run the tests from the shell:

```sh
[nix]λ cabal test --test-show-details=streaming --test-option=--color
```

Run the tests from GHCi:

```sh
[nix]λ cabal repl slugger-test
[ghci]λ :main
# test output prints here

# make some changes, then...
[ghci]λ :reload
[ghci]λ :main
```

### Editor integration (HLS)

[Haskell Language Server](https://github.com/haskell/haskell-language-server)
needs to run inside the nix dev shell, which provides the matching GHC,
slugger's dependencies, HLS and `hlint`. Two ways to wire that up:

* **VS Code: Nix Env Selector (simplest).** Install the [Nix Env
  Selector](https://marketplace.visualstudio.com/items?itemName=arrterian.nix-env-selector)
  extension. This repo's `.vscode/settings.json` already points it at
  `shell.nix`, which re-exports the flake's dev shell.
* **Any editor or terminal: direnv.** Install [`direnv`](https://direnv.net)
  and [`nix-direnv`](https://github.com/nix-community/nix-direnv), then run
  `direnv allow` in this directory. The bundled `.envrc` (`use flake`) loads
  the dev shell in your terminal and in any editor with direnv integration
  (Emacs `envrc`, vim, etc.).

Both reuse the single dev shell defined in `flake.nix`. The dev shell doesn't
build slugger itself, so it still loads while the code doesn't compile.

On first open, VS Code recommends the
[Haskell](https://marketplace.visualstudio.com/items?itemName=haskell.haskell)
and Nix Env Selector extensions. `.vscode/settings.json` sets
`haskell.manageHLS` to `"PATH"` so the Haskell extension uses HLS from the dev
shell rather than downloading its own. That HLS bundles **hlint**, so lint
diagnostics and "Apply hint" code actions appear automatically. Add a
`.hlint.yaml` at the repo root to customize the hlint rules.
