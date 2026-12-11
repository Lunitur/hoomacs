# Hoomacs

Search Haskell APIs from Emacs by function name, approximate type signature, or package filter. Searches run in the background. The results buffer shows declarations in Hoogle’s rank order with their modules, packages, and short documentation previews. Entries with the same declaration and documentation in different modules of a package share one result. Open it to see the Haddock links for each module.

## Install

Requires Emacs 29.1 or later built with libxml2. Evaluate the following in your init file, using the path to this checkout.

```elisp
(add-to-list 'load-path "/path/to/hoomacs")
(autoload 'hoogle "hoogle" "Search Haskell APIs." t)
```

Run `M-x hoogle` and try `map`, `Ord a => [a] -> [a]`, or `lookup +containers`. The prompt offers the active region or the symbol at point when available.

## Keys

| Key | Action |
| --- | --- |
| `n` / `p`, `TAB` / `S-TAB` | Move between results |
| `RET` | Read the Haddock excerpt in Emacs |
| `o` | Visit the result’s original Haddock page |
| `w` | Copy the declaration to the kill ring |
| `s` | Start another search |
| `g` | Refresh the current search |
| `q` | Quit the window |

Queries go to the public Hoogle server by default. To use your own index, set `hoogle-server-url` to the URL of a running Hoogle server. Customize `hoogle-result-limit` to fetch more than 30 matches per query.

```elisp
(setq hoogle-server-url "http://localhost:8080/")
```
