# Editor support

Syntax highlighting support for `.ivy` files [Helix, VSCode, Neovim and Vim]. We provide a
[tree-sitter](https://tree-sitter.github.io/) grammar in
[`tree-sitter-ivy/`](tree-sitter-ivy/) for editor support and; and a fallback vimscript for Neovim and Vim that uses regex-based syntax files in [`nvim/`](nvim/).

| Editor        | Status                                       | Source            |
| ------------- | -------------------------------------------- | ----------------- |
| [Helix](#helix) | Syntax highlighting                          | `tree-sitter-ivy/` |
| [Neovim](#neovim-tree-sitter) | Syntax highlighting (tree-sitter)            | `tree-sitter-ivy/` |
| [Neovim, Vim](#neovim-and-vim-regex-based) | Syntax highlighting (regex fallback)         | `nvim/`           |
| [VS Code](#vs-code) | Syntax highlighting |                   |

## Setup Instructions

### Helix

**Prerequisites:** Helix, a C compiler, and the tree-sitter CLI
(`cargo install tree-sitter-cli`).

1. Generate the parser:

   ```sh
   cd editors/tree-sitter-ivy
   tree-sitter generate
   ```

2. Add Ivy to `~/.config/helix/languages.toml`.

   ```toml
   [[language]]
   name = "ivy"
   scope = "source.ivy"
   file-types = ["ivy"]
   roots = []
   comment-tokens = ["--"]
   block-comment-tokens = { start = "{-", end = "-}" }
   indent = { tab-width = 2, unit = "  " }

   [[grammar]]
   name = "ivy"
   source = { path = "/path/to/ivy/editors/tree-sitter-ivy" }
   ```

3. Build the grammar:

   ```sh
   mkdir -p ~/.config/helix/runtime/grammars
   hx --grammar build
   ```

4. Link the highlight queries:

   ```sh
   mkdir -p ~/.config/helix/runtime/queries
   ln -s /path/to/ivy/editors/tree-sitter-ivy/queries \
         ~/.config/helix/runtime/queries/ivy
   ```

   Helix ships queries only for its built-in languages, so Ivy's come from this repo.

```sh
hx --health ivy
# `Tree-sitter parser` and `Highlight queries` should both show ✅.
```

### Neovim (tree-sitter)

**Prerequisites:** Neovim 0.11 or later, a C compiler, and the tree-sitter CLI (`cargo install tree-sitter-cli`).

1. Build the parser into Neovim's data directory (which is on the runtimepath by default):

   ```sh
   cd editors/tree-sitter-ivy
   tree-sitter build -o ~/.local/share/nvim/site/parser/ivy.so
   ```

2. Link the Neovim highlight query, replacing `/path/to/ivy` with the absolute path to your checkout:

   ```sh
   mkdir -p ~/.local/share/nvim/site/queries
   ln -s /path/to/ivy/editors/tree-sitter-ivy/queries/nvim \
         ~/.local/share/nvim/site/queries/ivy
   ```

   This is `queries/nvim/highlights.scm`, not the Helix
   `queries/highlights.scm`. Neovim uses different capture names, and when
   two patterns match the same node the last one wins (Helix uses the
   first), so the patterns are in the opposite order.

3. Add this to `~/.config/nvim/init.lua` to detect `.ivy` files and start
   tree-sitter highlighting for them:

   ```lua
   vim.filetype.add({ extension = { ivy = "ivy" } })
   vim.api.nvim_create_autocmd("FileType", {
     pattern = "ivy",
     callback = function() vim.treesitter.start() end,
   })
   ```

Open a `.ivy` file and run `:Inspect` on a function name; it should list a
`@function` or `@function.call` capture under `Treesitter`.
`vim.treesitter.start()` turns off regex syntax for the buffer, so this works
with or without `editors/nvim/` on the runtimepath.

### Neovim and Vim (Regex Based)

Put `editors/nvim/` on your runtime path. It holds two files:

- `ftdetect/ivy.vim` sets the filetype to `ivy` for `*.ivy` files.
- `syntax/ivy.vim` highlights keywords, types and constructors, function
  names after `fn`, `__` intrinsics, literals, operators, and line and nested
  block comments.

**Neovim:** add this to `~/.config/nvim/init.lua`, replacing `/path/to/ivy`
with the absolute path to your checkout:

```lua
vim.opt.runtimepath:append("/path/to/ivy/editors/nvim")
```

**Vim:** add this to `~/.vimrc`, before any `filetype` or `syntax` command:

```vim
set runtimepath+=/path/to/ivy/editors/nvim
```

Open a `.ivy` file and run `:set filetype?`; it should print `filetype=ivy`.

The syntax file sets fixed colors for keywords, operators, booleans,
intrinsics and types (magenta and yellow), so those ignore your colorscheme.
Everything else links to standard groups (`Function`, `String`, `Comment`,
and so on) and follows it.

These are regex rules, not the tree-sitter grammar, so they don't use the
grammar's structure. For example, they highlight function names only where
they're declared, not where they're called. Neovim users can use the
tree-sitter grammar instead; see [Neovim (tree-sitter)](#neovim-tree-sitter).

### VS Code

VS Code relies on the
[tree-sitter-vscode](https://marketplace.visualstudio.com/items?itemName=AlecGhost.tree-sitter-vscode)
extension (`AlecGhost.tree-sitter-vscode`) with a WebAssembly build of the
parser.

**Prerequisites:** VS Code with that extension installed, the tree-sitter CLI
0.27 or later (`cargo install tree-sitter-cli`), and Node.js.

1. Generate the parser and build it to WebAssembly:

   ```sh
   cd editors/tree-sitter-ivy
   tree-sitter generate --abi 15
   tree-sitter build --wasm
   ```

   `generate` rewrites the committed files in `src/`; check `git status`
   before committing.

2. Point the extension at the `.wasm` file and the highlights query in your
   VS Code `settings.json`, replacing `/path/to/ivy` with the absolute path to
   your checkout:

   ```json
   {
     "tree-sitter-vscode.languageConfigs": [
       {
         "lang": "ivy",
         "parser": "/path/to/ivy/editors/tree-sitter-ivy/tree-sitter-ivy.wasm",
         "highlights": "/path/to/ivy/editors/tree-sitter-ivy/queries/highlights.scm"
       }
     ]
   }
   ```

## Contributing

To change the grammar:

1. Edit `grammar.js`.
2. Run `tree-sitter generate`. It must report no conflicts.
3. Check a sample parses without `ERROR` or `MISSING` nodes:
   `tree-sitter parse example.ivy`.
4. Check the queries still load: `tree-sitter query queries/highlights.scm example.ivy`.
5. Commit `grammar.js` and `src/` together. Helix (with a `git` source),
   Neovim and the bindings compile `src/` directly and never run
   `tree-sitter generate`, so `src/` must always match `grammar.js`.

When editing `queries/highlights.scm`, keep specific patterns above general
ones. Helix uses the first pattern that matches, so the catch-all
`(identifier) @variable` stays at the bottom. Make the matching change in
`queries/nvim/highlights.scm`, where the order is reversed: Neovim uses the
last pattern that matches, so the catch-all stays at the top.
