# Installation

## Quick install (Linux x86-64)

The installer downloads the latest release, the compiler and its standard
library, into `~/.zeru`:

```sh
curl -fsSL https://raw.githubusercontent.com/Miguevrgo/Zeru/main/install.sh | bash
export PATH="$HOME/.zeru/bin:$PATH"   # add this line to your ~/.bashrc or ~/.zshrc
```

Zeru runs on Linux x86-64. Programs are linked with your system's C
compiler (`cc`), which only acts as the linker.

`zeru update` then installs the build of `main`'s latest commit, and
`zeru update --stable` the latest release.

## Building from source

Zeru is under active development, so `main` is ahead of the latest release.
To build it you need:

### Prerequisites

* Rust (latest stable), the language the compiler is written in
* LLVM 23
* A C compiler (`cc`), only as the linker: programs Zeru builds are static
  and use no C library

### Building

With those installed, clone the repository and build it:

```sh
git clone git@github.com:Miguevrgo/Zeru.git
cd Zeru
cargo build --release
```

The compiler is then `./target/release/zeru`. It uses the `std/` folder in
the closest directory above its executable, so this one uses the
repository's standard library. Set `ZERU_STD_PATH` to use another one.

## Editor Support

Neovim gets a plugin with a language server: errors as you type and on save,
hover with documentation, go to definition, references and rename across the
project, completion ranked by the expected type, inferred types, code actions
and Tree-sitter highlighting. With [lazy.nvim](https://github.com/folke/lazy.nvim):

```lua
{ "Miguevrgo/zeru-editors", lazy = false }
```

On first use it downloads and verifies a prebuilt server and grammar for Linux
or macOS (x64 or ARM64): no Rust or Node needed.

Emacs (eglot), Kakoune (kakoune-lsp), VS Code and Helix get the same language
server; Vim gets highlighting. Setup for every editor:

[github.com/Miguevrgo/zeru-editors](https://github.com/Miguevrgo/zeru-editors)
