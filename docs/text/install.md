# Installation

## Download the Uiua Interpreter

`INSTALL TABLE`

If your OS is supported, then all versions of the Uiua interpreter can also be downloaded from the [releases](https://github.com/uiua-lang/uiua/releases) page.

Simply unzip the archive and execute the binary from the terminal to run the Uiua interpreter.

It is recommended to edit your `PATH` environment variable to make the `uiua` command available everywhere.

### Updating

Once installed, you can use `uiua update` to update the Uiua interpreter.

An interpreter binary will be downloaded and installed.

- `uiua update` installs the latest full release.
- `uiua update pre` install the latest pre-release (which may be a full release).
- `uiua update main` installs the latest `main` branch build.
- Adding the `--check` flag to any of these checks for an update without downloading or installing.

## Build from Source

The native Uiua interpreter can be installed via Cargo.

This requires a [Rust](https://www.rust-lang.org/tools/install) installation (>=1.88).

Once you have that, run one of the following commands:

```sh
cargo install uiua -F full
```

```sh
cargo install uiua
```

On Linux, install the required development libraries before running Cargo. For the default features on Debian or Ubuntu:

```sh
sudo apt install libx11-dev libffi-dev
```

Other Linux distributions need the equivalent packages from their package manager.

The `-F full` flag enables all optional features. If you need more control over which features are installed, enable only the ones you want by passing `--features <feature>`:

- `full` - Enables all optional features below. On Debian or Ubuntu, install the default and optional dependencies together:

  ```sh
  sudo apt install libx11-dev libffi-dev libasound2-dev libudev-dev pkg-config libjpeg-dev libclang-dev
  ```

- `audio` - Enables audio system functions.

  Additional dependencies on Debian or Ubuntu:

  ```sh
  sudo apt install libasound2-dev libudev-dev pkg-config
  ```

- `webcam` - Enables webcam system functions.

  Additional dependencies on Debian or Ubuntu (including libclang for generating Video4Linux bindings):

  ```sh
  sudo apt install libjpeg-dev libclang-dev
  ```

- `window` - Enables output in a window.

If you want the most recent development version of Uiua, you can install from the git repository.

```sh
cargo install --git https://github.com/uiua-lang/uiua uiua
```

## Fonts

[Uiua386](https://github.com/uiua-lang/uiua/blob/main/src/assets/Uiua386.ttf) is the only font that is updated alongside the language itself. It is a heavily modified version of BQN386. Thanks to Gifti for doing the original redesign!

Other fonts will work, but they may look odd in some cases, especially if they do not have every glyph.

## Editor Support

An official [Uiua language extension for VSCode](https://marketplace.visualstudio.com/items?itemName=uiua-lang.uiua-vscode) is available.

For Zed, an official [Uiua extension](https://zed.dev/extensions/uiua) is available.

For Vim/Neovim, Apeiros-46B maintains a [Uiua syntax highlighting plugin](https://github.com/Apeiros-46B/uiua.vim).

For Vim, 0racle maintains a [Uiua plugin](https://github.com/0racle/uiua.vim).

Language support in Neovim is easy with [nvim-lspconfig](https://github.com/neovim/nvim-lspconfig).

For Emacs, crmsnbleyd maintains a [Uiua mode](https://github.com/crmsnbleyd/uiua-ts-mode).

For Nano, cqn-brwpna9 maintains a [nanorc for uiua](https://github.com/cqn-brwpna9/uiua-nano-config).

These require Uiua to be installed and in your `PATH`.

## Basic Usage

Running just `uiua` will display the help message if there are no `.ua` files in the directory.

You can initialize a `main.ua` with `uiua init`.

Once a `.ua` file exists, running `uiua` will begin watching the directory for changes. If you edit and save a `.ua` file, the interpreter will automatically format and run it.

You should configure your editor so that it automatically reloads files if they change on disk. This will allow you to see the formatted file as soon as it is saved.

Use `uiua <PATH>` or `uiua run [PATH]` to format and run a file without watching it.

Use `uiua fmt [PATH]` to format a file without running it.

Use `uiua test [PATH]` to run tests.

Use `uiua module update` to update Git modules.

## The Output Window

If you download the native interpreter from the [releases page](https://github.com/uiua-lang/uiua/releases), or if you build it from source with either the `window` or `full` features, you will have the option to show the output of a program (and certain system functions) in a window.

The window shows not only basic arrays, but images, gifs, and audio as well.

The window will be shown if you run any of the following commands:

```sh
uiua -w
uiua run -w <PATH>
uiua watch -w
```

It can also be enabled by default if you set the `UIUA_WINDOW` environment variable to `1`.

The remaining arguments after a program finishes will be shown in the window. In addition, the [`&s`](), [`&ims`](), [`&gifs`](), and [`&ap`]() functions will all show their output in the window.

## Running the Site Locally

This website is a static, single-page application. As such, it can be built and run locally, without connecting to a server.

To do this, you will need [Rust](https://www.rust-lang.org/tools/install) installed. You will also need the [Uiua repository](https://github.com/uiua-lang/uiua) cloned locally.

You need to have both [Trunk](https://trunk-rs.github.io/trunk/) and the `wasm32-unknown-unknown` target installed. To get both of these, run:

```sh
cargo install trunk
rustup target add wasm32-unknown-unknown
```

Then, from the root of the Uiua repository, run:

```sh
cd site
trunk serve
```

The site will be available at `http://localhost:8080`.
