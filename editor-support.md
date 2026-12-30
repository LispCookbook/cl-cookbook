---
title: Editor support
---

The editor of choice is still [Emacs](https://www.gnu.org/software/emacs/), but it is not the only one.

For newcomers to the ecosystem, we advise to first try the ICL enhanced REPL and `mine`.

Today, we have options to try Common Lisp in the browser. We'd like to
warn our readers that while these are cool, they don't offer the best
development experience that you'd have with a proper editor plugin.

## Emacs

[SLIME](https://github.com/slime/slime/) is the Superior Lisp
Interaction Mode for Emacs. It has support for interacting with a
running Common Lisp process for compilation, debugging, documentation
lookup, cross-references, and so on. It works with many implementations.

[IDEmacs](https://codeberg.org/IDEmacs/IDEmacs) is an attempt at
making Emacs beginner friendly. It ships Sly for Common Lisp. With
Emacs v29 or higher, you can try IDEmacs temporarily without messing
with your .emacs configuration, thanks to the new `--init-directory`
option. Other Emacs distributions such as [Doom](https://github.com/doomemacs/doomemacs/blob/3e15fb36d7f94f0a218bda977be4d3f5da983a71/modules/lang/common-lisp/README.org#L9) or
[Spacemacs](https://www.spacemacs.org/layers/LAYERS.html#lisp-dialects)
ship CL support (Sly and Slime, respectively).

[plain-common-lisp](https://github.com/pascalcombier/plain-common-lisp/)
is a crafted, easy-to-install Common Lisp environment for
**Windows**. It ships Emacs, SBCL, Slime, Quicklisp. It also shows how
to display GUI windows with Win32, Tk, IUP, ftw and Opengl.

[lisp-stat's Docker image](https://lisp-stat.dev/blog/2026/03/09/getting-started/) comes
with a ready-to-use Emacs:

```
$ docker run --rm -it ghcr.io/lisp-stat/ls-dev:latest ls-repl
$ emacs
… then Alt-x slime
```


<img src="assets/plain-cl-slime-interaction.png"
     style="max-width: 800px" alt="Emacs and SLIME."/>

<!-- pdf-include-start
![](assets/plain-cl-slime-interaction.png)
   pdf-include-end -->

<!-- todo: PDF generation: lacks IMG images -->


### Using Emacs as an IDE

See ["Using Emacs as an IDE"](emacs-ide.html).


## Vim & Neovim

[Slimv](https://github.com/kovisoft/slimv) is a full-blown
environment for Common Lisp inside of Vim.

[Vlime](https://github.com/vlime/vlime) is a Common Lisp dev
environment for Vim (and Neovim), similar to SLIME for Emacs and SLIMV
for Vim.

<img src="assets/slimv.jpg"
     style="width: 800px" alt="The Slimv plugin with an open REPL"/>

<!-- pdf-include-start
![](assets/slimv.jpg)
   pdf-include-end -->

[cl-neovim](https://github.com/adolenc/cl-neovim/) makes it possible to write
Neovim plugins in Common Lisp.

[quicklisp.nvim](https://gitlab.com/HiPhish/quicklisp.nvim) is a Neovim
frontend for Quicklisp.

[Slimv_box](https://github.com/justin2004/slimv_box) brings Vim, SBCL, ABCL,
and tmux in a Docker container for a quick installation.

See also:

* [Lisp in Vim](https://susam.net/blog/lisp-in-vim.html) demonstrates usage and
  compares both Slimv and Vlime

## Mine: single-download IDE for Common Lisp and Coalton

`mine` is a brand new (released in April of 2026) terminal-based IDE
for *both* Common Lisp and [Coalton](https://coalton-lang.github.io/)
(the statically typed functional superset of Common Lisp).

> `mine` is a complete, single-download application that comes with everything needed to experience the interactive and incremental development programming workflow, including hot-reloading and on-the-fly debugging, that Lisp programmers often refer to as the differentiating feature of the ecosystem.

⚠️ Mine versions from v0.1.0, released December 17th of 2026, ship with
the Miser implementation and not SBCL. As a result, it can't load some
libraries any more, including widespread ones like Bordeaux Threads,
until the upstream patches are merged (and, optionally, Quicklisp is
updated). You can track progress
[here](https://github.com/coalton-lang/miser/issues/29).


- [Mine's homepage](https://coalton-lang.github.io/mine/)
  - 👉 [download the latest release for Windows, MacOS and GNU/Linux](https://github.com/coalton-lang/coalton/releases/latest)
- [Introducing mine, a Coalton and Common Lisp IDE](https://coalton-lang.github.io/20260424-mine/)
- youtube: [video presenting `mine`](https://www.youtube.com/watch?v=qe3vDKQShKs)

<img src="https://coalton-lang.github.io/20260424-mine/mine-screenshot.png"
     style="width: 80%" alt="The beginner friendly mine editor."/>

`mine` features:

- Inline **diagnostics**, from critical errors to harmless optimization notes
- Integrated **debugger** with readable backtraces
- Jump-to-definition (the Lisper-favorite meta-dot)
- **Autocomplete** that is aware of package nicknames
- Real-time display of argument lists and function types
- Syntax highlighting
- Auto-indentation
- Structural editing
- **Project creation** and setup
- Built-in **Quicklisp setup**
- Native code compiler and executable builder

Check it out.

Also please note that `mine` is different:

> mine is supposed to be as easy as the QBASIC or the Borland Turbo products of yore


## Pulsar (ex Atom)

See [SLIMA](https://github.com/neil-lindquist/slima). This package
allows you to interactively develop Common Lisp code, turning Atom, or
now [Pulsar](https://github.com/pulsar-edit/pulsar), into a pretty
good Lisp IDE. It features:

* REPL
* integrated debugger
  * (not a stepping debugger yet)
* jump to definition
* autocomplete suggestions based on your code
* compile this function, compile this file
* function arguments order
* integrated profiler
* interactive object inspection.

It is based on the Swank backend, like Slime for Emacs.

**Important notice**: at the time of writing, SLIMA doesn't work with the latest Slime sources. We tested it successfully with [Slime 2.27](https://github.com/slime/slime/releases/tag/v2.27). It worked with SBCL 2.5.8 and SBCL 2.1.11.debian. Just follow SLIMA's documentation to set this 1 setting.

<img src="assets/atom-slime.png"
     style="width: 800px" alt="The SLIMA extension for Atom with an open Lisp REPL"/>

<!-- pdf-include-start
![](assets/atom-slime.png)
   pdf-include-end -->

## VSCode

### OLIVE (NEW as of June, 2026)

[OLIVE](https://github.com/kchanqvq/olive/) is a new (published on
June of 2026) "Old-school LIsp Vscode Extension".

It is based on interactions with the Lisp Swank server, and it features:

- the basics: code completion, syntax highlighting, go to definition, documentation on hover…
- a REPL and an interactive debugger
  - with jump to source from the stack frames, ability to see local variables, etc.
- compile current form and load files with different debug settings
- find an ASDF system definition in the current project and load it
- a macro stepper.

<img src="assets/olive-repl.png" style="max-width: 800px" alt="The new OLIVE VSCode plugin showing the REPL."/>

<!-- pdf-include-start
![](assets/olive-repl.png)
   pdf-include-end -->

OLIVE vs. Alive:

- OLIVE is based on the Swank server, like Slime in Emacs, Lem, SLIMA in Pulsar, which is more mature for Common Lisp than a Common Lisp LSP.
- Alive's REPL starts a new thread for every evaluation, which prevents doing some interactions.
- OLIVE wants to be more stable than Alive,
- and as good as Emacs and Slime as possible.


### Alive

[Alive](https://marketplace.visualstudio.com/items?itemName=rheller.alive) makes
VSCode a powerful Common Lisp development.

It is based on LSP (through cl-lsp), and currently supports:

- Syntax highlighting
- Code completion
- Code formatter
- Jump to definition
- Snippets
- REPL integration
- Interactive Debugger
  - restart frames
  - eval in frame (since v0.4.4)
- REPL history
- Inline evaluation
- Macro expand
- Disassemble
- Inspector
- Hover Text
- Rename function args and let bindings
- Code folding

<img src="assets/commonlisp-vscode-alive.png" style="width: 800px" alt="The Alive VSCode plugin showing the interactive debugger."/>

<!-- pdf-include-start
![](assets/commonlisp-vscode-alive.png)
   pdf-include-end -->

### Using VSCode with Alive

See [Using VSCode with Alive](vscode-alive.html).

### commonlisp-vscode

[commonlisp-vscode
extension](https://marketplace.visualstudio.com/items?itemName=ailisp.commonlisp-vscode)
works via the [cl-lsp](https://github.com/ailisp/cl-lsp) language server and
it's possible to write LSP client that works in other editors. It depends
heavily on [Roswell](https://roswell.github.io/Home.html). It currently
supports:

- running a REPL
- evaluate code
- auto indent,
- code completion
- go to definition
- documentation on hover

<img src="assets/commonlisp-vscode.png" style="width: 800px" alt="The VSCode extension with a Lisp REPL, code completion and a mini-map."/>


<!-- pdf-include-start
![](assets/commonlisp-vscode.png)
   pdf-include-end -->


## Intellij (new and experimental)

[SLT](https://github.com/Enerccio/SLT) is a new (published on January,
2023) plugin for the suite of JetBrains' IDEs. It uses a modified SLIME/Swank
protocol to commmunicate with SBCL, providing IDE capabilities for
Common Lisp.

It has a very good [user guide](https://github.com/Enerccio/SLT/wiki/User-Guide).

At the time of writing, for its version 0.4, it supports:

- REPL
- symbol completion
- send expressions to the REPL
- interactive debugging, breakpoints
- documentation display
- cross-references
- find symbol by name, global class/symbol search
- inspector (read-only)
- graphical threads list
- SDK support, automatic download for Windows users
- multiple implementations support: SBCL, CCL, ABCL and AllegroCL.

*warn: this plugin might not work on every Intellij releases. See also this updated fork: https://github.com/ivanbulanov/SLT/releases*

<img src="assets/jetbrains-slt.png" style="width: 800px" alt="SLT, a good Common Lisp plugin for JetBrains IDEs."/>

<!-- pdf-include-start
![](assets/jetbrains-slt.png)
   pdf-include-end -->


## Eclipse

[Dandelion](https://github.com/Ragnaroek/dandelion) is a plugin for the
Eclipse IDE.

Available for Windows, Mac and Linux, built-in SBCL and CLISP support
and possibility to connect other environments, interactive debugger
with restarts, macro-expansion, parenthesis matching,…

<img src="assets/dandelion.png" style="width: 800px" alt="Dandelion, a simple Common Lisp plugin for Eclipse"/>

<!-- pdf-include-start
![](assets/dandelion.png)
   pdf-include-end -->

## Lem

[Lem](https://github.com/lem-project/lem/) is a general-purpose
editor. It is built in Common Lisp, it is extensible interactively from the ground
up in Common Lisp, and it is tailored for Common Lisp
development. Once you install it, you can start working.
It supports [many programming languages out of the box](https://lem-project.github.io/modes/)
thanks to
its built-in LSP client: Python, Go, Rust, JS, Clojure, Kotlin, Scheme, HTML, CSS…
It has a directory mode, a good vim layer, an interactive Git mode, and more.

Its interface resembles Emacs and SLIME (same shortcuts). It comes with an
ncurses frontend, a web view and a (deprecated) SDL2 frontend.
You can download pre-built binaries for the three platforms.

<img src="assets/lem-sdl2.png"
     style="width: 800px" alt="Lem running in a SDL2 GUI."/>

<!-- pdf-include-start
![](assets/lem-sdl2.png)
   pdf-include-end -->

It can be started as a REPL right away in the terminal. Run it with:

    lem --eval "(lem-lisp-mode:start-lisp-repl t)"

So you probably want a shell alias:

    alias ilem='lem --eval "(lem-lisp-mode:start-lisp-repl t)"'

<!-- There is more: -->

<!-- * 🚀 [Lem on the cloud](https://www.youtube.com/watch?v=IMN7feOQOak) (video presentation) Rooms is a product that runs Lem, a text editor created in Common Lisp, in the Cloud and can be used by multiple users. -->
<!--   * Lem on the cloud is NEW as of April, 2024. In private beta at the time of writing. -->

See more:

- [Lem quick tour (7 minutes)](https://www.youtube.com/watch?v=Y5mo4FpatB8)


<!-- epub-exclude-start -->
<a href="https://www.youtube.com/watch?v=Y5mo4FpatB8">
 <img src="assets/lem-editor-vignette.png" style="width: 800px" title="Lem quick tour"
    alt="Lem video on Youtube."/>
</a>
<!-- epub-exclude-end -->

<!-- <img src="assets/lem1.png" style="width: 800px" title="Lem's REPL" alt="Lem running in the terminal with the Lisp REPL full screen, showing a completion window."/> -->

<!-- pdf-include-start
![](assets/lem1.png)
   pdf-include-end -->


## Sublime Text

[Sublime Text](http://www.sublimetext.com/3) has now good support for
Common Lisp.

First install the "SublimeREPL" package and then see the options
in Tools/SublimeREPL to choose your CL implementation.

Then [Slyblime](https://github.com/s-clerc/slyblime) ships IDE-like
features to interact with the running Lisp image. It is an
implementation of SLY and it uses the same backend (SLYNK). It
provides advanced features including a debugger with stack frame
inspection.

<img src="assets/editor-sublime.png"
     style="width: 800px" alt="A Lisp REPL in Sublime Text"/>

<!-- pdf-include-start
![](assets/editor-sublime.png)
   pdf-include-end -->


## LispWorks (proprietary)

[LispWorks](http://www.lispworks.com/) is a Common Lisp implementation that
comes with its own Integrated Development Environment (IDE) and its share of
unique features, such as the CAPI GUI toolkit. It is **proprietary** and
provides a **free limited version**.

You can [read our LispWorks review here](lispworks.html).

<img src="assets/lispworks/two-sided-view.png" style="width: 800px" title="The LispWorks IDE" alt="The LispWorks listener and the editor in the Mate desktop environment"/>

<!-- pdf-include-start
![](assets/lispworks/two-sided-view.png)
   pdf-include-end -->

## Zed (new as of 2026)

[zed-cl](https://github.com/etyurkin/zed-cl) is an extension for the [Zed](https://zed.dev) editor.

It provides:

- smart type-aware code completion
- smart parameter completion (includes type information when available)
- LSP, tree-sitter
- Jupyter REPL integration
- rainbow brackets support

zed-cl ships releases for Linux, MacOS and Windows.

*This extension was assembled with the help of LLMs*.


## Geany (experimental)

[Geany-lisp](https://github.com/jasom/geany-lisp) is an experimental
lisp mode for the [Geany](https://geany.org/) editor. It features completion of symbols,
smart indenting, jump to definition, compilation of the current file and
highlighting of errors and warnings, a REPL, and a project skeleton creator.

<img src="assets/geany.png" style="width: 800px" alt="The Geany Lisp plugin showing compilation warnings"/>

<!-- pdf-include-start
![](assets/geany.png)
   pdf-include-end -->


## Notebooks

[live JupyterLite playground](https://wiki3-ai.github.io/jscl-kernel/) (a WASM powered Jupyter running in the browser). Project source: [jscl-kernel](https://github.com/wiki3-ai/jscl-kernel).

[common-lisp-jupyter](https://github.com/yitzchak/common-lisp-jupyter) is a Common Lisp
kernel for Jupyter notebooks.

You can [see a live Jupyter notebook written in Lisp here](https://nbviewer.jupyter.org/github/yitzchak/common-lisp-jupyter/blob/master/examples/about.ipynb). It is easy to install (Roswell, repo2docker and Docker recipes).

<img src="assets/jupyterpreview.png"
     style="width: 800px" alt="A Jupyter notebook running a Common Lisp kernel, exploring the Lorentz system of differential equations, showing a colorful 3D plot with interactive controls (note: the code in the screenshot is actually not Lisp!)"/>

<!-- pdf-include-start
![](assets/jupyterpreview.png)
   pdf-include-end -->

<!-- There was also [Darkmatter](https://github.com/tamamu/darkmatter), a notebook-style Common Lisp environment, built in Common Lisp. -->


## REPLs

### ICL - featureful enhanced REPL for the terminal (NEW)

[ICL](https://github.com/atgreen/icl), Interactive Common Lisp, is an
enhanced REPL for the terminal. It works with any implementation you
have on your system. It brings a *lot* of nice features, such as:

- easy to use terminal-based REPL (code completion, etc)
- browser REPL
  - with a packages and systems browser,
  - documentation browser
  - inspector
  - variable "watcher"
  - data visualization
  - flame graph profiling
- integration with Emacs and Slime or SLY, so you can control the browser-based tools from your favorite editor.

It comes with pre-built binaries. Try it out!

<!-- epub-exclude-start -->

![](https://raw.githubusercontent.com/atgreen/icl/master/assets/terminal-demo.gif)

![](https://raw.githubusercontent.com/atgreen/icl/master/assets/browser-demo.gif)

<!-- epub-exclude-end -->

### cl-repl - a simple readline-based ipython-like REPL

[cl-repl](https://github.com/lisp-maintainers/cl-repl) is an ipython-like REPL. It supports symbol completion, magic and shell commands, multi-line editing, editing command in a file and a simple debugger.

It is available as a binary.


<img src="assets/cl-repl.png"
     style="width: 500px" alt="cl-repl 0.4.1 runnning in the terminal, built with Roswell, featuring multi-line prompts and syntax highlighting."/>

<!-- pdf-include-start
![](assets/cl-repl.png)
   pdf-include-end -->

## WASM: Common Lisp in the browser

> ⚠ While these projects allow to run CL in the browser, they don't
> represent the best-in-class developer experience of a properly
> configured editor plugin.

- [Miricl](https://github.com/ak-coram/miricl) playground: [https://ak-coram.github.io/miricl/](https://ak-coram.github.io/miricl/)

- ICL in the browser: [https://atgreen.github.io/evergreen/icl/](https://atgreen.github.io/evergreen/icl/) (30MB)
  - "ICL normally needs a web server, a WebSocket, threads and a second Lisp reached through Slynk. A web page has none of those, so the port loads ICL's source unchanged on small stand-ins and evaluates in the same image. You get the editor, package browser, inspector, class graphs and notebooks, and with Lisp-Stat in the image you can drop a CSV file into a notebook and get a data frame with a table and a chart."
  - "The profiler, coverage, ,sql, and a few more features don't work there."

See also the JupyterLite notebook linked above.


## Others

There are some more editors out there, more or less discontinued, and
free versions of other Lisp vendors, such as Allegro CL.

See also [CLOG](https://github.com/rabbibotton/clog), the Common Lisp
Omnificent GUI, a web-based GUI builder that comes with a Lisp editor.
