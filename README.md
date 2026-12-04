# Reflex Retro

A web app for facilitating team retrospectives using the reflex framework.

Built on [Obelisk](https://github.com/obsidiansystems/obelisk) v2 (GHC 9.14,
WASM frontend), which is vendored as a git submodule at `deps/obelisk`. Clone
with submodules:

    git clone --recurse-submodules <repo>
    # or, in an existing checkout:
    git submodule update --init --recursive

### Development

Obelisk v2's nix builds support Linux only. On macOS, use the dev container
(needs OrbStack or Docker Desktop):

    scripts/dev-container ob-run      # dev server on http://localhost:8000
    scripts/dev-container ob-repl     # GHCi over backend, common and frontend
    scripts/dev-container             # interactive nix shell
    scripts/dev-container --stop      # remove the container (keeps the nix cache)

On Linux, use the nix shell directly: `nix-shell -A haskell-nix`, then `ob-run`.

`ob-run` rebuilds and restarts on each change to a `.hs`, `.cabal` or
`.project` file. Nix only sees files that git tracks, so `git add` new files
before entering the shell.

Static assets live in `static/src` and are referenced with
`static @"main.css"`.

### Building

    nix-build -A haskell-nix.serverExe.wasm        # server + assets
    nix-build -A haskell-nix.containerImage.wasm   # OCI image (docker load < result)

The image runs `/app/backend --port=8000` with `/app` as its working
directory. Boards are saved as `saved-state-<board>.json` in that working
directory, which also holds the binary and assets, so they do not survive a
container restart yet.

The frontend builds its websocket URL from `config/common/route`, which is
baked into the build: set it to the public URL before building for
deployment.
