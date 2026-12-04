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
    nix-build -A image.wasm                        # OCI image (docker load < result)

On macOS, `scripts/build-image` runs that build in the dev container and
writes `image-<arch>.tar.gz` to the project root:

    scripts/build-image            # arm64, for local use
    scripts/build-image --amd64    # x86_64, for GKE's AMD nodes

`--amd64` builds in a separate x86_64 container under Rosetta (install it with
`softwareupdate --install-rosetta`, then `orb config set rosetta true` in
OrbStack). On x86_64 the compilers and most libraries come from the
reflex-frp binary cache, so a first build takes minutes; on arm64 nothing is
cached and the first build compiles GHC, clang and the WASM GHC (hours, and
over 16 GB of RAM for clang). Before bumping `deps/obelisk`, check that the
new revision is cached: `scripts/dev-container --amd64 --no-shell nix-build
-A image.wasm --dry-run` should list only this project's packages and a few
libraries under "will be built".

`image.wasm` is defined in `default.nix`: about 100 MB unpacked (28 MB
compressed), against 400 MB for obelisk's `haskell-nix.containerImage.wasm`,
which also bundles every glibc locale and GNU tar. It holds the server with
a stripped binary and CA certificates, and sets `LANG=C.UTF-8`, which glibc
provides without locale files. It has no shell or tar, so `kubectl exec` and
`kubectl cp` don't work in it.

The image runs `/app/backend --port=8000`.

The frontend connects its websocket to the host that served the page (`ws://`
or `wss://` to match), so one image works behind any hostname or ingress.

### Board storage

Boards live in the backend's memory while in use and are saved every 60
seconds, and on SIGTERM/SIGINT, to one of:

| Environment | Store |
|---|---|
| `BOARD_BUCKET=<bucket>` | Google Cloud Storage, as `boards/<board>.json`, authenticated with the pod's Workload Identity |
| `BOARD_BUCKET` + `STORAGE_EMULATOR_HOST=<host:port>` | A GCS emulator such as [fake-gcs-server](https://github.com/fsouza/fake-gcs-server), without credentials |
| neither (default) | Files in `BOARD_DIR` (default: the working directory) |

If a saved board can't be read, the connection fails instead of opening an
empty board that would be saved over it.

### Deploying to GKE Autopilot

Board state is in memory, so run **exactly one replica**, and make sure the old
pod has exited before the new one starts: `strategy: Recreate`. Kubernetes
sends SIGTERM and waits 30 seconds (`terminationGracePeriodSeconds`), which is
when the backend saves every changed board.

One-time setup (replace the placeholders):

    # Bucket, with boards deleted 90 days after their last save
    gcloud storage buckets create gs://BUCKET --location=REGION --uniform-bucket-level-access
    gcloud storage buckets update gs://BUCKET --lifecycle-file=deploy/gcs-lifecycle.json

    # A Kubernetes service account for the pod, allowed to read and write
    # objects in the bucket through Workload Identity (always on in Autopilot)
    kubectl create serviceaccount reflex-retro --namespace NAMESPACE
    gcloud storage buckets add-iam-policy-binding gs://BUCKET \
      --role=roles/storage.objectUser \
      --member=principal://iam.googleapis.com/projects/PROJECT_NUMBER/locations/global/workloadIdentityPools/PROJECT_ID.svc.id.goog/subject/ns/NAMESPACE/sa/reflex-retro

Then in the Deployment's pod spec, set `serviceAccountName: reflex-retro` and
the `BOARD_BUCKET` environment variable. Every save replaces the board's
object, so the lifecycle rule deletes only boards untouched for 90 days; keep
object versioning off, or old versions would be kept as well.

