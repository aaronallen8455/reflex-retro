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

In development everyone is signed in as `dev@example.com` (set
`AUTH_DEV_USER` to change it) and anyone can create boards (set
`BOARD_CREATORS` to restrict it); see [Sign-in and board
access](#sign-in-and-board-access). Running the image locally needs
`-e AUTH_DEV_USER=you@example.com`, or every board is refused.

`ob-run` rebuilds and restarts on each change to a `.hs`, `.cabal` or
`.project` file. Nix only sees files that git tracks, so `git add` new files
before entering the shell.

Static assets live in `static/src` and are referenced with
`static @"main.css"`.

Colors are CSS variables at the top of `main.css`, each a `light-dark()` pair.
The page follows the OS's light or dark setting; the "Theme" button in the
corner overrides it (System, Light, Dark), remembered in the browser's
`localStorage`. A small script in the page head (`Widget.Theme`) applies the
saved choice before the page is drawn.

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

Each saved board holds its access list with it (`{"access": ..., "board":
...}`), so the two are written, and expire, together.

If a saved board can't be read, the connection fails instead of opening an
empty board that would be saved over it.

### Sign-in and board access

In production the app runs behind Google's Identity-Aware Proxy (IAP):
visitors sign in with their Google account, and only accounts in the
organization that hold the IAP-secured Web App User role get through. IAP
signs every request it forwards with a JWT, which the backend verifies (ES256
with Google's published keys, the issuer, and the audience) before trusting
the email address in it.

Within the app:

- Only the people in `BOARD_CREATORS` can create boards. Opening a board that
  doesn't exist creates it, with the creator as its owner.
- A board's owners share it, from the "Sharing" panel, with particular people
  by email, or with everyone in the organization. Everyone with access can
  edit; only owners can change who has access. Removing someone closes their
  open connection.
- Owners can make anyone they've shared with an owner too. All owners are
  equal: any owner can add or remove owners, the creator included, but a
  board always keeps at least one. Removing an owner keeps them as a member.
- Access is checked when the board's websocket connects, before any board
  data is sent. The websocket only accepts connections from the app's own
  pages (its `Origin` must match its `Host`), so another site can't open one
  with a visitor's sign-in.

| Environment | Meaning |
|---|---|
| `IAP_AUDIENCE=/projects/N/global/backendServices/ID` | Production: verify IAP's JWT for this backend service |
| `AUTH_DEV_USER=<email>` | Development: everyone is this user, unless an `X-Dev-User` header names another. Refused with a real Cloud Storage bucket |
| neither | Nobody is signed in, and every board is refused |
| `BOARD_CREATORS=<email>,<email>` | Who may create boards. Unset: nobody, or everyone with `AUTH_DEV_USER` |

### Deploying to GKE

`scripts/deploy` deploys the current commit from your Mac: it builds the
x86_64 image (`scripts/build-image --amd64`), pushes it to Artifact Registry
tagged with the commit, and applies the manifests in `deploy/k8s` with the
image pinned by digest, then waits for the rollout.

    scripts/deploy            # asks before building and deploying
    scripts/deploy -y         # doesn't ask
    scripts/deploy --render   # print the manifests, change nothing

It refuses to run with uncommitted changes, since the image is tagged with the
commit. It needs `kubectl`, and `gcloud` logged in as an account that can push
to the registry.

The manifests (`deploy/k8s`):

- a Deployment of **exactly one replica** with `strategy: Recreate`, because
  boards are held in memory: the old pod saves its boards on SIGTERM and exits
  before the new one starts (allowed 60 seconds). It runs as a non-root user
  with a read-only root filesystem, on `amd64` nodes;
- a ServiceAccount, `reflex-retro`, for Workload Identity;
- a Service, and an Ingress (an external HTTPS load balancer) on a reserved
  static IP, with a Google-managed certificate and an http-to-https redirect;
- a BackendConfig that turns on IAP, and raises the load balancer's timeout
  from 30 seconds to an hour, which for websockets is how long a connection
  stays open. The frontend reconnects when one closes.

Settings are in `deploy/config.env`: replace each `CHANGE-ME`.

#### One-time setup

Replace `PROJECT_ID`, `PROJECT_NUMBER`, `REGION`, `REPOSITORY`, `BUCKET`,
`NAMESPACE`, `CLUSTER` and `HOSTNAME`:

    # Artifact Registry repository for the image
    gcloud artifacts repositories create REPOSITORY --repository-format=docker --location=REGION
    # (pushing needs roles/artifactregistry.writer on it)

    # Bucket, with boards deleted 90 days after their last save
    gcloud storage buckets create gs://BUCKET --location=REGION --uniform-bucket-level-access
    gcloud storage buckets update gs://BUCKET --lifecycle-file=deploy/gcs-lifecycle.json

    # Let the pod's service account read and write objects in the bucket
    gcloud storage buckets add-iam-policy-binding gs://BUCKET \
      --role=roles/storage.objectUser \
      --member=principal://iam.googleapis.com/projects/PROJECT_NUMBER/locations/global/workloadIdentityPools/PROJECT_ID.svc.id.goog/subject/ns/NAMESPACE/sa/reflex-retro

    # Static IP for the load balancer; point HOSTNAME's DNS A record at it
    gcloud compute addresses create reflex-retro-ip --global
    gcloud compute addresses describe reflex-retro-ip --global --format='value(address)'

    # kubectl access (needs gke-gcloud-auth-plugin), and the namespace
    gcloud container clusters get-credentials CLUSTER --region REGION
    kubectl create namespace NAMESPACE

    # IAP, and who may get through it: here, everyone in the organization's
    # domain (or use group:GROUP@DOMAIN, or user:EMAIL). Granted on the
    # project, this covers every IAP-protected app in it.
    gcloud services enable iap.googleapis.com
    gcloud iap web add-iam-policy-binding \
      --member=domain:DOMAIN --role=roles/iap.httpsResourceAccessor

The first deploy needs one more step. The app checks that IAP's JWT is meant
for its own load balancer, by its backend service's ID, which exists only
once the Ingress has created the load balancer. So deploy once with
`IAP_AUDIENCE` empty (every board is refused until it's set), wait a few
minutes, then:

    scripts/deploy --audience     # prints /projects/N/global/backendServices/ID

Put that in `IAP_AUDIENCE` in `deploy/config.env` and deploy again. It stays
the same across later deploys, unless the Ingress or Service is deleted and
recreated.

Workload Identity is always on in Autopilot. On a Standard cluster, enable it
on the cluster and on the node pool, or the pod can't reach the bucket.

The certificate is issued once the DNS record points at the static IP; until
then, which can take up to an hour, https:// doesn't work.

Every save replaces the board's object, so the lifecycle rule deletes only
boards untouched for 90 days; keep object versioning off, or old versions
would be kept as well.
