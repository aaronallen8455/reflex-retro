{ system ? builtins.currentSystem
, inputs ? import ./inputs.nix { inherit system; }
}:

let obelisk = import inputs.obelisk { inherit system inputs; };

    project = obelisk.project (import ./project.nix);

    inherit (project) pkgs;

    # A slimmer image than obelisk's `containerImage` (about 400 MB unpacked),
    # which also bundles every glibc locale, GNU tar, and the second glibc
    # those two bring from obelisk's nixpkgs. This one holds only the server,
    # with a stripped binary, and CA certificates for TLS to Cloud Storage.
    # `C.UTF-8` is built into glibc, so UTF-8 text needs no locale files.
    #
    #   nix-build -A image.wasm && docker load < result
    image = target:
      let serverExe = project.haskell-nix.serverExe.${target};
          app = pkgs.runCommand "reflex-retro-app" {
            nativeBuildInputs = [ pkgs.binutils pkgs.patchelf ];
          } ''
            mkdir -p $out/app
            # Link to the assets themselves, not through serverExe, which
            # would keep the unstripped binary in the image.
            for f in ${serverExe}/*; do
              name=$(basename "$f")
              if [ "$name" = backend ]; then
                continue
              elif [ -L "$f" ]; then
                ln -s "$(readlink -f "$f")" "$out/app/$name"
              else
                cp -r "$f" "$out/app/$name"
              fi
            done
            cp "$(readlink -f ${serverExe}/backend)" $out/app/backend
            chmod u+w $out/app/backend
            strip $out/app/backend
            # Drops the original binary's own lib/ directory, among others.
            patchelf --shrink-rpath $out/app/backend
          '';
      in pkgs.dockerTools.buildLayeredImage {
        name = "reflex-retro";
        tag = "latest";
        contents = [ app pkgs.cacert ];
        config = {
          Cmd = [ "/app/backend" "--port=8000" ];
          ExposedPorts = { "8000/tcp" = {}; };
          WorkingDir = "/app";
          Env = [ "LANG=C.UTF-8" ];
        };
      };

in project // {
  image = pkgs.lib.genAttrs [ "wasm" "js" ] image;
}
