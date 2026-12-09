{
  description = "A Git-aware directory lister written in Lean";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;
      leanVersion = lib.removePrefix "leanprover/lean4:v" (lib.trim (builtins.readFile ./lean-toolchain));
      releases = {
        x86_64-linux = {
          platform = "linux";
          hash = "sha256-K3qx7YuS0uar+vQTRII7UQBk28nAJgysc+tJarLepus=";
        };
        aarch64-linux = {
          platform = "linux_aarch64";
          hash = "sha256-NUcZmBUhke+AlBjOW/Yfj8XyCeXjvgW0i9xJSf2z5yY=";
        };
        aarch64-darwin = {
          platform = "darwin_aarch64";
          hash = "sha256-SaytqHSa0TQ+/xIko9JRCsYe1TNj03tec46MWH596r0=";
        };
      };

      perSystem = lib.mapAttrs (
        system: release:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          archive = pkgs.fetchurl {
            url =
              "https://github.com/leanprover/lean4/releases/download/v${leanVersion}/"
              + "lean-${leanVersion}-${release.platform}.tar.zst";
            inherit (release) hash;
          };
          toolchain =
            pkgs.runCommand "lean-toolchain-${leanVersion}"
              {
                nativeBuildInputs = [ pkgs.zstd ] ++ lib.optional pkgs.stdenv.hostPlatform.isLinux pkgs.patchelf;
              }
              ''
                mkdir -p "$out"
                tar -xf "${archive}" -C "$out" --strip-components=1
                ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
                  # Use the Nix loader and retain the release's relative library paths.
                  chmod -R u+w "$out/bin"
                  for program in "$out"/bin/*; do
                    if patchelf --print-interpreter "$program" >/dev/null 2>&1; then
                      patchelf --set-interpreter "${pkgs.stdenv.cc.bintools.dynamicLinker}" "$program"
                    fi
                  done
                ''}
              '';

          runtimeTools = [
            pkgs.gitMinimal
            pkgs.ncurses
          ];
          staticLibs = pkgs.runCommand "lean-static-libs-${leanVersion}" { } ''
            mkdir -p "$out/lib"
            cp ${toolchain}/lib/*.a "$out/lib/"
          '';
          linkerFlags = "-L${staticLibs}/lib";
          leanls = (pkgs.buildLakePackage.override { lean4 = toolchain; }) {
            pname = "leanls";
            version = "0.1.0";
            src = self;
            isLibrary = false;
            env.NIX_LDFLAGS = linkerFlags;
            nativeBuildInputs = [ pkgs.makeWrapper ];
            postFixup = ''
              for name in lls leanls; do
                wrapProgram "$out/bin/$name" --suffix PATH : "${lib.makeBinPath runtimeTools}"
              done
            '';
            doInstallCheck = true;
            nativeInstallCheckInputs = [
              pkgs.unixtools.script
              pkgs.ncurses
            ];
            installCheckPhase = ''
              runHook preInstallCheck
              SHELL="${pkgs.runtimeShell}" lake test
              "$out/bin/lls" --version
              "$out/bin/leanls" --version
              runHook postInstallCheck
            '';
            meta = {
              description = "List files with Git status, icons, and background-aware colors";
              mainProgram = "lls";
              platforms = builtins.attrNames releases;
            };
          };
        in
        {
          inherit leanls;
          devShell = pkgs.mkShell {
            packages = [
              toolchain
              pkgs.unixtools.script
            ]
            ++ runtimeTools;
            LEAN_CC = "${pkgs.stdenv.cc}/bin/cc";
            NIX_LDFLAGS = linkerFlags;
          };
        }
      ) releases;
    in
    {
      packages = lib.mapAttrs (_: p: {
        inherit (p) leanls;
        lls = p.leanls;
        default = p.leanls;
      }) perSystem;
      checks = lib.mapAttrs (_: p: { inherit (p) leanls; }) perSystem;
      devShells = lib.mapAttrs (_: p: { default = p.devShell; }) perSystem;
    };
}
