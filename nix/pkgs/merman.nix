# Draws Mermaid diagrams without a browser, unlike mmdc, following mermaid's own layout
{
  lib,
  stdenv,
  callPackage,
  autoPatchelfHook,
}:
let
  # Release binaries, one `merman-cli-<system>` entry each in nvfetcher.toml
  sources = callPackage ../../_sources/generated.nix { };
  system = stdenv.hostPlatform.system;
  source =
    sources."merman-cli-${system}" or (throw "merman-cli: add merman-cli-${system} to nvfetcher.toml");
in
stdenv.mkDerivation {
  pname = "merman-cli";
  inherit (source) version src;

  nativeBuildInputs = lib.optionals stdenv.hostPlatform.isLinux [ autoPatchelfHook ];
  buildInputs = lib.optionals stdenv.hostPlatform.isLinux [ stdenv.cc.cc.lib ];

  # Stripping would break the signature of the macOS binary
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 merman-cli -t $out/bin
    runHook postInstall
  '';

  meta = {
    description = "Headless Mermaid renderer in Rust, ported from mermaid itself";
    homepage = "https://github.com/Latias94/merman";
    license = with lib.licenses; [
      mit
      asl20
    ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    mainProgram = "merman-cli";
  };
}
