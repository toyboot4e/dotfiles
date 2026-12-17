# Draws Mermaid diagrams without a browser, unlike mmdc, following mermaid's own layout
{
  lib,
  rustPlatform,
  fetchCrate,
}:
rustPlatform.buildRustPackage rec {
  pname = "merman-cli";
  version = "0.12.5";

  src = fetchCrate {
    inherit pname version;
    hash = "sha256-QHq/ZfUZBPalfvOtPMkMpkrpfDQDqaczcFP7ESJJAHw=";
  };

  cargoHash = "sha256-8hiZ3iP5D42d2dnIEiQVFMo1vtFXYlOj2dQUsKtjEjM=";

  meta = {
    description = "Headless Mermaid renderer in Rust, ported from mermaid itself";
    homepage = "https://github.com/Latias94/merman";
    license = with lib.licenses; [
      mit
      asl20
    ];
    mainProgram = "merman-cli";
  };
}
