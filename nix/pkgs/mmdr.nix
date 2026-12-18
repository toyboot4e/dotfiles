# Draws Mermaid diagrams without a browser, unlike mmdc
{
  lib,
  rustPlatform,
  fetchCrate,
}:
rustPlatform.buildRustPackage rec {
  pname = "mermaid-rs-renderer";
  version = "0.3.1";

  src = fetchCrate {
    inherit pname version;
    hash = "sha256-lCJtZ3oBj9xe8PRqoDw07VKYQuBmfM2da+CJmLGSAOo=";
  };

  cargoHash = "sha256-L++Z5Zjv5tJANvdL/sbm9V+OZjYP/6IjrhYfjQ8/Vf4=";

  # The tests read sample diagrams that the crate leaves out
  doCheck = false;

  meta = {
    description = "Mermaid diagram renderer in Rust, with no browser";
    homepage = "https://github.com/1jehuang/mermaid-rs-renderer";
    license = lib.licenses.mit;
    mainProgram = "mmdr";
  };
}
