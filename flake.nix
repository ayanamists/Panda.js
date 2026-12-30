{
  description = "Aya's Blog (Astro + Unified + Literate Proofs) development environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
      in
      {
        devShells = {
          default = pkgs.mkShell {
            buildInputs = with pkgs; [
              nodejs_22
              yarn
              git
            ];

            shellHook = ''
              echo "Astro Site Development Environment"
              echo "=================================="
              echo "Node.js: $(node --version)"
              echo "Yarn: $(yarn --version)"
              echo ""
              echo "Use 'nix develop .#lean' for Lean 4 / SubVerso proof extraction."
            '';
          };

          lean = pkgs.mkShell {
            buildInputs = with pkgs; [
              nodejs_22
              yarn
              elan
              git
            ];

            shellHook = ''
              echo "Lean 4 + SubVerso Proof Extraction Shell"
              echo "========================================"
              echo "elan: $(elan --version)"
              echo "Run: yarn proofs:extract:lean --module BlogProofs.NatArithmetic --out lean-nat-demo"
            '';
          };
        };
      });
}
