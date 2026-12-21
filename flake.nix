{
	description = "cflisp";

	inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

	outputs = { self, nixpkgs }:
	let
		systems = [ "x86_64-linux" "aarch64-linux" ];
		forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
	in {
		packages = forAllSystems (pkgs:
		let
			website = pkgs.rustPlatform.buildRustPackage {
				pname = "cflisp-web";
				version = "0.1.0";
				src = ./.;
				cargoRoot = "cflisp-web";
				cargoLock.lockFile = ./cflisp-web/Cargo.lock;

				nativeBuildInputs = with pkgs; [
					binaryen
					lld
					wasm-bindgen-cli
				];

				buildPhase = ''
					runHook preBuild
					cd cflisp-web
					export CARGO_TARGET_DIR=$PWD/target
					cargo build --release --offline --target wasm32-unknown-unknown
					wasm-bindgen \
						--target web \
						--out-dir pkg \
						$CARGO_TARGET_DIR/wasm32-unknown-unknown/release/cflisp_web.wasm
					runHook postBuild
				'';

				installPhase = ''
					runHook preInstall
					mkdir -p $out
					cp -r web/* $out/
					cp -r ace $out/
					cp -r pkg $out/
					runHook postInstall
				'';

				doCheck = false;
			};
		in {
			default = website;
			cflisp-web = website;
			website = website;
		});
	};
}
