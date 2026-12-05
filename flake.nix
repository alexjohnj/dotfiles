{
  inputs = {
    nixpkgs.url = "https://flakehub.com/f/DeterminateSystems/nixpkgs-weekly/0.1";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    secrets = {
      url = "git+ssh://git@github.com/alexjohnj/nix-secrets.git?shallow=1";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.agenix.follows = "agenix";
    };

    llm-agents = {
      url = "github:numtide/llm-agents.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    mattpocock-skills = {
      url = "github:mattpocock/skills/v1.3.1";
      flake = false;
    };

    yomitan-api = {
      url = "github:yomidevs/yomitan-api";
      flake = false;
    };

    noctalia = {
      url = "github:noctalia-dev/noctalia/v5.4.1";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    asimov = {
      url = "github:stevegrunwell/asimov/v0.12.0";
      flake = false;
    };

    rex.url = "https://pkgs.superlogical.com/rex/nix/snapshot.tar.gz";

    leaf = {
      url = "github:DeepanshuMishraa/leaf/v0.20.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };
  outputs =
    {
      self,
      nixpkgs,
      home-manager,
      agenix,
      secrets,
      llm-agents,
      mattpocock-skills,
      yomitan-api,
      noctalia,
      emacs-overlay,
      asimov,
      rex,
      leaf,
      ...
    }@inputs:
    let
      forAllSystems = nixpkgs.lib.genAttrs [
        "aarch64-linux"
        "x86_64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
    in
    {
      nixosConfigurations.pikachu = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit secrets; };
        modules = [
          { nixpkgs.overlays = [ emacs-overlay.overlays.default ]; }
          {
            home-manager = {
              useGlobalPkgs = true;
              useUserPackages = true;
              extraSpecialArgs = {
                inherit
                  llm-agents
                  mattpocock-skills
                  yomitan-api
                  noctalia
                  ;
              };
              users.alex.imports = [
                rex.homeManagerModules.default
                ./home
                ./home/home-pikachu.nix
              ];
            };
          }
          agenix.nixosModules.default
          home-manager.nixosModules.home-manager
          ./hosts/pikachu/configuration.nix
        ];
      };

      # Build an SD card image with `nix build '.#nixosConfigurations.pibox.config.system.build.sdImage'`
      nixosConfigurations.pibox = nixpkgs.lib.nixosSystem {
        system = "aarch64-linux";
        specialArgs = { inherit secrets; };
        modules = [
          "${nixpkgs}/nixos/modules/installer/sd-card/sd-image-aarch64.nix"
          ./hosts/pibox/configuration.nix
          agenix.nixosModules.default
        ];
      };

      homeConfigurations."alex@glaceon" = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          system = "aarch64-darwin";
          overlays = [ emacs-overlay.overlays.default ];
        };
        extraSpecialArgs = {
          inherit
            llm-agents
            mattpocock-skills
            yomitan-api
            asimov
            leaf
            ;
        };
        modules = [
          rex.homeManagerModules.default
          ./home
          ./home/home-glaceon.nix
        ];
      };

      checks.x86_64-linux.niri-config =
        let
          pkgs = nixpkgs.legacyPackages.x86_64-linux;
        in
        pkgs.runCommand "niri-config" { nativeBuildInputs = [ pkgs.niri ]; } ''
          cp ${./home/niri/config.kdl} config.kdl
          echo 'cursor { xcursor-size 24; }' > cursor.kdl
          niri validate -c config.kdl
          touch $out
        '';

      formatter = forAllSystems (system: nixpkgs.legacyPackages.${system}.nixfmt);
    };
}
