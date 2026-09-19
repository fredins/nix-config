{
  description = "Your new nix config";

  inputs = {
    # nixpkgs.url = "github:nixos/nixpkgs/nixos-24.11";
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    # home-manager.url = "github:nix-community/home-manager/release-24.11";
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    hardware.url = "github:nixos/nixos-hardware";

    cornelis.url = "github:agda/cornelis";
    cornelis.inputs.nixpkgs.follows = "nixpkgs";

    agda.url = "github:fredins/agda/master";

  };

  outputs = 
    { nixpkgs
    , home-manager
    , cornelis
    , ... 
    }@inputs : {
    # NixOS configuration entrypoint
    # Available through 'nixos-rebuild --flake .#your-hostname'
    nixosConfigurations = {
      herring = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit inputs; };
        modules = [ 
          ./configuration.nix 
          home-manager.nixosModules.home-manager
          {
            nixpkgs.overlays = [ cornelis.overlays.cornelis ];
            # home-manager.useGlobalPkgs = true;
            home-manager.useUserPackages = true;
            home-manager.backupFileExtension = "hm-backup";
            home-manager.extraSpecialArgs = { inherit inputs; };
            home-manager.users.fm = import ./hosts/herring/home.nix;
          }
        ];
      };
    };

    # Standalone home-manager configuration entrypoint
    # Available through 'home-manager --flake .#your-username@your-hostname'
    homeConfigurations = {
      "fm@salmon" = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          system = "x86_64-linux";
        };
        extraSpecialArgs = { inherit nixpkgs; }; 
        modules = [ ./hosts/salmon/home.nix ];
      };
      "marfre03@e140379" = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          system = "x86_64-linux";
        };
        extraSpecialArgs = { inherit nixpkgs; }; 
        modules = [ ./hosts/work-laptop/home.nix ];
      };
      "marfre03@e141217" = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          system = "x86_64-linux";
        };
        extraSpecialArgs = { inherit nixpkgs; }; 
        modules = [ ./hosts/work-desktop/home.nix ];
      };
    };
  };
}
