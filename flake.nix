{
  description = "xFA25E various nix configurations";

  inputs = {
    agenix = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:ryantm/agenix";
    };

    emacs-overlay = {
      inputs = {
        nixpkgs-stable.follows = "nixpkgs";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:nix-community/emacs-overlay";
    };

    epkg-amded = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:xFA25E/amded";
    };

    epkg-cyrillic-dvorak-im = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:xFA25E/cyrillic-dvorak-im";
    };

    epkg-dired-atool-transient = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:xFA25E/dired-atool-transient";
    };

    epkg-dired-tags = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        epkg-xattr.inputs = {
          emacs-overlay.follows = "emacs-overlay";
          nixpkgs.follows = "nixpkgs";
        };
        nixpkgs.follows = "nixpkgs";
      };

      url = "github:xFA25E/dired-tags";
    };

    epkg-pueue = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:xFA25E/pueue";
    };

    epkg-rx-widget = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:xFA25E/rx-widget";
    };

    epkg-tempo-extra = {
      inputs = {
        emacs-overlay.follows = "emacs-overlay";
        epkg-abbrev-hook.inputs = {
          emacs-overlay.follows = "emacs-overlay";
          nixpkgs.follows = "nixpkgs";
        };
        nixpkgs.follows = "nixpkgs";
      };

      url = "github:xFA25E/tempo-extra";
    };

    fu.url = "github:numtide/flake-utils";

    grobi = {
      flake = false;
      url = "github:fd0/grobi";
    };

    gmdb2 = {
      flake = false;
      url = "github:mdbtools/gmdb2";
    };

    home-manager = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/home-manager/release-26.11";
    };

    nixos-hardware.url = "github:NixOS/nixos-hardware/master";

    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";

    nix-colors.url = "github:Misterio77/nix-colors";

    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nur = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/NUR";
    };

    sharry = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:eikek/sharry/v1.16.0";
    };

    simple-nixos-mailserver = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "gitlab:simple-nixos-mailserver/nixos-mailserver/nixos-26.11";
    };

    sincere-blog = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:xFA25E/sincere-blog";
    };

    stumpwm = {
      flake = false;
      url = "github:stumpwm/stumpwm/24.11";
    };
  };

  outputs = inputs: let
    system = inputs.fu.lib.system.x86_64-linux;
    pkgs = import inputs.nixpkgs {
      inherit system;
      config.allowUnfree = true;
      overlays = [
        inputs.agenix.overlays.default
        inputs.nur.overlays.default
        inputs.emacs-overlay.overlays.default
        inputs.sincere-blog.overlays.default
        inputs.self.overlays.default

        inputs.sharry.overlays.default
        inputs.epkg-amded.overlays.default
        inputs.epkg-cyrillic-dvorak-im.overlays.default
        inputs.epkg-dired-atool-transient.overlays.default
        inputs.epkg-dired-tags.overlays.default
        inputs.epkg-pueue.overlays.default
        inputs.epkg-rx-widget.overlays.default
        inputs.epkg-tempo-extra.overlays.default
      ];
    };
  in {
    nixosConfigurations = import ./nixosConfigurations inputs system pkgs;
    nixosModules = import ./nixosModules;
    homeModules = import ./homeModules;
    overlays = import ./overlays inputs;
    templates = import ./templates;

    apps.${system} = import ./apps.nix pkgs;
    devShells.${system}.default = pkgs.callPackage ./shell.nix {};
    packages.${system} = inputs.fu.lib.flattenTree (import ./packages.nix pkgs);
  };
}
