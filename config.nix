{
  allowUnfree = true;
  packageOverrides =
    pkgs: with pkgs; {
      myPackages = pkgs.buildEnv {
        name = "adr-fw1-r";
        paths = [
          age
          age-plugin-yubikey
          amazon-ecr-credential-helper
          autojump
          awscli2
          bazelisk
          bun
          chafa
          crane
          cowsay
          curl
          direnv
          emacs
          exiftool
          evince
          figlet
          fzf
          gcal
          gh
          git
          gomplate
          (google-cloud-sdk.withExtraComponents [google-cloud-sdk.components.gke-gcloud-auth-plugin])
          (lib.lowPrio gotools)
          graphviz
          htop
          imagemagick
          jq
          just
          krew
          kubectl
          kubectx
          kubelogin-oidc
          kubernetes-helm
          kustomize
          magic-wormhole
          mermaid-cli
          (lib.lowPrio minikube)
          (lib.lowPrio moreutils)
          mise
          mosh
          navi
          ncdu
          ngrok
          nix-direnv
          nmap
          nodejs_26
          ntp
          obsidian
          openssh
          packer
          parallel
          pgcli
          pnpm
          postgresql_16
          pre-commit
          prek
          pssh
          pv
          redis
          redshift
          rename
          restic
          ripgrep
          rlwrap
          s6
          shellcheck
          shfmt
          socat
          sox
          spotify
          sqlite-interactive
          starship
          stern
          terraform
          terraform-ls
          tilt
          traceroute
          tree
          uv
          v4l-utils
          vault
          vlc
          xclip
          xournalpp
          yamllint
          yubikey-manager
          yq
          zx
        ];
        postBuild = ''
          rm -f $out/bin/sha256sum
        '';
      };
    };
}
