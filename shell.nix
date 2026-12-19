{ pkgs, hspkgs }:
hspkgs.shellFor {
  withHoogle = true;
  packages = p: [ p.noodleos p.noodleos-sidecar p.noodleos-gdrive p.noodleos-sftp p.noodleos-webdav p.noodleos-s3 ];
  buildInputs = [
    hspkgs.cabal-install
    hspkgs.haskell-language-server
    hspkgs.hlint
    hspkgs.cabal2nix
    hspkgs.eventlog2html
    hspkgs.graphmod
    pkgs.ghcid
    pkgs.ghciwatch
    pkgs.bashInteractive
    pkgs.upx
    pkgs.xdot
    pkgs.nodePackages.typescript

    # for tests
    pkgs.tree
  ];

  shellHook = ''
    export LD_LIBRARY_PATH="${pkgs.bzip2}/lib:$LD_LIBRARY_PATH"
  '';
}
