{ pkgs, lib, ... }:

{
  packages =
    [
      (import ./nix/aihc.nix pkgs)
      pkgs.git
      # Preprocessor some dependencies (e.g. `clock`) need.
      pkgs.haskellPackages.hsc2hs
      pkgs.zsh
    ]
    # aihc runs `clang` to compile and link. On macOS the Xcode Command Line
    # Tools supply it; on Linux it comes from Nix.
    ++ lib.optionals pkgs.stdenv.isLinux [
      pkgs.clang
      pkgs.gmp
    ];

  enterShell = lib.optionalString pkgs.stdenv.isDarwin ''
    # Let aihc use the host Darwin toolchain instead of inheriting Nix stdenv
    # flags that can pull in incompatible libraries.
    unset NIX_CFLAGS_COMPILE NIX_LDFLAGS
    export CC=/usr/bin/clang
    export CXX=/usr/bin/clang++
    export LD=/usr/bin/ld
  '';
}
