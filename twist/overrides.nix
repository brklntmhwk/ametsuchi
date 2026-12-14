# Copyright (C) 2025 Ohma Togaki
# SPDX-License-Identifier: MIT

{ pkgs }:
_final: prev:
builtins.intersectAttrs prev {
  astro-ts-mode = prev.astro-ts-mode.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace astro-ts-mode.el \
        --replace-fail "(treesit-ready-p 'astro)" \
                       "(and (require 'treesit nil t) (treesit-ready-p 'astro t))"
    '';
  });

  emacsql-sqlite = prev.emacsql-sqlite.overrideAttrs (old: {
    buildInputs = old.buildInputs ++ [ pkgs.sqlite ];

    postBuild = ''
      cd sqlite
      make
      cd ..
    '';
  });

  jinx = prev.jinx.overrideAttrs (
    old:
    let
      modSuffix = pkgs.stdenv.targetPlatform.extensions.sharedLibrary;
    in
    {
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.pkg-config ];
      buildInputs = (old.buildInputs or [ ]) ++ [ pkgs.enchant_2 ];
      preBuild = ''
        NIX_CFLAGS_COMPILE="$($PKG_CONFIG --cflags enchant-2) $NIX_CFLAGS_COMPILE"
        $CC -I. -O2 -fPIC -shared -o jinx-mod${modSuffix} jinx-mod.c -lenchant-2
      '';
    }
  );

  mozc = prev.mozc.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      # Forcibly insert the lexical-binding comment to the first line to suppress
      # the "Missing ‘lexical-binding’ cookie in..." warning at startup.
      sed -i '1i;; -*- lexical-binding: t -*-' mozc.el
    '';
  });

  # https://github.com/akirak/emacs-config/blob/1a76845c6f3740578efdc978da6db9b0ebe6bccc/emacs/overrides.nix
  brk = prev.brk.overrideAttrs (old: {
    # The libraries are improperly packaged, so disable byte-compilation for now.
    dontByteCompile = true;
  });
}
