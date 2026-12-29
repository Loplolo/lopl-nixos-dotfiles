{pkgs, ...}: {
  home.packages = with pkgs; [
    # Nix
    nil
    alejandra

    # Python
    pyright
    ruff
    (python3.withPackages (
      ps:
        with ps; [
          debugpy
          pytest
          virtualenv
          pip
          ipython
          jupyter
          jupyter-client
          ipykernel
          pandas
          numpy
          matplotlib
        ]
    ))

    # LaTeX
    texlab
    texliveFull
    ghostscript

    # Guile and Guix
    guile
    guile-commonmark
    guile-hall
    guile-hoot
    guile-lib
    guile-reader
    haunt

    # Typst
    tinymist
    websocat

    # Rust
    cargo
    rustc
    rust-analyzer
    rustfmt
    clippy

    # C/C++
    clang
    clang-tools
    gnumake
    cmake
    gdb
    lldb
    valgrind

    # Java
    jdk17
    jdt-language-server

    # JavaScript
    nodejs
  ];

  home.sessionVariables = {
    JAVA_HOME = "${pkgs.jdk17}";
  };
}
