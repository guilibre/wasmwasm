{
  pkgs ? import (builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/d5dfd8e6716dde34398bc14bc87c10dece9c8c68.tar.gz";
    sha256 = "1gh4gz4z0nn15fnmzdhvdn9nngmfswxx4w9rjcr0i1ldzw2n886l";
  }) { },
}:

let
  texlive = pkgs.texlive.combine {
    inherit (pkgs.texlive)
      scheme-medium
      latexmk
      enumitem
      stmaryrd
      ;
  };
in
pkgs.mkShell {
  name = "wasmwasm";

  packages = with pkgs; [
    asio
    badness
    clang-tools
    cmake
    direnv
    docker-client
    emscripten
    nodejs_24
    npm-check-updates
    openssl
    patchelf
    python3
    pkg-config
    texlive
    zlib
  ];

  buildInputs = with pkgs; [ libaio ];

  LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath [ pkgs.libaio ];

  shellHook = ''
    export CMAKE_POLICY_VERSION_MINIMUM=3.5

    echo "wasmwasm dev shell"
    echo "  emcc:   $(emcc --version | head -n1)"
    echo "  cmake:  $(cmake --version | head -n1)"
    echo "  node:   $(node --version)"
    echo "  ccache: $(ccache --version | head -n1)"
  '';
}
