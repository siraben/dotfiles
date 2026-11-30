{
  buildPiExtension,
  lib,
  makeBinaryWrapper,
  nodejs,
  src,
}:

buildPiExtension {
  pname = "pi-context-mode";
  packageName = "context-mode";

  inherit src;

  nativeBuildInputs = [ makeBinaryWrapper ];

  postInstall = ''
    mkdir -p "$out/bin"
    makeWrapper ${nodejs}/bin/node "$out/bin/context-mode" \
      --add-flags "$packageDir/cli.mjs"
  '';

  postPiInstallCheck = ''
    ${nodejs}/bin/node --check "$packageDir/pi/index.js"
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME"
    test "$("$out/bin/context-mode" --version)" = '${(lib.importJSON "${src}/package.json").version}'
  '';

  meta = {
    description = "Token-efficient context management package and Pi adapter";
    homepage = "https://github.com/mksglu/context-mode";
    license = lib.licenses.elastic20;
    mainProgram = "context-mode";
  };
}
