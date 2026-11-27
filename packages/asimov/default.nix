{ stdenvNoCC, src }:
stdenvNoCC.mkDerivation {
  pname = "asimov";
  version = "0.12.0";
  inherit src;

  dontBuild = true;

  # Mirrors the layout produced by the upstream scripts/install.sh.
  installPhase = ''
    runHook preInstall
    install -Dm755 bin/asimov $out/bin/asimov
    mkdir -p $out/libexec/asimov $out/share/asimov
    cp -a lib/asimov/. $out/libexec/asimov/
    cp -a data/. $out/share/asimov/
    runHook postInstall
  '';
}
