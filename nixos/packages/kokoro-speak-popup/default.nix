{
  lib,
  stdenvNoCC,
  python3,
  gtk4,
  gtk4-layer-shell,
  gobject-introspection,
  wrapGAppsHook4,
}:
stdenvNoCC.mkDerivation {
  pname = "kokoro-speak-popup";
  version = "0.1.0";

  dontUnpack = true;

  nativeBuildInputs = [
    gobject-introspection
    wrapGAppsHook4
  ];

  buildInputs = [
    gtk4
    gtk4-layer-shell
    (python3.withPackages (ps: [ps.pygobject3]))
  ];

  installPhase = ''
    runHook preInstall
    install -Dm755 ${./kokoro_speak_popup.py} $out/bin/kokoro_speak_popup
    runHook postInstall
  '';

  # gtk4-layer-shell must load before libwayland-client.
  preFixup = ''
    gappsWrapperArgs+=(--prefix LD_PRELOAD : ${gtk4-layer-shell}/lib/libgtk4-layer-shell.so)
  '';

  meta = {
    description = "Floating stop button shown while kokoro_speak reads aloud";
    license = lib.licenses.mit;
    maintainers = with lib.maintainers; [imalison];
    mainProgram = "kokoro_speak_popup";
    platforms = lib.platforms.linux;
  };
}
