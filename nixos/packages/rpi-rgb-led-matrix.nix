{
  lib,
  stdenv,
  fetchFromGitHub,
}:
stdenv.mkDerivation {
  pname = "rpi-rgb-led-matrix";
  version = "unstable-2026-11-16";

  src = fetchFromGitHub {
    owner = "hzeller";
    repo = "rpi-rgb-led-matrix";
    rev = "a8dd6854580b7e2b18d0f697cec94415dd8824cd";
    hash = "sha256-nkmvOTcYRRlVjeLr4+hPNxqckrFYBE33pcbLuLehDN8=";
  };

  patches = [./rpi-rgb-led-matrix-fm6127-parallel.patch];

  strictDeps = true;
  enableParallelBuilding = true;
  makeFlags = ["CPU_ARCH_FLAGS=" "AR=${stdenv.cc.targetPrefix}gcc-ar" "MAGICK_CXXFLAGS="];
  buildFlags = ["-C" "utils" "text-scroller"];

  installPhase = ''
    runHook preInstall

    make -C lib CPU_ARCH_FLAGS= install PREFIX="$out" DESTDIR=/
    install -Dm755 utils/text-scroller "$out/bin/text-scroller"
    install -Dm644 -t "$out/share/rpi-rgb-led-matrix/fonts" fonts/*.bdf fonts/AUTHORS fonts/README

    runHook postInstall
  '';

  meta = {
    description = "Raspberry Pi HUB75 RGB LED matrix driver and text scroller";
    homepage = "https://github.com/hzeller/rpi-rgb-led-matrix";
    license = lib.licenses.gpl2Only;
    platforms = lib.platforms.linux;
    mainProgram = "text-scroller";
  };
}
