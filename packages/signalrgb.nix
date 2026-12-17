{ lib, ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      # SignalRGB (https://www.signalrgb.com)
      #
      # The vendor only ships .deb / pacman packages, so this wraps the official
      # amd64 .deb: fetch it, verify the hash, and extract the self-contained Qt6
      # app from /opt/signalrgb into the store. Building it requires
      # nixpkgs.config.allowUnfree (unfreeRedistributable).
      #
      # Updating:
      #   curl -fsSL https://pkgs.signalrgb.com/apt/dists/${channel}/main/binary-amd64/Packages
      # then bump `version` and `hash` (deb SHA256) below.
      #
      # On NixOS, device access (HID, I2C, USB, RAPL) is normally handled by the
      # udev rules shipped in the deb (kept at etc/udev/rules.d/72-signalrgb.rules
      # in this output). Install them declaratively with:
      #   services.udev.packages = [ pkgs.signalrgb ];
      # and give the user the groups the rules assign:
      #   users.groups.i2c = { };
      #   users.groups.plugdev = { };
      #   users.users.<user>.extraGroups = [ "i2c" "plugdev" "dialout" ];

      packages.signalrgb =
        let
          channel = "stable";
          version = "2.5.86-7617";
          # Hash of the .deb listed in the dists/<channel>/Release. The vendor
          # signs releases with key 9732D971D1DFC80AF59B30107A22FD695C82F229
          # (https://pkgs.signalrgb.com/signalrgb-archive-keyring.asc).
          hash = "sha256-XIwp0ZP3X/HQKHS70yyisTC3WgMSu51vr+oVaz2iWZw=";
          # System libraries the vendored app links against (the deb normally
          # gets these from the distro via its Depends: list). autoPatchelfHook
          # rewrites the binaries' DT_NEEDED entries to these store paths (and
          # the interpreter to the store glibc, so the /lib64 stub-ld refusal
          # never triggers).
          runtimeDeps = with pkgs; [
            alsa-lib
            at-spi2-atk
            cairo
            curl
            dbus
            expat
            fontconfig
            freetype
            glib
            gtk3
            harfbuzz
            krb5 # gssapi
            libdrm
            libglvnd # libGLX/libOpenGL/libEGL loaders
            libsecret
            libxkbcommon
            libxcb
            mesa # EGL ICD, gbm, xshmfence
            nspr
            nss
            openssl
            pango
            pipewire
            pulseaudio
            systemd # libudev
            tesseract
            wayland
            libx11
            libxrandr
            libxscrnsaver # libXss (renamed upstream)
            libxi
            libxcomposite
            libxdamage
            libxrender
            libxkbfile
            libxtst
            zlib
            zstd
          ];
        in
        pkgs.stdenv.mkDerivation (finalAttrs: {
          pname = "signalrgb";
          inherit version;

          src = pkgs.fetchurl {
            url = "https://pkgs.signalrgb.com/apt/pool/${channel}/main/s/signalrgb/signalrgb_${finalAttrs.version}_amd64.deb";
            inherit hash;
          };

          nativeBuildInputs = [
            pkgs.binutils
            pkgs.zstd
            pkgs.makeWrapper
            pkgs.autoPatchelfHook
          ];
          # glibc + the app's system libraries: autoPatchelfHook patches
          # interpreter/DT_NEEDED against these.
          # glibc (the real loader autoPatchelf points at) and the C++ runtime
          # (gcc's lib output provides libstdc++/libgcc/libatomic) plus the app's
          # system libraries.
          buildInputs = [
            pkgs.glibc
            pkgs.gcc.cc.lib
          ]
          ++ runtimeDeps;
          # The app also links its own bundled libraries (libAppCore etc.); don't
          # fail the fixup over deps we intentionally don't provide externally.
          autoPatchelfIgnoreMissingDeps = true;
          dontUnpack = true;
          dontBuild = true;

          installPhase = ''
            runHook preInstall
            mkdir -p "$out"
            # Extract the data tar of the deb (ar container: control.tar.zst +
            # data.tar.zst) into $out, keeping the original layout:
            #   $out/opt/signalrgb/    (app, bundled Qt6 libraries, plugins, qml)
            #   $out/share/applications/signalrgb.desktop
            #   $out/share/icons/hicolor/1024x1024/apps/signalrgb.png
            #   $out/etc/udev/rules.d/72-signalrgb.rules
            mkdir -p "$TMPDIR/deb-stage"
            cd "$TMPDIR/deb-stage"
            ar x $src
            zstd -d --quiet < data.tar.zst | tar -x -C "$out"
            cd -

            # Recreate the vendor /usr/bin/signalrgb launcher with store-relative
            # paths instead of hard-coded /opt/signalrgb. Only the app's bundled
            # libraries still need LD_LIBRARY_PATH; the system ones were patched
            # into the binaries by autoPatchelfHook (Qt6 helpers inherit the
            # environment).
            mkdir -p "$out/bin"
            makeWrapper "$out/opt/signalrgb/SignalRgb" "$out/bin/signalrgb" \
              --prefix LD_LIBRARY_PATH : "$out/opt/signalrgb/lib" \
              --set QTWEBENGINEPROCESS_PATH "$out/opt/signalrgb/QtWebEngineProcess" \
              --set QTWEBENGINE_RESOURCES_PATH "$out/opt/signalrgb/resources" \
              --set QTWEBENGINE_LOCALES_PATH "$out/opt/signalrgb/translations/qtwebengine_locales" \
              --set QT_PLUGIN_PATH "$out/opt/signalrgb/plugins" \
              --set QML_IMPORT_PATH "$out/opt/signalrgb/qml" \
              --set QML2_IMPORT_PATH "$out/opt/signalrgb/qml" \
              --set TESSDATA_PREFIX "${pkgs.tesseract}/share/tessdata"

            # The rules reference /bin/chmod, which doesn't exist on NixOS and
            # trips its "programs called by absolute paths" validation. The
            # relative-path variant is rejected too (only udev builtins are
            # allowed), so point at the store copy of chmod instead.
            substituteInPlace "$out/etc/udev/rules.d/72-signalrgb.rules" \
              --replace-fail 'RUN+="/bin/chmod' "RUN+=\"${pkgs.coreutils}/bin/chmod"

            # The deb keeps the desktop entry and icon under usr/share;
            # normalize to the usual $out/share location.
            if [ -d "$out/usr/share" ]; then
              mkdir -p "$out/share"
              mv "$out/usr/share/"* "$out/share/"
              rm -rf "$out/usr"
            fi
          '';

          meta = with lib; {
            description = "One for all: control and sync your RGB with one free app";
            homepage = "https://www.signalrgb.com";
            # TODO: figure out why not working with den batteries.unfree
            # license = licenses.unfreeRedistributable;
            platforms = [ "x86_64-linux" ];
            mainProgram = "signalrgb";
          };
        });
    };
}
