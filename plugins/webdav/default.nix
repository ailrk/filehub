{ mkDerivation, aeson, base, bytestring, containers, hspec
, http-client, http-client-tls, http-types, lib, mime-types
, noodleos-sidecar, stm, text, time, wai, warp, xml-conduit
}:
mkDerivation {
  pname = "noodleos-webdav";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson base bytestring containers http-client http-client-tls
    http-types mime-types noodleos-sidecar stm text time xml-conduit
  ];
  executableHaskellDepends = [ base noodleos-sidecar ];
  testHaskellDepends = [
    aeson base bytestring containers hspec http-client http-types
    noodleos-sidecar stm text wai warp
  ];
  description = "WebDAV for noodleOS, as a backend plugin";
  license = "unknown";
  mainProgram = "noodleos-webdav";
}
