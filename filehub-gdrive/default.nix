{ mkDerivation, aeson, base, base64-bytestring, bytestring
, containers, cryptonite, directory, filehub-sidecar, filepath
, hspec, http-client, http-client-tls, http-types, jwt, lib, memory
, mime-types, network, process, stm, text, time, unix, wai, warp
}:
mkDerivation {
  pname = "filehub-gdrive";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson base base64-bytestring bytestring containers cryptonite
    filehub-sidecar http-client http-types jwt memory mime-types
    network stm text time unix
  ];
  executableHaskellDepends = [
    base filehub-sidecar http-client-tls
  ];
  testHaskellDepends = [
    aeson base base64-bytestring bytestring containers directory
    filehub-sidecar filepath hspec http-client http-types process stm
    text time wai warp
  ];
  description = "Google Drive for Filehub, as a backend plugin";
  license = "unknown";
  mainProgram = "filehub-gdrive";
}
