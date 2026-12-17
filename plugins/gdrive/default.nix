{ mkDerivation, aeson, base, base64-bytestring, bytestring
, containers, cryptonite, directory, filepath, hspec, http-client
, http-client-tls, http-types, jwt, lib, memory, mime-types
, network, noodleos-sidecar, process, stm, text, time, unix, wai
, warp
}:
mkDerivation {
  pname = "noodleos-gdrive";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson base base64-bytestring bytestring containers cryptonite
    http-client http-types jwt memory mime-types network
    noodleos-sidecar stm text time unix
  ];
  executableHaskellDepends = [
    base http-client-tls noodleos-sidecar
  ];
  testHaskellDepends = [
    aeson base base64-bytestring bytestring containers directory
    filepath hspec http-client http-types noodleos-sidecar process stm
    text time wai warp
  ];
  description = "Google Drive for noodleOS, as a backend plugin";
  license = "unknown";
  mainProgram = "noodleos-gdrive";
}
