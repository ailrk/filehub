{ mkDerivation, aeson, amazonka, amazonka-s3, amazonka-sqs, async
, base, base64-bytestring, bytestring, conduit, containers, hspec
, http-client, http-client-tls, http-types, lib
, mime-types, network-uri, noodleos-sidecar, resourcet, stm, text
, time, uri-encode, wai, warp
}:
mkDerivation {
  pname = "noodleos-s3";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson amazonka amazonka-s3 amazonka-sqs async base
    base64-bytestring bytestring conduit containers http-client
    http-client-tls http-types mime-types network-uri
    noodleos-sidecar resourcet stm text time uri-encode
  ];
  executableHaskellDepends = [ base noodleos-sidecar ];
  testHaskellDepends = [
    aeson amazonka base base64-bytestring bytestring containers hspec
    http-types network-uri noodleos-sidecar stm text wai warp
  ];
  description = "S3 buckets for noodleOS, as a backend plugin";
  license = "unknown";
  mainProgram = "noodleos-s3";
}
