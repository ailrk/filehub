{ mkDerivation, aeson, amazonka, amazonka-core, amazonka-s3
, amazonka-sqs, base
, base64-bytestring, bcrypt, binary, breakpoint, bytestring
, case-insensitive, conduit, conduit-extra, containers, cookie
, criterion, cryptohash-sha256, cryptonite, deepseq, directory
, file-embed, filepath, fsnotify, hashable, hspec, hspec-wai, http-api-data
, http-client, http-client-tls, http-conduit, http-types, jwt, lib
, log-base, lucid, mime-types, mtl, network-uri, noodleos-sidecar
, optparse-applicative, process, psqueues, QuickCheck, random
, resourcet, scientific, servant, servant-client, servant-conduit
, servant-event-stream, servant-lucid, servant-multipart
, servant-server, split, sqlite-simple, stm, string-interpolate
, suspend, template-haskell, text, time, timers, transformers
, transformers-base, unix, unliftio, uri-encode, uuid, vector, wai
, wai-extra, warp, xml-conduit, zlib
}:
mkDerivation {
  pname = "noodleos";
  version = "0.1.3.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  enableSeparateDataOutput = true;
  libraryHaskellDepends = [
    aeson amazonka amazonka-core amazonka-s3 amazonka-sqs base
    base64-bytestring
    bcrypt binary breakpoint bytestring case-insensitive conduit
    conduit-extra containers cookie cryptohash-sha256 cryptonite
    directory file-embed filepath fsnotify hashable http-api-data http-client
    http-client-tls http-conduit http-types jwt log-base lucid
    mime-types mtl network-uri noodleos-sidecar optparse-applicative
    psqueues random resourcet scientific servant servant-client
    servant-conduit servant-event-stream servant-lucid
    servant-multipart servant-server split sqlite-simple stm
    string-interpolate suspend template-haskell text time timers
    transformers transformers-base unix unliftio uri-encode uuid vector
    wai wai-extra warp xml-conduit zlib
  ];
  executableHaskellDepends = [
    aeson base breakpoint bytestring text
  ];
  testHaskellDepends = [
    aeson base breakpoint bytestring conduit containers directory
    filepath hspec hspec-wai http-api-data http-client-tls http-types
    jwt log-base lucid network-uri noodleos-sidecar process QuickCheck
    servant-server sqlite-simple text time unliftio uri-encode uuid
    wai-extra
  ];
  benchmarkHaskellDepends = [
    aeson base breakpoint bytestring containers criterion deepseq lucid
    text time unliftio uuid
  ];
  doHaddock = false;
  license = "unknown";
  mainProgram = "noodleos";
}
