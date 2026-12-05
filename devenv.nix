{ pkgs, ... }:

let
  jdk = pkgs.jdk21;
  # -bin: Microsoft's build. The plain attribute is built from source, hours on a cache miss.
  dotnet = pkgs.dotnetCorePackages.sdk_10_0-bin;
  # A .NET global tool, pinned by its NuGet hash. Bump the version and set the hash
  # to pkgs.lib.fakeHash; the build failure prints the real one.
  dotnetTool = pname: version: executable: nugetHash:
    pkgs.buildDotnetGlobalTool {
      inherit pname version nugetHash;
      executables = [ executable ];
      # .NET loads libssl at runtime; on Linux nothing puts it on the library path.
      runtimeDeps = [ pkgs.openssl ];
      dotnet-sdk = dotnet;
      dotnet-runtime = dotnet;
    };
in
{
  # https://devenv.sh/packages/
  packages = [
    pkgs.git
    jdk
    # pkgs.clojure runs on the JDK it was built with, not the one on PATH.
    (pkgs.clojure.override { inherit jdk; })
    pkgs.python3
    # bb, the task runner every component is driven through.
    pkgs.babashka
    # node, for the ClojureScript test runs (shadow-cljs :node-test).
    pkgs.nodejs
    # cljr, for the ClojureCLR test runs (bb cljr-test). It starts Clojure.Main,
    # so both tools are needed.
    (dotnetTool "Clojure.Main" "1.12.6" "Clojure.Main"
      "sha256-ZmzPc8bafYM2IvY1tEsPOubx0+UYSefVsXcY3tEdEI4=")
    (dotnetTool "Clojure.Cljr" "0.1.0-beta1" "cljr"
      "sha256-hQFrV3YDoNcuz26tQHh/sS8BQftIuJ+sK/YvWSyhH2M=")
  ];

  env = {
    DOTNET_CLI_TELEMETRY_OPTOUT = "1";
    DOTNET_NOLOGO = "1";
  };

  # `devenv test`: every suite CI runs.
  enterTest = ''
    bb test
    bb cljr-test
    bb cljs-test
  '';
}
