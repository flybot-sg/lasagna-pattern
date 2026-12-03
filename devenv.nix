{ pkgs, ... }:

let
  jdk = pkgs.jdk21;
in
{
  # https://devenv.sh/packages/
  packages = [ 
    pkgs.git
    jdk
    # pkgs.clojure runs on the JDK it was built with, not the one on PATH.
    (pkgs.clojure.override { inherit jdk; })
    pkgs.python3
    # node, for the ClojureScript test runs (shadow-cljs :node-test)
    pkgs.nodejs
    # `dot`, for robertluo.state-graph.check/draw!. Writing the graphviz SOURCE
    # (:format :dot) is a spit and needs nothing; rendering it — and looking at it,
    # which is the point — needs the binary.
    # babashka, for the two things this repository runs OUTSIDE a JVM: the
    # PostToolUse gate in .claude/hooks, and code-edit/bin/clj-edit. Both exist
    # because a JVM start is the difference between a check you run and a check
    # you skip — ~70ms against ~2s — and both were relying on whatever bb
    # happened to be in the developer's own profile. Declaring it is what makes
    # them the repository's tools rather than this machine's.
    pkgs.babashka
  ];
}
