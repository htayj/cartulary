{ pkgs, revision }:

let
  source = pkgs.lib.fileset.toSource {
    root = ../..;
    fileset = pkgs.lib.fileset.unions [ ../../cartulary.asd ../../src ];
  };
  lisp = pkgs.sbcl.withPackages (ps: with ps; [
    lisa postmodern hunchentoot dexador jzon closer-mop
    bordeaux-threads uuid cl-ppcre alexandria
  ]);
  bootstrap = pkgs.writeText "cartulary-bootstrap.lisp" ''
    (require :asdf)
    (push #p"${source}/" asdf:*central-registry*)
    (asdf:initialize-output-translations
     (list :output-translations
           (list #p"${source}/**/*.*" (merge-pathnames #p"fasl/**/*.*" *load-truename*))
           :inherit-configuration))
    (asdf:load-system "cartulary/server")
  '';
  launch = pkgs.writeText "cartulary-launch.lisp" ''
    (load (merge-pathnames "bootstrap.lisp" *load-truename*))
    (uiop:quit (cartulary.gateway:main))
  '';
  gateway = pkgs.runCommand "cartulary-gateway" {
    nativeBuildInputs = [ lisp pkgs.makeBinaryWrapper ];
  } ''
    mkdir -p "$out/bin" "$out/lib/cartulary"
    cp ${bootstrap} "$out/lib/cartulary/bootstrap.lisp"
    cp ${launch} "$out/lib/cartulary/launch.lisp"
    # Ship FASLs from the pinned compiler and keep its process heap out of the image.
    sbcl --script "$out/lib/cartulary/bootstrap.lisp"
    makeWrapper ${lisp}/bin/sbcl "$out/bin/cartulary" \
      --add-flags "--script $out/lib/cartulary/launch.lisp"
  '';
  uid = "10001";
  gid = "10001";
in
pkgs.dockerTools.buildLayeredImage {
  name = "cartulary";
  tag = "latest";
  architecture = "amd64";

  extraCommands = ''
    mkdir -p etc tmp
    chmod 1777 tmp
    printf 'root:x:0:0:root:/root:/sbin/nologin\ncartulary:x:${uid}:${gid}:Cartulary:/tmp:/sbin/nologin\n' > etc/passwd
    printf 'root:x:0:\ncartulary:x:${gid}:\n' > etc/group
  '';

  config = {
    Entrypoint = [ "${gateway}/bin/cartulary" ];
    User = "${uid}:${gid}";
    WorkingDir = "/tmp";
    Env = [ "SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt" ];
    ExposedPorts = { "7070/tcp" = { }; };
    Labels = { "org.opencontainers.image.revision" = revision; };
  };
}
