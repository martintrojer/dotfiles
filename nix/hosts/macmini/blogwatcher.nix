{
  lib,
  buildGoModule,
  fetchFromGitHub,
}:

buildGoModule rec {
  pname = "blogwatcher";
  version = "0.0.4";

  src = fetchFromGitHub {
    owner = "Hyaxia";
    repo = "blogwatcher";
    rev = "v${version}";
    hash = "sha256-Wng43S7B12HO1HIACpUqORL9bUtpxtS4qGa+0i87IXg=";
  };

  vendorHash = "sha256-TfcMKlr/mdElYLf2zw9iNLJgGVJzMVg97jJm015ClTQ=";

  subPackages = [ "cmd/blogwatcher" ];

  ldflags = [
    "-s"
    "-w"
    "-X github.com/Hyaxia/blogwatcher/internal/version.Version=${version}"
  ];

  env.CGO_ENABLED = 0;

  meta = {
    description = "Track blog articles and detect new posts";
    homepage = "https://github.com/Hyaxia/blogwatcher";
    license = lib.licenses.mit;
    mainProgram = "blogwatcher";
  };
}
