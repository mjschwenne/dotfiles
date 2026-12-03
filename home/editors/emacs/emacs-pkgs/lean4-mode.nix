{
  melpaBuild,
  fetchFromGitHub,
  gnumake,
  dash,
  lsp-mode,
  magit-section,
}:
melpaBuild rec {
  ename = "lean4-mode";
  pname = "lean4-mode";
  version = "20261202";
  src = fetchFromGitHub {
    owner = "leanprover-community";
    repo = pname;
    rev = "32daa3e56120e6bfc88fcdfa297c4af04b3c08b0";
    hash = "sha256-Zn2f98bm9tykyg/T0TfP+KbiI+OVCT636anJ2+zkCuA=";
  };
  files = ''(:defaults "data")'';
  propagatedUserEnvPkgs = [
    dash
    lsp-mode
    magit-section
  ];
  buildInputs = [ gnumake ] ++ propagatedUserEnvPkgs;
}
