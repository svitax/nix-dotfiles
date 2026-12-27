{ srcOnly, fetchFromGitHub }:

srcOnly {
  name = "open-pstack";
  src = fetchFromGitHub {
    owner = "ericlitman";
    repo = "open-pstack";
    rev = "7e15f0fd2abed79d0161813eafdce5b42f08a8b9";
    hash = "sha256-uUie5j/8h23erT/N35V7Cz3jw5zX8BefxqogAaOGkpg=";
  };
}
