{
  inputs,
  ...
}:
{
  flake.templates = import (inputs.self + /templates);
}
