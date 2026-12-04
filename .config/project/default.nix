### All available options for this file are listed in
### https://sellout.github.io/project-manager/options.xhtml
{
  config,
  lib,
  ...
}: {
  project = {
    name = "extended-faces";
    summary = "Inheritance-based faces for Emacs";
  };

  ## formatting
  programs.vale.vocab.${config.project.name}.accept = [
    "dired"
    "docstring"
    "Fira"
    "speedbar"
  ];

  ## publishing
  services.flakehub.name = lib.mkForce "sellout/emacs-extended-faces";
  services.github.settings.repository.name = lib.mkForce "emacs-extended-faces";
  services.github.settings.repository.private = false;
  services.github.settings.repository.topics = [];
}
