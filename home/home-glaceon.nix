{
  lib,
  pkgs,
  asimov,
  leaf,
  ...
}:
let
  asimovPkg = pkgs.callPackage ../packages/asimov/default.nix { src = asimov; };
  # Swift is needed to build leaf's WebKit browser helper; without it
  # `leaf browser` is left out of the build.
  leafPkg = leaf.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
    nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.swift ];
  });
in
{
  home.packages = with pkgs; [
    watchman
    asimovPkg
    leafPkg
  ];

  # Hourly to match Time Machine's backup interval, so new worktrees are
  # excluded before most backups pick them up.
  launchd.agents.asimov = {
    enable = true;
    config = {
      Label = "com.stevegrunwell.asimov";
      ProgramArguments = [ "${asimovPkg}/bin/asimov" ];
      RunAtLoad = true;
      StartInterval = 3600;
    };
  };

  programs.mise.enable = true;

  programs.claude-code = {
    settings = {
      model = "opus";
      advisorModel = "fable";

      # Opens plans in a leaf pane for review before Claude exits plan mode.
      hooks.PermissionRequest = [
        {
          matcher = "ExitPlanMode";
          hooks = [
            {
              type = "command";
              command = "${lib.getExe leafPkg} hook claude";
              timeout = 86400;
            }
          ];
        }
      ];
    };

    skills = lib.genAttrs [
      "leaf"
      "leaf-plan"
      "leaf-review"
      "leaf-config"
    ] (name: "${leaf}/skills/${name}");
  };

  targets.darwin = {
    copyApps.enable = true;
    linkApps.enable = false;
  };

  imports = [
    ./zed
  ];
}
