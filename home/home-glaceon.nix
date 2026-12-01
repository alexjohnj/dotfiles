{
  pkgs,
  asimov,
  leaf,
  ...
}:
let
  asimovPkg = pkgs.callPackage ../packages/asimov/default.nix { src = asimov; };
in
{
  home.packages = with pkgs; [
    watchman
    asimovPkg
    leaf.packages.${pkgs.stdenv.hostPlatform.system}.default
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

  programs.claude-code.settings = {
    model = "opus";
    advisorModel = "fable";
  };

  targets.darwin = {
    copyApps.enable = true;
    linkApps.enable = false;
  };

  imports = [
    ./zed
  ];
}
