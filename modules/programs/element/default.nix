{
  config,
  lib,
  pkgs,
  unstablePkgs,
  ...
}:

let
  username = config.chvp.username;
in
{
  options.chvp.programs.element.enable = lib.mkOption {
    default = false;
    example = true;
  };

  config = lib.mkIf config.chvp.programs.element.enable {
    chvp.base.zfs.homeLinks = [
      {
        path = ".config/gomuks-desktop";
        type = "cache";
      }
    ];
    home-manager.users.${username}.home.packages = [ unstablePkgs.gomuks-desktop ];
  };
}
