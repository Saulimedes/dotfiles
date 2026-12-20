{ lib, pkgs, ... }:
let
  server = "192.168.178.27";
  shares = {
    movies = "Movies";
    tvshows = "TV Shows";
    anime = "Anime";
    music = "Music";
    ebooks = "Ebooks";
    documents = "Documents";
    audiobooks = "Audiobooks";
    stuff = "Stuff";
  };
in
{
  environment.systemPackages = [ pkgs.cifs-utils ];

  fileSystems = lib.mapAttrs' (
    name: share:
    lib.nameValuePair "/mnt/unraid/${name}" {
      device = "//${server}/${share}";
      fsType = "cifs";
      options = [
        "guest"
        "uid=1000"
        "gid=100"
        "iocharset=utf8"
        "file_mode=0644"
        "dir_mode=0755"
        "noauto"
        "nofail"
        "x-systemd.automount"
        "x-systemd.idle-timeout=300"
        "x-systemd.mount-timeout=10s"
      ];
    }
  ) shares;
}
