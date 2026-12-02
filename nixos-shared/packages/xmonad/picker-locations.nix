# super+d <key> fuzzy-picks a file under root (rofiFilePicker). Uppercase key =
# shift. root is expanded by the shell at spawn time.
[
  {
    key = "S";
    name = "stuff";
    root = "$HOME/Stuff";
    # yyyy-mm/dd-host/topic/file: 5.2k rows vs 147k unlimited, most of which
    # are decompiled-APK trees below that.
    depth = 4;
  }
  {
    key = "t";
    name = "today";
    # A symlink stuff-today keeps pointing at today's dated dir.
    root = "$HOME/Stuff/Today";
    follow = true;
  }
  {
    key = "d";
    name = "downloads";
    root = "$HOME/Downloads";
  }
  {
    key = "e";
    name = "epubs";
    root = "$HOME/Syncthing/ePubs";
    # Skips reader sidecars (.lua, .json, ...) living next to the books.
    ext = [ "epub" "azw3" "mobi" "pdf" "cbz" "cbr" ];
  }
]
