inputs: {
  default = final: prev: let
    inherit (final) callPackage;
    inherit (inputs) stumpwm grobi gmdb2;
  in {
    brave-incognito = callPackage ./brave-incognito.nix {};
    browser = callPackage ./browser.nix {};
    cl-hyperspec = callPackage ./cl-hyperspec.nix {};
    code-cursor = import ./code-cursor.nix final prev;
    dmenu = import ./dmenu.nix final prev;
    extract_eml = callPackage ./extract_eml.nix {};
    filename_put_duration = callPackage ./filename_put_duration.nix {};
    format_seconds = callPackage ./format_seconds.nix {};
    gmdb2 = callPackage ./gmdb2.nix {src = gmdb2;};
    grobi = import ./grobi.nix final prev grobi;
    image-dired-external-viewer = callPackage ./image-dired-external-viewer.nix {};
    image_clipboard = callPackage ./image_clipboard.nix {};
    install_keys = callPackage ./install_keys.nix {};
    interval_timer = callPackage ./interval_timer.nix {};
    make_backup = callPackage ./make_backup.nix {};
    mpvi = callPackage ./mpvi.nix {};
    notifiers = callPackage ./notifiers.nix {};
    preparehd = callPackage ./preparehd.nix {};
    qrshow = callPackage ./qrshow.nix {};
    recode_video = callPackage ./recode_video.nix {};
    resize_video = callPackage ./resize_video.nix {};
    select_music_dir = callPackage ./select_music_dir.nix {};
    select_ytdl_fmt = callPackage ./select_ytdl_fmt.nix {};
    sort_videos_by_duration = callPackage ./sort_videos_by_duration.nix {};
    strip_video = callPackage ./strip_video.nix {};
    stumpwm = callPackage ./stumpwm {
      src = stumpwm;
      withSlynk = true;
    };
    sudo_askpass = callPackage ./sudo_askpass.nix {};
    view-html-mail = callPackage ./view-html-mail {};
    video_seconds = callPackage ./video_seconds.nix {};
    wallpapers = callPackage ./wallpapers {};
    watch_time = callPackage ./watch_time.nix {};
    ytdl = callPackage ./ytdl.nix {};
    ytdla = callPackage ./ytdla.nix {};
    ytdlap = callPackage ./ytdlap.nix {};
    ytdli = callPackage ./ytdli.nix {};
    ytdlm = callPackage ./ytdlm.nix {};
    ytdlmp = callPackage ./ytdlmp.nix {};
    ytdlp = callPackage ./ytdlp.nix {};

    fortivpn = callPackage ./fortivpn.nix {};
    # mahogany = callPackage ./mahogany.nix {};
  };
}
