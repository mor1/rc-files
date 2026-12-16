{ pkgs, ... }: {
  home.packages =
    with pkgs;
    let
      handlr_regex_0_12_1_pkgs = import (builtins.fetchGit {
        # Descriptive name to make the store path easier to identify
        name = "my-old-revision";
        url = "https://github.com/NixOS/nixpkgs/";
        ref = "refs/heads/nixpkgs-unstable";
        rev = "e6f23dc08d3624daab7094b701aa3954923c6bbb";
      }) { inherit (pkgs) system; };

      cli = [
        # compendium # strace but better ux
        # headson # https://github.com/kantord/headson
        # inotify-tools # commands using inotify/dnotify APIs
        # kelpsget # https://github.com/davimf721/KelpsGet
        # quien # github:retlehs/quien # better whois cli

        aria2 # feature rich wget/curl
        dateutils # fiddle with dates
        dig # because DNS
        doxx # view .docx in terminal
        exiftool # manipulate images
        fastfetch # improved `neofetch` system info display
        fclones # duplicate filefinder
        ffmpeg_7 # manipulate media files
        file # identify filetype by magic
        get_iplayer # download from iPlayer
        ghostscript # ps etc
        gocryptfs # encrypted filesystem image support, replaces `cryfs'
        handlr_regex_0_12_1_pkgs.handlr-regex # manage XDG Open mappings
        himalaya # manage emails
        html-tidy # tidy HTML
        htmlq # `jq` for HTNL
        hwloc # interrogate hardware configuration
        imagemagick # image manipulation tools
        inetutils # internet interactions
        internetarchive # internet archive
        jdupes # file duplicate finder
        jhead # jpeg exif header manipulation tool
        lsof # list open file handles
        lynx # cli web browser
        mupdf # PDF manipulation
        nh # better, integrated, nix cli
        offlineimap # download emails
        pandoc # document processing and conversion
        pass # password manager
        pdfcpu # `optimize` for PDF optimisation
        pdftk # more PDF manipulation
        playerctl # CLI control of media players incl. elisa, rhythmbox, vlc
        poppler-utils # pdftotext and friends
        psmisc # process tools
        qpdf # yet more PDF manipulation
        stow # manage dotfiles via symlinks
        subversion # hysterical raisins
        sysstat # system stats
        traceroute
        tree # tree-format recursive ls
        unzip # what it says on the tin, because zip can't unzip
        wget # network downloader
        which # locate command in $PATH
        yt-dlp # youtube download
        zip # what it says on the tin
        zola # static site generation
      ];
      nu_posix = [
        # brush # rusty bash
        # flash # fast inotify replacement, https://github.com/sage-scm/flash/

        bat # better cat
        bat-extras.batdiff
        bottom # btm ~ better top, htop, etc
        broot # interactive directory navigation
        bttf # better date
        chafa # terminal graphics viewer
        ctpv # terminal file previewer
        cyme # better `lsusb`
        delta # better syntax highlighting diff
        dotter # manage dotfiles by copying via a config.toml
        dua # disk usage, interactively
        dysk # prettier `mount` listing
        eza # improved `ls`
        fd # `find` replacement
        fend # better CLI calculator
        # glances # another better `top`, at a glance # INSECURE dependency python314Packages.python-jose
        gptman # GPT partition manager
        hexyl # hex pretty printer
        htop # graphical top
        iotop # io top
        just # updated gnumake replacement
        procs # better ps
        ripgrep # rg ~ `grep` replacement
        snitch # better `ss`/`netstat`
        sudo-rs # memory-safe `sudo`
        uutils-coreutils-noprefix # replaces GNU `coreutils`
        uutils-findutils # replaces GNU `findutils`
        viddy # better `watch`
        watchexec # better `inotify`
      ];
    in
    cli ++ nu_posix;

  programs = {
    bash = {
      enable = false;
      enableCompletion = false;
    };

    command-not-found.enable = false;
    nix-index = {
      enable = true;
      enableBashIntegration = true;
    };

    direnv = {
      enable = true;
      enableBashIntegration = true;
      nix-direnv.enable = true;
    };

    fzf = {
      enable = true;
      enableBashIntegration = true;
    };

    lf = {
      enable = false;

      previewer = {
        keybinding = "i";
        source = "${pkgs.ctpv}/bin/ctpv";
      };

      extraConfig = ''
        &${pkgs.ctpv}/bin/ctpv -s $id
        cmd on-quit %${pkgs.ctpv}/bin/ctpv -e $id
        set cleaner ${pkgs.ctpv}/bin/ctpvclear
      '';
    };

    mu.enable = true;
  };
}
