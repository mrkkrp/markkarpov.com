{
  description = "Mark Karpov's personal web site";
  inputs = {
    haskellNix = {
      url = "github:ican-group/haskell.nix";
      # prevent nix-direnv from fetching stackage
      inputs.stackage.url = "github:input-output-hk/empty-flake";
    };
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    # A statically linked release, so that Tilia does not need its own GHC.
    tilia = {
      url = "https://github.com/mrkkrp/tilia/releases/download/v0.2.0.0/tilia-0.2.0.0-x86_64-linux.tar.gz";
      flake = false;
    };
  };
  outputs = { self, nixpkgs, haskellNix, tilia }:
    let
      system = "x86_64-linux";
      # Must be one of the compilers that haskell.nix CI pushes to
      # cache.zw3rk.com, or CI will end up building GHC.
      compiler = "ghc9124";
      pkgs = import nixpkgs {
        inherit system;
        config.allowUnfree = true;
      };
      haskellNixPkgs = import nixpkgs {
        inherit system;
        config = haskellNix.config // { allowUnfree = true; };
        overlays = [ haskellNix.overlay ];
      };
      hsProject = haskellNixPkgs.haskell-nix.cabalProject {
        src = pkgs.lib.sourceByRegex ./. [
          "^app.*$"
          "^lib.*$"
          "^markkarpov-com\.cabal$"
          "^cabal\.project$"
          "^README\.md$"
        ];
        compiler-nix-name = compiler;
        modules = [{
          packages.markkarpov-com.components = {
            library.preBuild = tiliaCheck "lib:markkarpov-com";
            exes.mk-com.preBuild = tiliaCheck "exe:mk-com";
          };
        }];
      };
      tiliaCheck = target: ''
        ${tilia}/tilia check ${target} \
          --build-plan ${hsProject.plan-nix}/plan.json \
          --no-cache \
          --no-downloads \
          --must-not-decline
      '';
      hsPkgs = hsProject.hsPkgs;
      mk-com = hsPkgs.markkarpov-com.components.exes.mk-com;

      siteSourceRegex = [
        "^about\.md$"
        "^attachment.*$"
        "^env\.yaml$"
        "^megaparsec.*$"
        "^post.*$"
        "^resume$"
        "^resume/resume\.md$"
        "^templates.*$"
        "^tutorial.*$"
        "^writing.*$"
      ];
      texlive = pkgs.texlive.combine {
        inherit (pkgs.texlive)
          cm-super
          enumitem
          etoolbox
          fontspec
          lastpage
          microtype
          pgf
          scheme-basic
          sectsty
          ucs
          unicode-math
          upquote
          xcolor
          xelatex-dev;
      };
      mkResume = site: pkgs.stdenv.mkDerivation {
        name = "resume-in-pdf";
        dontUnpack = true;
        buildInputs = [
          pkgs.htmlq
          pkgs.pandoc
          pkgs.python3Packages.fonttools
          texlive
        ];
        LANG = "en_US.UTF-8";
        FONTCONFIG_FILE = pkgs.makeFontsConf {
          fontDirectories = [
            pkgs.google-fonts
          ];
        };
        buildPhase = ''
          # The website's sans-serif is Noto Sans. google-fonts ships it only as
          # a variable font, which xelatex's PDF backend (xdvipdfmx) cannot
          # embed, so instance out static Regular/Bold weights to feed pandoc.
          mkdir fonts
          notosans='${pkgs.google-fonts}/share/fonts/truetype/NotoSans[wdth,wght].ttf'
          fonttools varLib.instancer "$notosans" wght=400 wdth=100 -o fonts/NotoSans-Regular.ttf
          fonttools varLib.instancer "$notosans" wght=700 wdth=100 -o fonts/NotoSans-Bold.ttf

          htmlq --remove-nodes 'div.content > ul:first-of-type > li:last-child' --remove-nodes 'a.anchor' --remove-nodes 'svg' 'div.content' < ${site}/resume.html > resume-body.html
          sed -i 's,<h1>Resume</h1>,<h1>Mark Karpov</h1>,' resume-body.html
          pandoc --from=html --to=pdf --pdf-engine=xelatex \
            --metadata-file=${./resume/metadata.yaml} \
            -V mainfont='NotoSans-Regular.ttf' \
            -V 'mainfontoptions:Path='"$PWD"'/fonts/' \
            -V 'mainfontoptions:BoldFont=NotoSans-Bold.ttf' \
            resume-body.html -o resume.pdf
        '';
        installPhase = ''
          mkdir "$out"
          cp resume.pdf $out/resume.pdf
        '';
      };
      mkSiteInner = doCheck: isPreview: pkgs.stdenv.mkDerivation {
        name = "mk-com-inner";
        buildInputs = [
          mk-com
          pkgs.glibcLocales
          pkgs.validator-nu
          pkgs.zlib
        ];
        LANG = "en_US.UTF-8";
        src = pkgs.lib.sourceByRegex ./. siteSourceRegex;
        buildPhase = ''
          mk-com
          mkdir -p _build/static/css
          cp ${styles}/css/styles.css _build/static/css/styles.css
          echo 'User-agent: *' > _build/robots.txt
        '' + (if isPreview
        then ''
          echo 'Disallow: /' >> _build/robots.txt
        ''
        else "");
        inherit doCheck;
        checkPhase = ''
          vnu --version
          vnu --skip-non-html --Werror --verbose _build/
        '';
        installPhase = ''
          mkdir "$out"
          cp -r _build/. "$out/"
        '';
      };
      mkSite = doCheck: isPreview: withResumePdf:
        let
          site = mkSiteInner doCheck isPreview;
          resume = mkResume site;
        in
        pkgs.runCommand "mk-com" { } ''
          mkdir "$out"
          cp -r ${site}/. "$out/"
          chmod -R u+w "$out"
          ${pkgs.lib.optionalString withResumePdf ''
            cp ${resume}/resume.pdf "$out/resume.pdf"
          ''}
        '';
      styles = pkgs.stdenv.mkDerivation {
        name = "mk-com-styles";
        src = pkgs.lib.sourceByRegex ./. [
          "^styles.*$"
          "^templates.*$"
          "^lib.*$"
        ];
        nativeBuildInputs = [ pkgs.tailwindcss_4 ];
        buildPhase = ''
          tailwindcss \
            --input styles/app.css \
            --output styles.css \
            --cwd . \
            --minify
        '';
        installPhase = ''
          mkdir -p "$out/css"
          cp styles.css "$out/css/styles.css"
        '';
      };
    in
    rec {
      inherit compiler styles;
      resume = mkResume site-quick;
      netlify-cli = pkgs.netlify-cli;
      app = mk-com;
      site = mkSite true false true;
      site-quick = mkSite false false false;
      site-preview = mkSite true true true;
      defaultPackage.x86_64-linux = site;
      devShells.x86_64-linux.default = hsProject.shellFor {
        tools.cabal = "latest";
        withHoogle = false;
        exactDeps = false;
      };
      apps.x86_64-linux.netlify = {
        type = "app";
        program = "${pkgs.netlify-cli}/bin/netlify";
      };
    };
  nixConfig = {
    extra-substituters = [
      "https://cache.zw3rk.com"
      "https://markkarpov-sites.cachix.org"
    ];
    extra-trusted-public-keys = [
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
      "markkarpov-sites.cachix.org-1:tzrAG4NHl/VkbtjotbuQJ7kCSaq/dkzj2IaSUgxo4Gs="
    ];
  };
}
