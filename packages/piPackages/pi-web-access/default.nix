{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
  ffmpeg-headless,
  yt-dlp,
}:
buildNpmPackage (finalAttrs: {
  pname = "pi-web-access";
  version = "0.49.0";

  src = fetchFromGitHub {
    owner = "nicobailon";
    repo = "pi-web-access";
    tag = "v${finalAttrs.version}";
    hash = "sha256-9ObBLnQFzfvq/3s27RGeW+VXwaK5x5Sz9wI8ihLWpRw=";
  };

  npmDepsHash = "sha256-mM4IjU8aeIQOyGwvG0T5rhvCFo+XhjQ4tfScnAYZLg4=";

  patches = [
    ./searxng-categories.patch
    ./local-video.patch
  ];

  postPatch = ''
    substituteInPlace video-local.ts \
      --replace-fail '"yt-dlp"' '"${lib.getExe yt-dlp}"' \
      --replace-fail '"ffmpeg"' '"${lib.getExe' ffmpeg-headless "ffmpeg"}"' \
      --replace-fail '"ffprobe"' '"${lib.getExe' ffmpeg-headless "ffprobe"}"'
  '';

  postBuild = ''
    node scripts/pi-extensions-dist.js dist
  '';

  meta = {
    description = "Web search, content extraction, and video understanding for the pi coding agent";
    homepage = "https://github.com/nicobailon/pi-web-access";
    license = lib.licenses.mit;
  };
})
