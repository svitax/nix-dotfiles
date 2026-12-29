{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
  ffmpeg-headless,
  playwright-driver,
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

  postPatch = ''
    substituteInPlace video-local.ts \
      --replace-fail '"yt-dlp"' '"${lib.getExe yt-dlp}"' \
      --replace-fail '"ffmpeg"' '"${lib.getExe' ffmpeg-headless "ffmpeg"}"' \
      --replace-fail '"ffprobe"' '"${lib.getExe' ffmpeg-headless "ffprobe"}"'
    substituteInPlace chromium.ts \
      --replace-fail '"playwright-core"' '"${playwright-driver}/index.mjs"' \
      --replace-fail 'chromium.launch()' 'chromium.launch({ executablePath: "${playwright-driver.browsers-chromium}/chromium-${playwright-driver.browsersJSON.chromium.revision}/chrome-linux64/chrome" })'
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
