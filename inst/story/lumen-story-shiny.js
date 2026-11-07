/* Lumen study story - Shiny bridge. The page sends data requests with
 * Shiny.setInputValue("lumen_story_request", ...) (see the "Study data" panel)
 * and the password with Shiny.setInputValue("lumen_story_auth", ...); the
 * server answers with the "lumen-story-data" and "lumen-story-auth" custom
 * messages. */
(function () {
  if (!window.Shiny || !window.Shiny.addCustomMessageHandler) return;
  window.Shiny.addCustomMessageHandler('lumen-story-data', function (msg) {
    if (window.LumenStory) window.LumenStory.onShinyMessage(msg);
  });
  window.Shiny.addCustomMessageHandler('lumen-story-auth', function (msg) {
    if (window.LumenStory) window.LumenStory.onShinyAuth(msg);
  });
})();
