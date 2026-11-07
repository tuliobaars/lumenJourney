/* Lumen study story - Shiny bridge. The page sends data requests with
 * Shiny.setInputValue("lumen_story_request", ...) (see the "Study data" panel);
 * the server answers with the "lumen-story-data" custom message. */
(function () {
  if (!window.Shiny || !window.Shiny.addCustomMessageHandler) return;
  window.Shiny.addCustomMessageHandler('lumen-story-data', function (msg) {
    if (window.LumenStory) window.LumenStory.onShinyMessage(msg);
  });
})();
