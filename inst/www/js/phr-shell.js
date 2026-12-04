// Clicks a DOM element by id (e.g. the hidden shinyFiles save button) on
// request from the server.
if (window.Shiny) {
  Shiny.addCustomMessageHandler("phr_click_element", function (id) {
    var el = document.getElementById(id);
    if (el) el.click();
  });
}
