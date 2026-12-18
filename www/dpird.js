// Minimise a card to its header bar, and expand it again.
// The button is added by collapsible_header() in R/helpers.R.
$(document).on('click', '.card-collapse-btn', function (e) {
  e.preventDefault();
  e.stopPropagation();
  var card = $(this).closest('.card');
  card.toggleClass('card-collapsed');
  var open = !card.hasClass('card-collapsed');
  $(this).attr('aria-expanded', open);

  if (open) {
    // Maps and plots were hidden: redraw them at their size
    setTimeout(function () {
      card.find('.leaflet.html-widget').each(function () {
        var w = HTMLWidgets.find('#' + this.id);
        if (w && w.getMap) w.getMap().invalidateSize();
      });
      // Shiny only draws outputs it knows are visible: the 'shown' event
      // makes it check again (otherwise a plot can wait with a spinner)
      card.trigger('shown');
      $(window).trigger('resize');
    }, 50);
  }
});
