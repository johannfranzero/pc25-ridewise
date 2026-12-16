// RideWise dashboard: sidebar navigation and sign-out redirect.
$(document).on('click', '[data-page]', function (e) {
  e.preventDefault();
  var page = $(this).data('page');
  $('.rw-nav-link').removeClass('active');
  $('.rw-nav-link[data-page="' + page + '"]').addClass('active');
  Shiny.setInputValue('nav', page, { priority: 'event' });
  window.scrollTo(0, 0);
});

// After "Log out" the server ends the session; the browser leaves the app
// and shows the static signed-out page.
Shiny.addCustomMessageHandler('rw-redirect', function (url) {
  window.location.replace(url);
});
