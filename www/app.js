/* Labour Market Statistical Briefing — UI interactions */
(function ($) {
  'use strict';

  // Map each preview action button to its preview card anchor.
  var PREVIEW_MAP = {
    'preview_dashboard':       'dashboard',
    'manual_preview_dashboard':'dashboard',
    'preview_topten':          'topten',
    'manual_preview_topten':   'topten',
    'auto_preview_summary':    'summary',
    'manual_preview_summary':  'summary',
    'auto_preview_oecd':       'oecd',
    'manual_preview_oecd':     'oecd'
  };

  // Show a loader inside the matching uiOutput as soon as the button is
  // clicked; the server replaces it when the render completes.
  function showLoader(pane, label) {
    var $p = $('#' + pane);
    if (!$p.length) return;
    $p.html(
      '<div class="loader-block"><span class="loader"></span>' +
      '<strong>' + label + '</strong></div>'
    );
  }

  var LABELS = {
    dashboard: 'Loading dashboard…',
    topten:    'Loading top ten…',
    summary:   'Loading summary…',
    oecd:      'Loading OECD data…'
  };

  $(document).on('click', 'button[id], a[id]', function () {
    var btnId = this.id;
    var section = PREVIEW_MAP[btnId];
    if (!section) return;

    // 1. drop a loader in the right pane
    showLoader(section + '_preview', LABELS[section]);

    // 2. highlight the active card
    $('.preview-card').removeClass('is-active');
    var $card = $('#card-' + section).addClass('is-active');

    // 3. smooth-scroll to it (native smooth via CSS also applies)
    if ($card.length) {
      var top = $card.offset().top - 16;
      $('html, body').animate({ scrollTop: top }, 320);
    }
  });

  // When Shiny updates an output, flag its card as populated so the
  // :empty CSS placeholder stops showing.
  $(document).on('shiny:value', function (event) {
    var id = event.target && event.target.id;
    if (!id) return;
    var match = id.match(/^(dashboard|topten|summary|oecd)_preview$/);
    if (match) $('#card-' + match[1]).addClass('has-content');
  });
})(jQuery);
