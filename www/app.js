/* Labour Market Statistical Briefing — UI interactions */
(function ($) {
  'use strict';

  /* Switch the preview tab-pane to the tab name stored on any
     element with a data-preview-tab attribute (typically the
     Dashboard / Top Ten / Summary / OECD action buttons). */
  $(document).on('click', '[data-preview-tab]', function () {
    var target = $(this).data('preview-tab');
    if (!target) return;
    var $link = $('#preview_tabs a[data-value="' + target + '"]');
    if ($link.length) $link.tab('show');
  });

  /* Show a loader inside a uiOutput container as soon as its
     corresponding preview button is clicked; the server replaces
     the contents when ready. */
  function showLoader(containerId, label) {
    $('#' + containerId).html(
      '<div class="loader-block"><span class="loader"></span>' +
      '<strong>' + label + '</strong></div>'
    );
  }
  $(document).on('click', '#preview_dashboard, #manual_preview_dashboard', function () {
    showLoader('dashboard_preview', 'Loading dashboard…');
  });
  $(document).on('click', '#preview_topten, #manual_preview_topten', function () {
    showLoader('topten_preview', 'Loading top ten…');
  });
  $(document).on('click', '#auto_preview_summary, #manual_preview_summary', function () {
    showLoader('summary_preview', 'Loading summary…');
  });
  $(document).on('click', '#auto_preview_oecd, #manual_preview_oecd', function () {
    showLoader('oecd_preview', 'Loading OECD data…');
  });
})(jQuery);
