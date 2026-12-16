// The page loads no Bootstrap, but two kinds of markup still expect its
// Bootstrap 3 jQuery plugins:
//
// - Shiny's showModal() and removeModal() call $(...).modal().
// - shinyWidgets' button groups (mc_buttons, mc_multiple_buttons) mark their
//   container with data-toggle="buttons" and rely on Bootstrap's button
//   plugin to check the hidden input and set 'active' on a click.
//
// This file provides just those parts. 'tailwind.css' and 'surveydown.css'
// style the result.
(function ($) {
  if (!$) return;

  // Modal ---------------------------------------------------------------------

  if (!$.fn.modal) {
    var showModal = function ($modal) {
      if (!$('.modal-backdrop').length) {
        $('<div class="modal-backdrop fade in show"></div>').appendTo(document.body);
      }
      $(document.body).addClass('modal-open');
      $modal.css('display', 'block').attr('aria-modal', 'true').removeAttr('aria-hidden');
      // One frame with 'display: block' first, so the fade runs
      requestAnimationFrame(function () {
        $modal.addClass('in show');
        $modal.trigger('shown.bs.modal');
      });
    };

    var hideModal = function ($modal) {
      $modal.removeClass('in show').css('display', 'none').attr('aria-hidden', 'true');
      $('.modal-backdrop').remove();
      $(document.body).removeClass('modal-open');
      $modal.trigger('hidden.bs.modal');
    };

    $.fn.modal = function (action) {
      return this.each(function () {
        if (action === 'hide') {
          hideModal($(this));
        } else {
          showModal($(this));
        }
      });
    };

    $(document).on('click', '[data-dismiss="modal"], [data-bs-dismiss="modal"]', function () {
      $(this).closest('.modal').modal('hide');
    });
  }

  // Button groups ---------------------------------------------------------------

  $(document).on('click', '[data-toggle="buttons"] .btn', function (event) {
    var $btn = $(this);
    var $input = $btn.find('input[type="radio"], input[type="checkbox"]').first();
    if (!$input.length || $btn.is('.disabled, :disabled')) return;

    var changed = true;
    if ($input.prop('type') === 'radio') {
      if ($input.prop('checked')) {
        changed = false;
      } else {
        $btn.closest('[data-toggle="buttons"]').find('.btn.active').removeClass('active');
        $btn.addClass('active');
        $input.prop('checked', true);
      }
    } else {
      $input.prop('checked', !$input.prop('checked'));
      $btn.toggleClass('active', $input.prop('checked'));
    }

    if (changed) $input.trigger('change');
    // A click on the button itself, not the hidden input, would otherwise
    // reach the input a second time and undo the toggle
    if (!$(event.target).is('input')) event.preventDefault();
  });
})(window.jQuery);
