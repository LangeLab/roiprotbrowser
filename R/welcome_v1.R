#' Welcome message for the lab's testers (v1 internal testing only)
#'
#' A popup shown the first time the app opens in a browser, thanking the
#' Lange Lab members who test v1. Once it is closed, the browser remembers
#' (localStorage, key `roiprot-welcome-v1-seen`) and does not show it again;
#' where the browser's storage is blocked, it shows each time. TO REMOVE FOR v2: delete this file and the line
#' `welcome_v1()` in `app_ui()`. Nothing else uses it. (v2 gets a welcome
#' page for everyone instead.)
#'
#' It is part of the app's page, so behind the login it appears only once
#' the login is done. A plain Bootstrap 5 modal, opened by the browser when
#' the session starts; closed with the purple button, ✕, Esc or a click
#' beside it.
#' Not shown in the app tests (Shiny's test mode), so it never covers the
#' figure or the ROI popup there.
#'
#' @return The popup's tags, or `NULL` in Shiny's test mode.
#' @noRd
welcome_v1 <- function() {
	if (isTRUE(getOption("shiny.testmode"))) {
		return(NULL)
	}
	tagList(
		div(
			class = "modal fade",
			id = "roiprot-welcome",
			tabindex = "-1",
			`aria-labelledby` = "roiprot-welcome-title",
			`aria-hidden` = "true",
			div(
				class = "modal-dialog modal-dialog-centered",
				div(
					class = "modal-content",
					div(
						class = "modal-header",
						h5(
							class = "modal-title",
							id = "roiprot-welcome-title",
							"Hello, dear member of the Lange Lab!"
						),
						tags$button(
							type = "button",
							class = "btn-close",
							`data-bs-dismiss` = "modal",
							`aria-label` = "Close"
						)
					),
					div(
						class = "modal-body",
						p(
							"Thank you for helping me test the RoiProteinBrowser! The goal is to make",
							"spatial omics figures as easy as possible to create, without taking away",
							"your freedom to customize them."
						),
						p(
							"If something breaks, looks odd or is confusing, please let me know.",
							"I really appreciate your feedback!"
						),
						p("Have fun!"),
						p("Obrigada,", br(), "Bianca, Erik, and Jehan")
					),
					div(
						class = "modal-footer",
						tags$button(
							type = "button",
							class = "btn roiprot-welcome-start",
							`data-bs-dismiss` = "modal",
							"Let's start"
						)
					)
				)
			)
		),
		# purple, like the upload bar
		tags$style(HTML(
			".roiprot-welcome-start {
				--bs-btn-color: #fff;
				--bs-btn-bg: var(--bs-purple);
				--bs-btn-border-color: var(--bs-purple);
				--bs-btn-hover-color: #fff;
				--bs-btn-hover-bg: color-mix(in srgb, var(--bs-purple) 85%, #000);
				--bs-btn-hover-border-color: color-mix(in srgb, var(--bs-purple) 85%, #000);
				--bs-btn-active-color: #fff;
				--bs-btn-active-bg: color-mix(in srgb, var(--bs-purple) 75%, #000);
				--bs-btn-active-border-color: color-mix(in srgb, var(--bs-purple) 75%, #000);
				--bs-btn-focus-shadow-rgb: 111, 66, 193;
			}"
		)),
		# once per browser: remembered in the browser's storage once closed.
		# Where storage is blocked (e.g. a private window), it shows each time.
		tags$script(HTML(
			"(function () {
				var key = 'roiprot-welcome-v1-seen';
				var seen = false;
				try { seen = window.localStorage.getItem(key) === 'yes'; } catch (e) {}
				if (seen) return;
				$(document).one('shiny:sessioninitialized', function () {
					var el = document.getElementById('roiprot-welcome');
					el.addEventListener('hidden.bs.modal', function () {
						try { window.localStorage.setItem(key, 'yes'); } catch (e) {}
					}, { once: true });
					bootstrap.Modal.getOrCreateInstance(el).show();
				});
			})();"
		))
	)
}
