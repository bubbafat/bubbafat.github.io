// Adds a "copy" button to every code block on the page.
(function () {
	var COPY = '<svg viewBox="0 0 24 24" aria-hidden="true"><rect x="9" y="9" width="12" height="12" rx="2"/><path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/></svg>';
	var DONE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M20 6 9 17l-5-5"/></svg>';

	// For browsers, or plain-http previews, without the Clipboard API
	function fallbackCopy(text) {
		var area = document.createElement('textarea');
		area.value = text;
		area.setAttribute('readonly', '');
		area.style.position = 'fixed';
		area.style.opacity = '0';
		document.body.appendChild(area);
		area.select();
		var ok = document.execCommand('copy');
		document.body.removeChild(area);
		return ok ? Promise.resolve() : Promise.reject();
	}

	function copy(text) {
		if (navigator.clipboard && window.isSecureContext) {
			return navigator.clipboard.writeText(text).catch(function () {
				return fallbackCopy(text);
			});
		}
		return fallbackCopy(text);
	}

	document.querySelectorAll('.page__content pre').forEach(function (pre) {
		// The button goes on a wrapper so it stays put when the code scrolls sideways
		var block = pre.closest('.highlighter-rouge');
		if (!block) {
			block = document.createElement('div');
			pre.parentNode.insertBefore(block, pre);
			block.appendChild(pre);
		}
		block.classList.add('code-block');

		var button = document.createElement('button');
		var timer;
		function show(icon, label) {
			button.innerHTML = icon + '<span>' + label + '</span>';
		}
		button.type = 'button';
		button.className = 'code-block__copy';
		button.setAttribute('aria-live', 'polite');
		show(COPY, 'Copy');

		button.addEventListener('click', function () {
			// Drop the final newline so pasting into a terminal doesn't run it right away
			var text = (pre.querySelector('code') || pre).textContent.replace(/\n$/, '');
			copy(text).then(function () {
				show(DONE, 'Copied');
			}, function () {
				show(COPY, 'Failed');
			});
			clearTimeout(timer);
			timer = setTimeout(function () { show(COPY, 'Copy'); }, 2000);
		});

		block.appendChild(button);
	});

	function markScrollable() {
		document.querySelectorAll('.page__content pre').forEach(function (pre) {
			if (pre.scrollWidth > pre.clientWidth) {
				pre.setAttribute('tabindex', '0');
				pre.setAttribute('role', 'region');
				pre.setAttribute('aria-label', 'Code sample, scrolls sideways');
			} else {
				pre.removeAttribute('tabindex');
				pre.removeAttribute('role');
				pre.removeAttribute('aria-label');
			}
		});
	}

	var resizeTimer;
	window.addEventListener('resize', function () {
		clearTimeout(resizeTimer);
		resizeTimer = setTimeout(markScrollable, 200);
	});
	window.addEventListener('load', markScrollable);
	markScrollable();
})();
