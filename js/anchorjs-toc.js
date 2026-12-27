anchors.options.visible = 'always';
// Only headings inside an article, and not the minor ones marked .no-toc
anchors.add('.single-post h2, .single-post h3:not(.no-toc)');
anchors.elements.forEach(function (el) {
	var link = el.querySelector('.anchorjs-link');
	if (link) link.setAttribute('aria-label', 'Link to this section: ' + el.textContent.trim());
});
generateTableOfContents(anchors.elements);

// External code for generating a simple dynamic Table of Contents
function generateTableOfContents(els) {
	var anchoredElText,
  		anchoredElHref,
			ul = document.createElement('UL');

  var toc = document.querySelector('#table-of-contents .toc__inner');
	if (!toc) return;
	toc.appendChild(ul);

	for (var i = 0; i < els.length; i++) {
  	anchoredElText = els[i].textContent;
		anchoredElHref = els[i].querySelector('.anchorjs-link').getAttribute('href');
  	addNavItem(ul, anchoredElHref, anchoredElText, 'toc-li-'.concat(els[i].tagName));
  }

	collapseSubSteps(ul, els);
}

// Folds each H3 under its H2. The section being read opens by itself;
// a click on the arrow overrides that for that section.
function collapseSubSteps(ul, els) {
	var groups = [], groupOf = [], group = null, current = null;

	Array.prototype.forEach.call(ul.children, function (li, i) {
		if (els[i].tagName === 'H2') {
			group = { li: li, subs: [], button: null, choice: null };
			groups.push(group);
		} else if (group) {
			group.subs.push(li);
		}
		groupOf.push(group);
	});

	function render() {
		groups.forEach(function (g) {
			if (!g.button) return;
			var open = g.choice === null ? g === current : g.choice;
			g.button.setAttribute('aria-expanded', open);
			g.subs.forEach(function (li) { li.hidden = !open; });
		});
	}

	groups.forEach(function (g) {
		if (!g.subs.length) return;
		g.button = document.createElement('button');
		g.button.type = 'button';
		g.button.className = 'toc__toggle';
		g.button.setAttribute('aria-label', 'Sub-sections of ' + g.li.textContent);
		g.button.addEventListener('click', function () {
			g.choice = g.button.getAttribute('aria-expanded') !== 'true';
			render();
		});
		g.li.classList.add('toc-li--parent');
		g.li.appendChild(g.button);
	});

	function follow() {
		var found = null;
		for (var i = 0; i < els.length; i++) {
			if (els[i].getBoundingClientRect().top > 120) break;
			found = groupOf[i];
		}
		if (found !== current) {
			current = found;
			render();
		}
	}

	window.addEventListener('scroll', follow, { passive: true });
	render();
	follow();
}

function addNavItem(ul, href, text, listClass) {
  var listItem = document.createElement('LI'),
		  anchorItem = document.createElement('A'),
  	  textNode = document.createTextNode(text);
      listItem.className = listClass;
  
  anchorItem.href = href;
  ul.appendChild(listItem);
  listItem.appendChild(anchorItem);
  anchorItem.appendChild(textNode);
}