(() => {
  // Turn each header of the Vignettes menu into a submenu with its items
  const setupVignetteMenu = () => {
    const menu = document.querySelector('[aria-labelledby="dropdown-vignettes"]');
    if (!menu || menu.querySelector('.vignette-submenu')) return;

    // Keep the menu open while a submenu is clicked
    document.getElementById('dropdown-vignettes')
      ?.setAttribute('data-bs-auto-close', 'outside');

    let group;
    for (const item of Array.from(menu.children)) {
      const heading = item.querySelector('.dropdown-header');
      if (heading) {
        const details = document.createElement('details');
        details.className = 'vignette-submenu';
        details.name = 'vignettes'; // only one submenu open at a time
        const summary = document.createElement('summary');
        summary.className = 'dropdown-item';
        summary.textContent = heading.textContent;
        group = document.createElement('ul');
        group.className = 'dropdown-menu';
        details.append(summary, group);
        item.replaceChildren(details);
        // Open on hover with a mouse; touch and keyboard use click
        details.addEventListener('pointerenter', e => {
          if (e.pointerType === 'mouse') details.open = true;
        });
        details.addEventListener('pointerleave', e => {
          if (e.pointerType === 'mouse') details.open = false;
        });
      } else if (item.querySelector('.dropdown-divider')) {
        item.remove();
      } else if (group) {
        group.append(item);
      }
    }
  };

  const setup = () => {
    setupVignetteMenu();
  };
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', setup, { once: true });
  } else {
    setup();
  }
})();
