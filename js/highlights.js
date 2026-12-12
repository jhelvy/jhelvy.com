// Prev / next buttons and dots for the Highlights carousel on the research
// page, built by make_highlights() in _common.R. The track is a plain
// horizontal scroller with scroll-snap (css/research.css); the buttons
// scroll it by one card and grey out at either end, the dot for the card in
// view is filled in, and clicking a dot scrolls to its card. Arrows and dots
// are hidden if nothing overflows.
(function () {
  document.querySelectorAll('.highlights').forEach(carousel => {
    const track = carousel.querySelector('.highlights-track');
    const prev = carousel.querySelector('[data-dir="prev"]');
    const next = carousel.querySelector('[data-dir="next"]');
    const dots = carousel.querySelectorAll('.highlights-dot');

    function step() {
      const card = track.querySelector('.highlight-card');
      return card.offsetWidth + parseFloat(getComputedStyle(track).columnGap);
    }

    function update() {
      const max = track.scrollWidth - track.clientWidth;
      prev.disabled = track.scrollLeft <= 1;
      next.disabled = track.scrollLeft >= max - 1;
      carousel.classList.toggle('no-scroll', max <= 1);
      const current = Math.round(track.scrollLeft / step());
      dots.forEach((dot, i) => {
        dot.classList.toggle('active', i === current);
        dot.setAttribute('aria-current', i === current ? 'true' : 'false');
      });
    }

    prev.addEventListener('click', () => track.scrollBy({ left: -step() }));
    next.addEventListener('click', () => track.scrollBy({ left: step() }));
    dots.forEach(dot => dot.addEventListener('click', () => {
      track.scrollTo({ left: Number(dot.dataset.index) * step() });
    }));
    track.addEventListener('scroll', update, { passive: true });
    window.addEventListener('resize', update);
    update();
  });
})();
