'use strict';

const triggers = [...document.querySelectorAll('.image-trigger')];
const viewer = document.querySelector('#image-viewer');
const heading = viewer.querySelector('#viewer-label');
const display = viewer.querySelector('img');
const fullImage = viewer.querySelector('[data-full-image]');
const position = viewer.querySelector('#viewer-position');
const close = viewer.querySelector('[data-close]');
const previous = viewer.querySelector('[data-prev]');
const next = viewer.querySelector('[data-next]');
let index = 0;
let opener;

function viewImage(target) {
  index = (target + triggers.length) % triggers.length;
  const trigger = triggers[index];
  heading.textContent = trigger.closest('figure').querySelector('.case-caption').textContent;
  display.alt = trigger.querySelector('img').alt;
  display.src = trigger.href;
  fullImage.href = trigger.href;
  position.textContent = `${index + 1} / ${triggers.length}`;
}

if (typeof viewer.showModal === 'function') {
  if (triggers.length < 2) viewer.querySelector('.viewer-controls').hidden = true;
  triggers.forEach((trigger, item) => {
    trigger.addEventListener('click', (event) => {
      if (event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
      event.preventDefault();
      opener = trigger;
      viewImage(item);
      viewer.showModal();
      close.focus();
    });
  });
  close.addEventListener('click', () => viewer.close());
  viewer.addEventListener('close', () => opener?.focus());
  previous.addEventListener('click', () => viewImage(index - 1));
  next.addEventListener('click', () => viewImage(index + 1));
  viewer.addEventListener('keydown', (event) => {
    if (triggers.length < 2) return;
    if (event.key === 'ArrowLeft' || event.key === 'ArrowRight') {
      event.preventDefault();
      viewImage(index + (event.key === 'ArrowRight' ? 1 : -1));
    }
  });
  let touchStart;
  display.addEventListener('touchstart', (event) => {
    touchStart = event.touches.length === 1 ? event.touches[0].clientX : undefined;
  }, { passive: true });
  display.addEventListener('touchend', (event) => {
    if (touchStart === undefined || triggers.length < 2) return;
    const travel = touchStart - event.changedTouches[0].clientX;
    if (Math.abs(travel) >= 55) viewImage(index + Math.sign(travel));
    touchStart = undefined;
  }, { passive: true });
  display.addEventListener('touchcancel', () => { touchStart = undefined; }, { passive: true });
  viewer.addEventListener('click', (event) => {
    if (event.target !== viewer) return;
    const { left, right, top, bottom } = viewer.getBoundingClientRect();
    if (event.clientX < left || event.clientX > right || event.clientY < top || event.clientY > bottom) viewer.close();
  });
}

const copy = document.querySelector('#copy-project');
const link = document.querySelector('#project-url');
const feedback = document.querySelector('#copy-feedback');
const canonical = new URL(link.value);
const isPublicPage = location.origin === canonical.origin && location.pathname === canonical.pathname;
document.querySelector('#share-linkedin').hidden = !isPublicPage;
document.querySelector('#share-local-note').hidden = isPublicPage;
copy.hidden = false;
copy.addEventListener('click', async () => {
  try {
    if (!navigator.clipboard?.writeText) throw new Error('Clipboard unavailable');
    await navigator.clipboard.writeText(link.value);
    feedback.textContent = copy.dataset.copied;
  } catch {
    link.focus();
    link.select();
    feedback.textContent = copy.dataset.copyFailed;
  }
});
