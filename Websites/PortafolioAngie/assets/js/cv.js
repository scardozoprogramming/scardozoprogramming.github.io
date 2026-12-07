'use strict';

const printButton = document.querySelector('#guardar-cv');
const portrait = document.querySelector('.cv-photo');
printButton.hidden = false;
printButton.addEventListener('click', async () => {
  if (portrait) await portrait.decode().catch(() => {});
  window.print();
});
