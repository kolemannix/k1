const tabs = [...document.querySelectorAll('.tabs a')];
const panels = tabs.map((t) => document.querySelector(t.hash));
const cards = [...document.querySelectorAll('.show')];
const names = [...document.querySelectorAll('.toc a')];
const prev = document.querySelector('.pn .prev');
const next = document.querySelector('.pn .next');
let at = 0;

const open = () => {
  const target = location.hash.length > 1 ? document.getElementById(decodeURIComponent(location.hash.slice(1))) : null;
  const tab = Math.max(0, panels.findIndex((p) => target && p.contains(target)));
  panels.forEach((p, i) => { p.hidden = i !== tab; });
  tabs.forEach((t, i) => t.toggleAttribute('aria-current', i === tab));
  if (cards.includes(target)) at = cards.indexOf(target);
  cards.forEach((c, i) => { c.hidden = i !== at; });
  names.forEach((n, i) => n.toggleAttribute('aria-current', i === at));
  for (const [link, i, arrow] of [[prev, at - 1, (t) => '← ' + t], [next, at + 1, (t) => t + ' →']]) {
    link.hidden = !cards[i];
    if (cards[i]) { link.href = '#' + cards[i].id; link.textContent = arrow(names[i].textContent); }
  }
  if (target) target.scrollIntoView();
};
window.addEventListener('hashchange', open);
open();

for (const fig of document.querySelectorAll('.show figure')) {
  const togs = [...fig.querySelectorAll('.tog')];
  if (!togs.length) continue;
  const pres = [...fig.querySelectorAll('pre')];
  togs.forEach((t, i) => t.addEventListener('click', () => {
    togs.forEach((u, j) => u.setAttribute('aria-pressed', String(j === i)));
    pres.forEach((p, j) => { p.hidden = j !== i; });
  }));
}
