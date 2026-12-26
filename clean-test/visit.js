// node visit.js first|again <screenshot dir>
const { chromium } = require('playwright');
const [phase, dir] = process.argv.slice(2);
const url = process.env.APP_URL || 'http://localhost:8080';

async function main() {
  const browser = await chromium.launch();
  const context = await browser.newContext({
    locale: 'pt-BR', deviceScaleFactor: 2, viewport: { width: 420, height: 720 },
  });
  const page = await context.newPage();
  const problems = [];
  page.on('pageerror', e => problems.push('pageerror ' + e.message));
  page.on('console', m => {
    if (m.type() === 'error') problems.push('console ' + m.text() + ' ' + m.location().url);
  });
  const shot = name => page.screenshot({ path: dir + '/' + phase + '-' + name + '.png' });
  await page.goto(url + '/');
  await page.waitForSelector('h1');
  await shot('1-home');
  await page.click(phase === 'first' ? 'a[href*=register]' : 'a[href*=login]');
  await page.waitForSelector('input[type=password]');
  await page.fill('input[type=email]', 'ana@example.com');
  for (const field of await page.$$('input[type=password]')) await field.fill('correct-horse-9');
  await shot('2-auth');
  await page.click('button[type=submit]');
  await page.waitForURL(u => !u.pathname.includes('auth'));
  await page.goto(url + '/list');
  await page.waitForSelector('form input');
  if (phase === 'first') {
    for (const name of ['Café', 'Pão', 'Leite']) {
      await page.fill('form input', name);
      await page.press('form input', 'Enter');
      await page.waitForSelector('li:has-text("' + name + '")');
      await page.waitForFunction(() => document.querySelector('form input').value === '');
    }
    await page.click('li:has-text("Pão") input[type=checkbox]');
    await page.waitForSelector('li:has-text("Pão") .line-through');
    await page.click('li:has-text("Leite") button');
    await page.waitForFunction(() => document.querySelectorAll('li').length === 2);
    await page.waitForTimeout(1500);
  }
  await page.waitForSelector('li:has-text("Café")');
  const rows = await page.$$eval('li', items => items.map(item =>
    item.textContent + (item.querySelector('input').checked ? ' [bought]' : '')));
  await shot('3-list');
  console.log(phase, JSON.stringify(rows), 'problems:', JSON.stringify(problems));
  if (rows.length !== 2 || !rows.some(row => row.includes('Pão') && row.includes('[bought]')))
    process.exitCode = 1;
  await browser.close();
}
main().catch(e => { console.error(e); process.exit(1); });
