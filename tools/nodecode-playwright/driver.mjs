// SPDX-License-Identifier: MIT
//
// driver.mjs - one Playwright job for the nodecode-playwright cell.
//
// Reads one JSON job on stdin, runs it in a fresh headless browser with a
// fresh context (no cookies, no storage, no downloads, no service workers),
// prints one JSON line on stdout and exits. The cell writes the job; nothing
// here is reached by anything but the cell. Playwright itself is not shipped:
// it is found where the operator installed it (module_path, NODE_PATH, the
// working directory, or npm's global root).

import { createRequire } from 'node:module';
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';

function answer(object, code = 0) {
  process.stdout.write(JSON.stringify(object) + '\n');
  process.exitCode = code;
}

function failure(kind, message) {
  return { ok: false, kind, message: String(message || kind) };
}

// Playwright's messages carry a call log and ANSI colours; the first part is
// what a person needs.
function firstPart(error) {
  const text = String((error && error.message) || error || '');
  const cut = text.indexOf('Call log:');
  return (cut >= 0 ? text.slice(0, cut) : text)
    .replace(/\u001b\[[0-9;]*m/g, '')
    .split('\n').filter((line) => !/^\s+at /.test(line)).join('\n')
    .trim();
}

function readJob() {
  const text = fs.readFileSync(0, 'utf8');
  return JSON.parse(text);
}

function nearDirectories(job) {
  const dirs = [];
  if (job.module_path) dirs.push(job.module_path);
  for (const entry of (process.env.NODE_PATH || '').split(path.delimiter)) if (entry) dirs.push(entry);
  dirs.push(process.cwd());
  return dirs;
}

function npmGlobalRoot() {
  try {
    return execFileSync('npm', ['root', '-g'], { encoding: 'utf8', timeout: 10000, stdio: ['ignore', 'pipe', 'ignore'] }).trim() || null;
  } catch { return null; }
}

function loadFrom(dir) {
  const require = createRequire(path.join(path.resolve(dir), 'noop.js'));
  const names = ['playwright', 'playwright-core'];
  if (['playwright', 'playwright-core'].includes(path.basename(dir))) names.unshift(path.resolve(dir));
  for (const name of names) {
    let resolved;
    try { resolved = require.resolve(name); } catch { continue; }
    const module = require(resolved);
    let version = '';
    try { version = require(path.isAbsolute(name) ? path.join(name, 'package.json') : `${name}/package.json`).version || ''; }
    catch { /* the version is a courtesy */ }
    return { module, version };
  }
  return null;
}

function loadPlaywright(job) {
  const dirs = nearDirectories(job);
  for (const dir of dirs) {
    const found = loadFrom(dir);
    if (found) return { ...found, searched: dirs };
  }
  // npm is asked for its global root only when no nearer place has
  // Playwright, so a configured call spawns nothing but the browser.
  const root = npmGlobalRoot();
  if (root) {
    dirs.push(root);
    const found = loadFrom(root);
    if (found) return { ...found, searched: dirs };
  }
  return { module: null, searched: dirs };
}

// new URL throws on a malformed URL (http://[bad) or Location header; every
// parse here answers null instead.
function parsed(url, base) {
  try { return base === undefined ? new URL(url) : new URL(url, base); } catch { return null; }
}

// URL.hostname keeps an IPv6 address's brackets; allowed_hosts and the cell
// write it either way.
function bare(host) {
  const value = String(host).trim().toLowerCase();
  return value.startsWith('[') && value.endsWith(']') ? value.slice(1, -1) : value;
}

function webUrl(url) {
  const value = parsed(url);
  return value && (value.protocol === 'http:' || value.protocol === 'https:') ? value : null;
}

function hostName(url) {
  const value = parsed(url);
  return value ? bare(value.hostname) : String(url);
}

// True when URL is http(s) and its host is one allowed_hosts lets in (any,
// when the list is empty). A *.domain covers the names under it, not itself.
function hostAllowed(url, allowed) {
  const value = webUrl(url);
  if (!value) return false;
  if (!allowed || allowed.length === 0) return true;
  const host = bare(value.hostname);
  return allowed.some((entry) => {
    const rule = bare(entry);
    if (rule.startsWith('*.')) return host.endsWith(rule.slice(1)) && host.length > rule.length - 1;
    return host === rule;
  });
}

function clip(text, limit) {
  const value = String(text ?? '');
  return value.length > limit ? { text: value.slice(0, limit), clipped: value.length } : { text: value };
}

async function act(page, job, response, consoleErrors) {
  const limit = job.max_chars;
  switch (job.action) {
    case 'open': {
      return { title: await page.title(), console_errors: consoleErrors.slice(0, 20) };
    }
    case 'snapshot': {
      const locator = page.locator(job.selector || 'body').first();
      if (typeof locator.ariaSnapshot === 'function') {
        return { title: await page.title(), format: 'aria', ...clip(await locator.ariaSnapshot(), limit) };
      }
      return { title: await page.title(), format: 'text', ...clip(await locator.innerText(), limit) };
    }
    case 'extract': {
      const options = { attribute: job.attribute || null, links: !!job.links, max: job.max_matches };
      const found = await page.$$eval(job.selector || 'body', (elements, o) => {
        const pick = elements.slice(0, o.max);
        if (o.links) {
          const out = [];
          for (const element of pick) {
            const anchors = element.matches('a[href]') ? [element] : Array.from(element.querySelectorAll('a[href]'));
            for (const a of anchors) out.push({ text: (a.innerText || a.textContent || '').trim().replace(/\s+/g, ' '), href: a.href });
          }
          return { total: elements.length, items: out };
        }
        if (o.attribute) return { total: elements.length, items: pick.map((e) => e.getAttribute(o.attribute)) };
        return { total: elements.length, items: pick.map((e) => (e.innerText ?? e.textContent ?? '').trim()) };
      }, options);
      const items = [];
      let used = 0;
      for (const item of found.items) {
        const size = JSON.stringify(item).length;
        if (used + size > limit) break;
        used += size;
        items.push(item);
      }
      return { title: await page.title(), total: found.total, items, dropped: found.items.length - items.length };
    }
    case 'screenshot': {
      const options = { path: job.path, type: job.path.match(/\.jpe?g$/i) ? 'jpeg' : 'png' };
      if (job.selector) await page.locator(job.selector).first().screenshot(options);
      else await page.screenshot({ ...options, fullPage: !!job.full_page });
      return { title: await page.title(), path: job.path, bytes: fs.statSync(job.path).size };
    }
    case 'pdf': {
      await page.pdf({ path: job.path, format: job.format || 'A4', landscape: !!job.landscape, printBackground: true });
      return { title: await page.title(), path: job.path, bytes: fs.statSync(job.path).size };
    }
    case 'eval': {
      // A function given as text is called, the way the model means it.
      const source = job.script.trim();
      const callable = /^(async\s+)?(function\b|\([^)]*\)\s*=>|[A-Za-z_$][\w$]*\s*=>)/.test(source);
      const value = await page.evaluate(callable ? `(${source})()` : source);
      const text = value === undefined ? 'undefined' : JSON.stringify(value, null, 2);
      return { title: await page.title(), ...clip(text ?? String(value), limit) };
    }
    default:
      throw Object.assign(new Error(`unknown action ${job.action}`), { kind: 'refused' });
  }
}

async function main() {
  let job;
  try { job = readJob(); } catch (error) { return answer(failure('job', `the job is not JSON: ${firstPart(error)}`), 2); }
  if (job.action !== 'check') {
    if (!/^https?:\/\//i.test(job.url || '') || !webUrl(job.url)) return answer(failure('refused', 'only http:// and https:// URLs a browser can read are opened'), 2);
    if (!hostAllowed(job.url, job.allowed_hosts)) return answer(failure('refused', `${hostName(job.url)} is not in the playwright section's allowed_hosts`), 2);
  }

  const found = loadPlaywright(job);
  if (!found.module) return answer({ ...failure('missing-module', 'Playwright is not installed where this cell looks'), searched: found.searched }, 2);
  const type = found.module[job.browser];
  if (!type || typeof type.launch !== 'function') return answer(failure('refused', `this Playwright has no ${job.browser} browser`), 2);
  if (job.action === 'check') {
    let executable = '';
    try { executable = type.executablePath(); } catch { /* reported as missing */ }
    return answer({ ok: true, action: 'check', node: process.version, playwright: found.version, browser: job.browser,
                    browser_ready: !!executable && fs.existsSync(executable) });
  }

  const timeout = job.timeout_ms;
  let browser;
  const watchdog = setTimeout(async () => {
    answer(failure('timeout', `the job ran past ${Math.round(timeout / 1000)} seconds and was stopped`), 3);
    try { if (browser) await browser.close(); } catch { /* exiting anyway */ }
    process.exit(3);
  }, timeout + 15000);
  watchdog.unref();

  try {
    try {
      browser = await type.launch({ headless: true, timeout });
    } catch (error) {
      const message = firstPart(error);
      if (/Executable doesn't exist|playwright install/i.test(message)) {
        return answer({ ...failure('missing-browser', `Playwright ${found.version} has no ${job.browser} downloaded`), browser: job.browser }, 2);
      }
      return answer(failure('launch', message), 2);
    }
    const context = await browser.newContext({
      viewport: { width: job.width, height: job.height },
      acceptDownloads: false,
      serviceWorkers: 'block',
    });
    const page = await context.newPage();
    page.setDefaultTimeout(timeout);
    page.setDefaultNavigationTimeout(timeout);
    const consoleErrors = [];
    page.on('console', (message) => { if (message.type() === 'error') consoleErrors.push(message.text().slice(0, 300)); });
    page.on('pageerror', (error) => consoleErrors.push(firstPart(error).slice(0, 300)));
    let blocked = null;
    const limited = job.allowed_hosts && job.allowed_hosts.length > 0;
    const outside = (url) => {
      const value = parsed(url);
      if (value && !webUrl(url)) return `the page went to a ${value.protocol} URL, and only http:// and https:// are opened`;
      return `the page went to ${hostName(url)}, which is not in the playwright section's allowed_hosts`;
    };
    if (limited) {
      // Every navigation, the main frame's and each iframe's, stays on the
      // allowed hosts, redirects and script navigations included. A route
      // sees only the first URL of a redirect chain, so a navigation is
      // fetched without following redirects and each hop's Location is
      // checked before the browser follows it. An iframe that would leave is
      // aborted and the page goes on without it; the main frame leaving
      // fails the call.
      await context.route('**/*', async (route) => {
        const request = route.request();
        if (!request.isNavigationRequest()) return route.continue();
        const main = request.frame() === page.mainFrame();
        const refuse = (why) => {
          if (main && !blocked) blocked = why;
          return route.abort('blockedbyclient');
        };
        if (!hostAllowed(request.url(), job.allowed_hosts)) return refuse(outside(request.url()));
        let response;
        try { response = await route.fetch({ maxRedirects: 0 }); }
        catch { return route.abort('failed'); }
        const location = response.headers()['location'];
        if (response.status() >= 300 && response.status() < 400 && location) {
          const next = parsed(location, request.url());
          if (!next) return refuse('the page was redirected to a Location that is not a URL');
          if (!hostAllowed(next.href, job.allowed_hosts)) return refuse(outside(next.href));
        }
        return route.fulfill({ response });
      });
    }
    // Whether the page has left the allowed hosts: asked after it opens,
    // after waiting, and after acting, so a late navigation cannot pass.
    const escaped = () => blocked || (limited && !hostAllowed(page.url(), job.allowed_hosts) ? outside(page.url()) : null);
    const started = Date.now();
    let response;
    try {
      response = await page.goto(job.url, { waitUntil: job.wait_until || 'load' });
    } catch (error) {
      if (escaped()) return answer(failure('refused', escaped()), 2);
      return answer(failure('navigation', firstPart(error)), 2);
    }
    if (escaped()) return answer(failure('refused', escaped()), 2);
    if (job.wait_for) {
      try { await page.waitForSelector(job.wait_for, { state: 'visible' }); }
      catch (error) {
        if (escaped()) return answer(failure('refused', escaped()), 2);
        return answer(failure('wait', `${job.wait_for} did not show: ${firstPart(error)}`), 2);
      }
      if (escaped()) return answer(failure('refused', escaped()), 2);
    }
    const result = await act(page, job, response, consoleErrors);
    if (escaped()) {
      if (result.path) fs.rmSync(result.path, { force: true });
      return answer(failure('refused', escaped()), 2);
    }
    answer({
      ok: true,
      action: job.action,
      url: page.url(),
      status: response ? response.status() : null,
      ms: Date.now() - started,
      playwright: found.version,
      ...result,
    });
  } catch (error) {
    answer(failure(error.kind || 'error', firstPart(error)), 2);
  } finally {
    clearTimeout(watchdog);
    if (browser) await browser.close().catch(() => {});
  }
}

await main();
