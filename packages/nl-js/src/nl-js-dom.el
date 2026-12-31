;;; nl-js-dom.el --- the small part of a browser that canvas programs use -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `nl-js-dom-install' gives a realm `window', `document', elements, events
;; with capture and bubbling, `Image', `localStorage', `navigator' and
;; `location'.  Nothing is drawn or loaded here: canvas contexts and images
;; come from functions of the host.  The classes are written in JavaScript and
;; run in the realm; Lisp only passes host results in and events out.

;;; Code:

(require 'nl-js)

(defvar nl-js-dom--apis (make-hash-table :test 'eq :weakness 'key)
  "Realm to the entry points its DOM returned to the host.")

(defconst nl-js-dom--source "
(function (host, opts) {
  'use strict';
  const MAX = 10000;
  const stores = new WeakMap();
  const storeOf = (t) => {
    let s = stores.get(t);
    if (!s) { s = new Map(); stores.set(t, s); }
    return s;
  };
  class Event {
    constructor(type, init) {
      const i = init || {};
      if (type === undefined) throw new TypeError('Event needs a type');
      this.type = String(type);
      this.bubbles = !!i.bubbles;
      this.cancelable = !!i.cancelable;
      this.composed = !!i.composed;
      this.defaultPrevented = false;
      this.target = null;
      this.currentTarget = null;
      this.srcElement = null;
      this.eventPhase = 0;
      this.isTrusted = false;
      this.timeStamp = performance.now();
      this._stop = 0;
      this._passive = false;
      this._busy = false;
    }
    preventDefault() { if (this.cancelable && !this._passive) this.defaultPrevented = true; }
    stopPropagation() { if (this._stop < 1) this._stop = 1; }
    stopImmediatePropagation() { this._stop = 2; }
    get returnValue() { return !this.defaultPrevented; }
    set returnValue(v) { if (!v) this.preventDefault(); }
    composedPath() { return this._path ? this._path.slice() : []; }
  }
  Event.NONE = 0; Event.CAPTURING_PHASE = 1; Event.AT_TARGET = 2; Event.BUBBLING_PHASE = 3;
  class CustomEvent extends Event {
    constructor(type, init) { super(type, init); this.detail = init && init.detail !== undefined ? init.detail : null; }
  }
  const fields = (ev, init, defaults) => {
    const i = init || {};
    for (const k in defaults) ev[k] = i[k] === undefined ? defaults[k] : i[k];
  };
  const modifiers = { ctrlKey: false, shiftKey: false, altKey: false, metaKey: false };
  class UIEvent extends Event {
    constructor(type, init) { super(type, init); fields(this, init, { view: null, detail: 0 }); }
    getModifierState(k) {
      return !!({ Control: this.ctrlKey, Shift: this.shiftKey, Alt: this.altKey, Meta: this.metaKey })[k];
    }
  }
  const keyCodes = { Backspace: 8, Tab: 9, Enter: 13, Shift: 16, Control: 17, Alt: 18, Pause: 19,
    CapsLock: 20, Escape: 27, ' ': 32, PageUp: 33, PageDown: 34, End: 35, Home: 36, ArrowLeft: 37,
    ArrowUp: 38, ArrowRight: 39, ArrowDown: 40, Insert: 45, Delete: 46, Meta: 91 };
  class KeyboardEvent extends UIEvent {
    constructor(type, init) {
      super(type, init);
      fields(this, init, { key: '', code: '', repeat: false, location: 0, isComposing: false });
      fields(this, init, modifiers);
      let n = 0;
      const k = this.key;
      if (keyCodes[k] !== undefined) n = keyCodes[k];
      else if (k.length === 1) n = k.toUpperCase().charCodeAt(0);
      else if (k.length > 1 && k[0] === 'F') n = 111 + Number(k.slice(1)) || 0;
      this.keyCode = init && init.keyCode !== undefined ? init.keyCode : n;
      this.which = this.keyCode;
      this.charCode = type === 'keypress' && k.length === 1 ? k.charCodeAt(0) : 0;
    }
  }
  class MouseEvent extends UIEvent {
    constructor(type, init) {
      super(type, init);
      fields(this, init, { clientX: 0, clientY: 0, screenX: 0, screenY: 0, movementX: 0,
        movementY: 0, button: 0, buttons: 0, relatedTarget: null });
      fields(this, init, modifiers);
      this.x = this.clientX;
      this.y = this.clientY;
      this.pageX = this.clientX;
      this.pageY = this.clientY;
      this.which = this.button + 1;
      this._ox = init && init.offsetX;
      this._oy = init && init.offsetY;
    }
    get offsetX() {
      if (this._ox !== undefined) return this._ox;
      const t = this.target;
      return this.clientX - (t && t.getBoundingClientRect ? t.getBoundingClientRect().left : 0);
    }
    get offsetY() {
      if (this._oy !== undefined) return this._oy;
      const t = this.target;
      return this.clientY - (t && t.getBoundingClientRect ? t.getBoundingClientRect().top : 0);
    }
  }
  class PointerEvent extends MouseEvent {
    constructor(type, init) {
      super(type, init);
      fields(this, init, { pointerId: 1, pointerType: 'mouse', pressure: 0, width: 1, height: 1,
        tiltX: 0, tiltY: 0, isPrimary: true });
    }
  }
  class WheelEvent extends MouseEvent {
    constructor(type, init) {
      super(type, init);
      fields(this, init, { deltaX: 0, deltaY: 0, deltaZ: 0, deltaMode: 0 });
    }
  }
  WheelEvent.DOM_DELTA_PIXEL = 0; WheelEvent.DOM_DELTA_LINE = 1; WheelEvent.DOM_DELTA_PAGE = 2;

  const captureOf = (o) => typeof o === 'boolean' ? o : !!(o && o.capture);
  function addListener(target, type, fn, options) {
    if (fn === null || fn === undefined) return;
    const s = storeOf(target);
    const key = String(type);
    let list = s.get(key);
    if (!list) { list = []; s.set(key, list); }
    const capture = captureOf(options);
    if (list.some((l) => l.fn === fn && l.capture === capture)) return;
    if (list.length >= MAX) throw new RangeError('too many event listeners');
    list.push({ fn, capture, once: !!(options && options.once), passive: !!(options && options.passive), gone: false });
  }
  function removeListener(target, type, fn, options) {
    const list = storeOf(target).get(String(type));
    if (!list) return;
    const capture = captureOf(options);
    const at = list.findIndex((l) => l.fn === fn && l.capture === capture);
    if (at >= 0) { list[at].gone = true; list.splice(at, 1); }
  }
  function invoke(node, ev, phase) {
    const list = storeOf(node).get(ev.type);
    ev.currentTarget = node;
    const run = (fn, self) => {
      try {
        if (typeof fn === 'function') return fn.call(self, ev);
        if (fn && typeof fn.handleEvent === 'function') fn.handleEvent(ev);
      } catch (e) {
        console.error('Uncaught ' + (e && e.name ? e.name + ': ' + e.message : String(e)));
      }
    };
    if (phase !== 1) {
      const handler = node['on' + ev.type];
      if (typeof handler === 'function' && run(handler, node) === false) ev.preventDefault();
    }
    if (!list) return;
    for (const l of list.slice()) {
      if (ev._stop > 1) break;
      if (l.gone || (phase === 1 && !l.capture) || (phase === 3 && l.capture)) continue;
      if (l.once) removeListener(node, ev.type, l.fn, l.capture);
      ev._passive = l.passive;
      run(l.fn, node);
      ev._passive = false;
    }
  }
  function dispatch(target, ev) {
    if (!(ev instanceof Event)) throw new TypeError('dispatchEvent needs an Event');
    if (ev._busy) throw new Error('InvalidStateError: the event is being dispatched');
    const path = [];
    for (let n = target; n && path.length < MAX; n = n === window ? null : n === document ? window : n.parentNode)
      path.push(n);
    ev._busy = true;
    ev._stop = 0;
    ev._path = path;
    ev.target = ev.srcElement = target;
    for (let i = path.length - 1; i > 0 && !ev._stop; i--) { ev.eventPhase = 1; invoke(path[i], ev, 1); }
    if (!ev._stop) { ev.eventPhase = 2; invoke(target, ev, 1); }
    if (ev._stop < 2) { ev.eventPhase = 2; invoke(target, ev, 3); }
    if (ev.bubbles)
      for (let i = 1; i < path.length && !ev._stop; i++) { ev.eventPhase = 3; invoke(path[i], ev, 3); }
    ev.eventPhase = 0;
    ev.currentTarget = null;
    ev._busy = false;
    ev._path = null;
    return !ev.defaultPrevented;
  }
  class EventTarget {
    addEventListener(type, fn, options) { addListener(this, type, fn, options); }
    removeEventListener(type, fn, options) { removeListener(this, type, fn, options); }
    dispatchEvent(ev) { return dispatch(this, ev); }
  }

  const isNameChar = (c) => (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
    c === '-' || c === '_';
  const isName = (s) => {
    if (s === '') return false;
    for (const c of s) if (!isNameChar(c)) return false;
    return true;
  };
  // Split a compound selector into [tag, '#id', '.class', '[attr=value]'...].
  const compound = (s) => {
    const parts = [];
    let at = 0;
    while (at < s.length) {
      let end = at + 1;
      if (s[at] === '[') {
        end = s.indexOf(']', at) + 1;
        if (end === 0) throw new SyntaxError('unsupported selector: ' + s);
      } else {
        while (end < s.length && s[end] !== '#' && s[end] !== '.' && s[end] !== '[') end++;
      }
      parts.push(s.slice(at, end));
      at = end;
    }
    if (!parts.length) throw new SyntaxError('empty selector');
    return parts;
  };
  const unquote = (v) => (v.length > 1 && (v[0] === '\"' || v[0] === \"'\") && v[v.length - 1] === v[0])
    ? v.slice(1, -1) : v;
  const matchSimple = (el, s) => {
    for (const part of compound(s)) {
      if (part[0] === '[') {
        const body = part.slice(1, -1);
        const eq = body.indexOf('=');
        const name = eq < 0 ? body : body.slice(0, eq);
        if (!isName(name)) throw new SyntaxError('unsupported selector: ' + s);
        if (!el.hasAttribute(name)) return false;
        if (eq >= 0 && el.getAttribute(name) !== unquote(body.slice(eq + 1))) return false;
      } else if (part !== '*') {
        const mark = part[0] === '#' || part[0] === '.' ? part[0] : '';
        const name = part.slice(mark.length);
        if (!isName(name)) throw new SyntaxError('unsupported selector: ' + s);
        if (mark === '#') { if (el.id !== name) return false; }
        else if (mark === '.') { if (!el.classList.contains(name)) return false; }
        else if (el.tagName !== name.toUpperCase()) return false;
      }
    }
    return true;
  };
  const words = (text) => String(text).split('\\n').join(' ').split('\\t').join(' ').split(' ')
    .filter((x) => x !== '');
  const parseSelector = (text) => {
    const s = String(text);
    if (s.length > 1000) throw new SyntaxError('selector too long');
    return s.split(',').map((one) => {
      const chain = [];
      let child = false;
      for (const w of words(one.split('>').join(' > '))) {
        if (w === '>') child = true;
        else { chain.push(child ? '>' + w : w); child = false; }
      }
      if (!chain.length || child) throw new SyntaxError('unsupported selector: ' + s);
      return chain;
    });
  };
  const matches = (el, chains) => chains.some((chain) => {
    let node = el;
    for (let i = chain.length - 1; i >= 0; i--) {
      const child = chain[i][0] === '>';
      const simple = child ? chain[i].slice(1) : chain[i];
      if (i === chain.length - 1) { if (!matchSimple(node, simple)) return false; }
      else {
        const direct = chain[i + 1][0] === '>';
        node = node.parentNode;
        while (node && node.tagName && !matchSimple(node, simple)) {
          if (direct) return false;
          node = node.parentNode;
        }
        if (!node || !node.tagName) return false;
      }
    }
    return true;
  });
  const walk = (root, f) => {
    const stack = root.childNodes.slice().reverse();
    let seen = 0;
    while (stack.length && seen++ < 100000) {
      const n = stack.pop();
      if (n.tagName) {
        if (f(n)) return n;
        for (let i = n.childNodes.length - 1; i >= 0; i--) stack.push(n.childNodes[i]);
      }
    }
    return null;
  };
  const collect = (root, f) => { const out = []; walk(root, (n) => { if (f(n)) out.push(n); return false; }); return out; };

  class Node extends EventTarget {
    constructor() { super(); this.childNodes = []; this.parentNode = null; this.ownerDocument = null; }
    get parentElement() { return this.parentNode && this.parentNode.tagName ? this.parentNode : null; }
    get children() { return this.childNodes.filter((c) => c.tagName); }
    get firstChild() { return this.childNodes[0] || null; }
    get lastChild() { return this.childNodes[this.childNodes.length - 1] || null; }
    get firstElementChild() { return this.children[0] || null; }
    get isConnected() { return document.documentElement.contains(this); }
    contains(n) { for (let i = 0; n && i < MAX; i++, n = n.parentNode) if (n === this) return true; return false; }
    insertBefore(child, before) {
      if (!(child instanceof Node)) throw new TypeError('not a node');
      if (child.contains(this)) throw new Error('HierarchyRequestError');
      if (child.parentNode) child.parentNode.removeChild(child);
      const at = before === null || before === undefined ? this.childNodes.length : this.childNodes.indexOf(before);
      if (at < 0) throw new Error('NotFoundError');
      if (this.childNodes.length >= MAX) throw new RangeError('too many children');
      this.childNodes.splice(at, 0, child);
      child.parentNode = this;
      return child;
    }
    appendChild(child) { return this.insertBefore(child, null); }
    removeChild(child) {
      const at = this.childNodes.indexOf(child);
      if (at < 0) throw new Error('NotFoundError');
      this.childNodes.splice(at, 1);
      child.parentNode = null;
      return child;
    }
    replaceChildren(...nodes) {
      while (this.childNodes.length) this.removeChild(this.childNodes[0]);
      this.append(...nodes);
    }
    append(...nodes) { for (const n of nodes) this.appendChild(n instanceof Node ? n : new Text(n)); }
    prepend(...nodes) {
      const first = this.firstChild;
      for (const n of nodes) this.insertBefore(n instanceof Node ? n : new Text(n), first);
    }
    remove() { if (this.parentNode) this.parentNode.removeChild(this); }
    get textContent() { return this.childNodes.map((c) => c.textContent).join(''); }
    set textContent(v) {
      this.replaceChildren();
      if (v !== null && v !== undefined && v !== '') this.appendChild(new Text(v));
    }
    querySelector(s) { const c = parseSelector(s); return walk(this, (n) => matches(n, c)); }
    querySelectorAll(s) { const c = parseSelector(s); return collect(this, (n) => matches(n, c)); }
    getElementsByTagName(t) {
      const want = String(t).toUpperCase();
      return collect(this, (n) => want === '*' || n.tagName === want);
    }
    getElementsByClassName(c) {
      const want = words(c);
      return collect(this, (n) => want.every((x) => n.classList.contains(x)));
    }
  }
  class Text extends Node {
    constructor(data) { super(); this.data = String(data); }
    get textContent() { return this.data; }
    set textContent(v) { this.data = String(v); }
  }
  class ClassList {
    constructor(el) { this.el = el; }
    get list() { return words(this.el.className); }
    get length() { return this.list.length; }
    contains(c) { return this.list.includes(String(c)); }
    add(...cs) { const l = this.list; for (const c of cs) if (!l.includes(c)) l.push(c); this.el.className = l.join(' '); }
    remove(...cs) { this.el.className = this.list.filter((x) => !cs.includes(x)).join(' '); }
    toggle(c, force) {
      const on = force === undefined ? !this.contains(c) : !!force;
      if (on) this.add(c); else this.remove(c);
      return on;
    }
  }
  const attributeProps = { id: 'id', class: 'className', width: 'width', height: 'height', value: 'value', src: 'src' };
  class Style {
    setProperty(k, v) { this[k] = String(v); }
    getPropertyValue(k) { return this[k] === undefined ? '' : this[k]; }
    removeProperty(k) { delete this[k]; }
  }
  class Element extends Node {
    constructor(tag) {
      super();
      this.tagName = this.nodeName = String(tag).toUpperCase();
      this.id = '';
      this.className = '';
      this.style = new Style();
      this.dataset = {};
      this.classList = new ClassList(this);
      this._attrs = new Map();
      this._html = '';
      this.disabled = false;
      this.title = '';
    }
    setAttribute(name, value) {
      const n = String(name).toLowerCase();
      const v = String(value);
      this._attrs.set(n, v);
      if (attributeProps[n]) this[attributeProps[n]] = n === 'width' || n === 'height' ? Number(v) : v;
      else if (n.startsWith('data-')) {
        const [head, ...rest] = n.slice(5).split('-');
        this.dataset[head + rest.map((w) => w.slice(0, 1).toUpperCase() + w.slice(1)).join('')] = v;
      }
    }
    getAttribute(name) {
      const n = String(name).toLowerCase();
      if (n === 'id') return this.id || (this._attrs.has(n) ? '' : null);
      if (n === 'class') return this.className || (this._attrs.has(n) ? '' : null);
      return this._attrs.has(n) ? this._attrs.get(n) : null;
    }
    hasAttribute(name) { return this.getAttribute(name) !== null; }
    removeAttribute(name) {
      const n = String(name).toLowerCase();
      this._attrs.delete(n);
      if (n === 'id') this.id = '';
      if (n === 'class') this.className = '';
    }
    get innerHTML() { return this._html || this.childNodes.map((c) => c.textContent).join(''); }
    set innerHTML(v) { this.replaceChildren(); this._html = String(v); }
    get innerText() { return this.textContent; }
    set innerText(v) { this.textContent = v; }
    get clientWidth() { return this.width || parseInt(this.style.width, 10) || 0; }
    get clientHeight() { return this.height || parseInt(this.style.height, 10) || 0; }
    get offsetWidth() { return this.clientWidth; }
    get offsetHeight() { return this.clientHeight; }
    get offsetLeft() { return this._left || 0; }
    get offsetTop() { return this._top || 0; }
    getBoundingClientRect() {
      const x = this.offsetLeft, y = this.offsetTop;
      const w = parseFloat(this.style.width) || this.clientWidth;
      const h = parseFloat(this.style.height) || this.clientHeight;
      return { x, y, left: x, top: y, width: w, height: h, right: x + w, bottom: y + h };
    }
    matches(s) { return matches(this, parseSelector(s)); }
    closest(s) {
      const c = parseSelector(s);
      for (let n = this; n && n.tagName; n = n.parentNode) if (matches(n, c)) return n;
      return null;
    }
    focus() { document.activeElement = this; }
    blur() { document.activeElement = document.body; }
    click() { dispatch(this, new MouseEvent('click', { bubbles: true, cancelable: true })); }
    requestPointerLock() {}
    requestFullscreen() { return Promise.resolve(); }
    setPointerCapture() {}
    releasePointerCapture() {}
    scrollIntoView() {}
  }
  class HTMLElement extends Element {}
  const size = (v, fallback) => {
    const n = Math.floor(Number(v));
    return n >= 0 && n <= 2147483647 ? n : fallback;
  };
  class HTMLCanvasElement extends HTMLElement {
    constructor() { super('canvas'); this._w = 300; this._h = 150; this._contexts = {}; this._kind = null; }
    get width() { return this._w; }
    set width(v) { this._w = size(v, 300); }
    get height() { return this._h; }
    set height(v) { this._h = size(v, 150); }
    getContext(type, attributes) {
      const t = String(type);
      const kind = t === 'experimental-webgl' ? 'webgl' : t;
      if (kind !== '2d' && kind !== 'webgl' && kind !== 'webgl2' && kind !== 'bitmaprenderer') return null;
      if (this._kind !== null) return this._kind === kind ? this._contexts[kind] : null;
      const context = host.getContext(this, kind, attributes);
      if (context === null || context === undefined) return null;
      this._kind = kind;
      this._contexts[kind] = context;
      return context;
    }
    toDataURL() { return 'data:,'; }
  }
  class HTMLImageElement extends HTMLElement {
    constructor(width, height) {
      super('img');
      this._src = '';
      this._w = width;
      this._h = height;
      this.naturalWidth = 0;
      this.naturalHeight = 0;
      this.complete = true;
      this.crossOrigin = null;
      this._load = 0;
    }
    get width() { return this._w === undefined ? this.naturalWidth : this._w; }
    set width(v) { this._w = size(v, 0); }
    get height() { return this._h === undefined ? this.naturalHeight : this._h; }
    set height(v) { this._h = size(v, 0); }
    get src() { return this._src; }
    set src(v) {
      this._src = String(v);
      this._attrs.set('src', this._src);
      this.complete = false;
      const load = ++this._load;
      setTimeout(() => {
        if (load !== this._load) return;
        const r = host.loadImage(this, this._src);
        if (r !== 'pending') settle(this, r);
      }, 0);
    }
    decode() {
      return new Promise((resolve, reject) => {
        if (this.complete) { this.naturalWidth ? resolve() : reject(new Error('EncodingError')); return; }
        this.addEventListener('load', () => resolve(), { once: true });
        this.addEventListener('error', () => reject(new Error('EncodingError')), { once: true });
      });
    }
  }
  function settle(image, r) {
    image.complete = true;
    image.naturalWidth = r ? r[0] : 0;
    image.naturalHeight = r ? r[1] : 0;
    dispatch(image, new Event(r ? 'load' : 'error'));
  }
  function Image(width, height) { return new HTMLImageElement(width, height); }
  Image.prototype = HTMLImageElement.prototype;
  class HTMLInputElement extends HTMLElement {
    constructor(tag) { super(tag); this.value = ''; this.checked = false; this.type = 'text'; }
  }
  class Audio extends HTMLElement {
    constructor(src) { super('audio'); this.src = src === undefined ? '' : String(src); this.volume = 1;
      this.currentTime = 0; this.loop = false; this.paused = true; this.muted = false; }
    play() { this.paused = false; return Promise.resolve(); }
    pause() { this.paused = true; }
    load() {}
    cloneNode() { return new Audio(this.src); }
  }

  const create = (tag) => {
    const t = String(tag).toLowerCase();
    if (!isName(t)) throw new Error('InvalidCharacterError');
    let e;
    if (t === 'canvas') e = new HTMLCanvasElement();
    else if (t === 'img') e = new HTMLImageElement();
    else if (t === 'audio') e = new Audio();
    else if (t === 'input' || t === 'select' || t === 'textarea') e = new HTMLInputElement(t);
    else e = new HTMLElement(t);
    e.ownerDocument = document;
    return e;
  };
  class Document extends Node {
    constructor() { super(); this.nodeName = '#document'; this.readyState = 'loading'; this.title = '';
      this.hidden = false; this.visibilityState = 'visible'; this.cookie = ''; }
    createElement(tag) { return create(tag); }
    createElementNS(ns, tag) { return create(tag); }
    createTextNode(data) { return new Text(data); }
    getElementById(id) { const want = String(id); return walk(this, (n) => n.id === want); }
    hasFocus() { return true; }
    exitPointerLock() {}
  }
  const document = new Document();
  document.documentElement = create('html');
  document.head = create('head');
  document.body = create('body');
  document.appendChild(document.documentElement);
  document.documentElement.append(document.head, document.body);
  document.activeElement = document.body;

  class Storage {
    constructor() { this._map = new Map(); this._size = 0; }
    get length() { return this._map.size; }
    key(i) { const k = Array.from(this._map.keys()); return i >= 0 && i < k.length ? k[i] : null; }
    getItem(k) { const v = this._map.get(String(k)); return v === undefined ? null : v; }
    setItem(k, v) {
      const key = String(k), value = String(v), old = this._map.get(key);
      const size = this._size + value.length - (old === undefined ? -key.length : old.length);
      if (size > 5242880) { const e = new Error('the quota has been exceeded'); e.name = 'QuotaExceededError'; throw e; }
      this._size = size;
      this._map.set(key, value);
    }
    removeItem(k) {
      const key = String(k), old = this._map.get(key);
      if (old === undefined) return;
      this._size -= key.length + old.length;
      this._map.delete(key);
    }
    clear() { this._map.clear(); this._size = 0; }
  }

  const parseUrl = (href) => {
    let rest = href, hash = '', search = '', protocol = '', authority = '';
    let at = rest.indexOf('#');
    if (at >= 0) { hash = rest.slice(at); rest = rest.slice(0, at); }
    at = rest.indexOf('?');
    if (at >= 0) { search = rest.slice(at); rest = rest.slice(0, at); }
    at = rest.indexOf(':');
    if (at > 0) { protocol = rest.slice(0, at + 1); rest = rest.slice(at + 1); }
    if (rest.startsWith('//')) {
      at = rest.indexOf('/', 2);
      authority = at < 0 ? rest.slice(2) : rest.slice(2, at);
      rest = at < 0 ? '' : rest.slice(at);
    }
    const [hostname, port] = authority.split(':');
    return { href, protocol, host: authority, hostname: hostname || '', port: port || '',
      pathname: rest || '/', search, hash, origin: authority ? protocol + '//' + authority : 'null' };
  };
  const location = Object.assign(parseUrl(opts.url),
    { reload() {}, assign() {}, replace() {}, toString() { return this.href; } });

  const window = globalThis;
  const api = {
    window, self: window, document, location,
    Event, CustomEvent, UIEvent, KeyboardEvent, MouseEvent, PointerEvent, WheelEvent, EventTarget,
    Node, Element, HTMLElement, HTMLCanvasElement, HTMLImageElement, HTMLInputElement, Image, Audio, Storage,
    localStorage: new Storage(), sessionStorage: new Storage(),
    navigator: { userAgent: opts.userAgent, language: 'en-US', languages: ['en-US', 'en'], platform: '',
      maxTouchPoints: 0, onLine: false, hardwareConcurrency: 1, getGamepads: () => [] },
    innerWidth: opts.width, innerHeight: opts.height, outerWidth: opts.width, outerHeight: opts.height,
    devicePixelRatio: opts.ratio, scrollX: 0, scrollY: 0,
    screen: { width: opts.width, height: opts.height, availWidth: opts.width, availHeight: opts.height },
    addEventListener: (type, fn, options) => addListener(window, type, fn, options),
    removeEventListener: (type, fn, options) => removeListener(window, type, fn, options),
    dispatchEvent: (ev) => dispatch(window, ev),
    getComputedStyle: (el) => el.style,
    matchMedia: (query) => ({ matches: false, media: String(query), addEventListener() {},
      removeEventListener() {}, addListener() {}, removeListener() {} }),
    alert: () => {}, confirm: () => false, prompt: () => null, focus: () => {}, blur: () => {}
  };
  for (const name in api) window[name] = api[name];
  for (const type of ['load', 'resize', 'keydown', 'keyup', 'keypress', 'mousedown', 'mouseup', 'mousemove',
    'click', 'pointerdown', 'pointerup', 'pointermove', 'wheel', 'blur', 'focus', 'touchstart',
    'touchmove', 'touchend'])
    if (window['on' + type] === undefined) window['on' + type] = null;

  return {
    element(tag, id, width, height) {
      const e = create(tag);
      e.id = id;
      if (width !== null) e.width = width;
      if (height !== null) e.height = height;
      document.body.appendChild(e);
      return e;
    },
    dispatch(where, type, init) {
      const target = where === 'window' ? window : where === 'document' ? document
        : where === 'active' ? document.activeElement : document.getElementById(where);
      if (!target) throw new Error('no element with id ' + where);
      const Kind = type.startsWith('key') ? KeyboardEvent : type.startsWith('pointer') ? PointerEvent
        : type === 'wheel' ? WheelEvent
          : type.startsWith('mouse') || type === 'click' || type === 'dblclick' || type === 'contextmenu'
            ? MouseEvent : Event;
      const flat = ['load', 'error', 'resize', 'focus', 'blur'].includes(type);
      const i = Object.assign({ bubbles: !flat, cancelable: true }, init);
      return dispatch(target, new Kind(type, i));
    },
    ready() {
      if (document.readyState !== 'loading') return;
      document.readyState = 'interactive';
      dispatch(document, new Event('DOMContentLoaded', { bubbles: true }));
      document.readyState = 'complete';
      dispatch(window, new Event('load'));
    },
    resize(width, height) {
      window.innerWidth = window.outerWidth = width;
      window.innerHeight = window.outerHeight = height;
      dispatch(window, new Event('resize'));
    },
    image: settle
  };
})
"
  "The DOM classes, a JavaScript function of the host object and options.")

(cl-defun nl-js-dom-install (realm &key canvas-context image-loader (width 800) (height 600)
                                   (ratio 1) (url "http://localhost/") (user-agent "nl-js"))
  "Give REALM the browser objects and return REALM.
CANVAS-CONTEXT is called as (CANVAS TYPE ATTRIBUTES) with TYPE \"2d\",
\"webgl\" or \"webgl2\" and returns the JavaScript context object, or nil.
IMAGE-LOADER is called as (IMAGE SRC) and returns (WIDTH . HEIGHT), nil for
an error, or `pending' when `nl-js-dom-image-loaded' is called later.
WIDTH, HEIGHT and RATIO describe the window, URL the document."
  (unless (and (stringp url) (< (length url) 4096))
    (signal 'wrong-type-argument (list 'stringp url)))
  (let ((host (nl-js-define-object
               realm nil
               :methods
               (list (cons "getContext"
                           (lambda (_this canvas type attributes)
                             (or (and canvas-context
                                      (funcall canvas-context canvas (nl-js-from-utf16 type) attributes))
                                 :null)))
                     (cons "loadImage"
                           (lambda (_this image src)
                             (let ((r (and image-loader
                                           (funcall image-loader image (nl-js-from-utf16 src)))))
                               (cond ((eq r 'pending) "pending")
                                     (r (vector (car r) (cdr r)))
                                     (t :null))))))))
        (factory (nl-js-run realm nl-js-dom--source)))
    (puthash realm
             (nl-js-call realm factory host
                         (list :width width :height height :ratio ratio :url url :userAgent user-agent))
             nl-js-dom--apis)
    realm))

(defun nl-js-dom--invoke (realm name &rest args)
  "Call the entry point NAME of the DOM of REALM with ARGS."
  (let ((api (or (gethash realm nl-js-dom--apis)
                 (error "nl-js-dom-install has not run on this realm"))))
    (apply #'nl-js-call realm
           (nl-js--call-in realm (lambda () (nl-js--get api name)))
           args)))

(defun nl-js-dom-add-element (realm id tag &optional width height)
  "Append a TAG element called ID to the body in REALM and return it.
WIDTH and HEIGHT set the size of a canvas."
  (nl-js-dom--invoke realm "element" tag id (or width :null) (or height :null)))

(defun nl-js-dom-dispatch (realm target type &rest init)
  "Dispatch an event of TYPE at TARGET in REALM.
TARGET is `window', `document', `active' (the focused element) or an element
id.  INIT is a plist of event members, such as :key, :code or :clientX.
Return nil if a listener called preventDefault."
  (nl-js-dom--invoke realm "dispatch"
                     (if (symbolp target) (symbol-name target) target)
                     type
                     (or init (make-hash-table))))

(defun nl-js-dom-ready (realm)
  "Fire DOMContentLoaded and load in REALM, once."
  (nl-js-dom--invoke realm "ready"))

(defun nl-js-dom-resize (realm width height)
  "Set the window size of REALM and fire resize."
  (nl-js-dom--invoke realm "resize" width height))

(defun nl-js-dom-image-loaded (realm image size)
  "Settle IMAGE of REALM with SIZE, (WIDTH . HEIGHT) or nil for an error."
  (nl-js-dom--invoke realm "image" image
                     (if size (vector (car size) (cdr size)) :null)))

(provide 'nl-js-dom)
;;; nl-js-dom.el ends here
