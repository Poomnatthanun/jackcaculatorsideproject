(() => {
  "use strict";

  const STORAGE_KEYS = {
    history: "calc.history.v1",
    theme: "calc.theme.v1",
    memory: "calc.memory.v1",
    angle: "calc.angle.v1",
    mode: "calc.mode.v1",
  };

  // Pure expression tokenizer + recursive-descent parser (no eval / Function)
  const CONSTANTS = {
    π: Math.PI,
    e: Math.E,
  };

  const FUNCTIONS = new Set([
    "sin",
    "cos",
    "tan",
    "asin",
    "acos",
    "atan",
    "ln",
    "log",
    "sqrt",
    "abs",
  ]);

  function normalizeExpression(raw) {
    return raw
      .replace(/×/g, "*")
      .replace(/÷/g, "/")
      .replace(/−/g, "-")
      .replace(/√/g, "sqrt")
      .replace(/\s+/g, "");
  }

  function tokenize(expr) {
    const tokens = [];
    let i = 0;

    while (i < expr.length) {
      const ch = expr[i];

      if ((ch >= "0" && ch <= "9") || ch === ".") {
        let num = "";
        let dots = 0;
        while (
          i < expr.length &&
          ((expr[i] >= "0" && expr[i] <= "9") || expr[i] === ".")
        ) {
          if (expr[i] === ".") {
            dots += 1;
            if (dots > 1) throw new Error("Invalid number");
          }
          num += expr[i];
          i += 1;
        }
        // Scientific notation using uppercase E (e.g., 1.5E-8), keeping lowercase 'e' for Euler's constant
        if (
          i < expr.length &&
          expr[i] === "E" &&
          (expr[i + 1] === "+" ||
            expr[i + 1] === "-" ||
            (expr[i + 1] >= "0" && expr[i + 1] <= "9"))
        ) {
          num += expr[i];
          i += 1;
          if (expr[i] === "+" || expr[i] === "-") {
            num += expr[i];
            i += 1;
          }
          let expDigits = 0;
          while (i < expr.length && expr[i] >= "0" && expr[i] <= "9") {
            num += expr[i];
            i += 1;
            expDigits += 1;
          }
          if (expDigits === 0) throw new Error("Invalid exponent");
        }
        const value = Number(num);
        if (!Number.isFinite(value)) throw new Error("Number overflow");
        tokens.push({ type: "num", value });
        continue;
      }

      if (ch === "π" || ch === "e") {
        tokens.push({ type: "num", value: CONSTANTS[ch] });
        i += 1;
        continue;
      }

      if ((ch >= "a" && ch <= "z") || (ch >= "A" && ch <= "Z")) {
        let ident = "";
        while (
          i < expr.length &&
          ((expr[i] >= "a" && expr[i] <= "z") ||
            (expr[i] >= "A" && expr[i] <= "Z"))
        ) {
          ident += expr[i].toLowerCase();
          i += 1;
        }
        if (FUNCTIONS.has(ident)) {
          tokens.push({ type: "fn", value: ident });
        } else if (ident === "pi") {
          tokens.push({ type: "num", value: Math.PI });
        } else if (ident === "e") {
          tokens.push({ type: "num", value: Math.E });
        } else {
          throw new Error(`Unknown symbol: ${ident}`);
        }
        continue;
      }

      if ("+-*/^()%!".includes(ch)) {
        tokens.push({ type: "op", value: ch });
        i += 1;
        continue;
      }

      throw new Error(`Unexpected character: ${ch}`);
    }

    // Insert implicit multiplication (e.g., 2π, 2(3), (2)(3), 2sin(30))
    const expanded = [];
    for (let j = 0; j < tokens.length; j += 1) {
      const curr = tokens[j];
      const prev = expanded[expanded.length - 1];
      if (prev) {
        const prevEndsValue =
          prev.type === "num" ||
          (prev.type === "op" &&
            (prev.value === ")" || prev.value === "!" || prev.value === "%"));
        const currStartsValue =
          curr.type === "num" ||
          curr.type === "fn" ||
          (curr.type === "op" && curr.value === "(");
        if (prevEndsValue && currStartsValue) {
          expanded.push({ type: "op", value: "*" });
        }
      }
      expanded.push(curr);
    }

    return expanded;
  }

  function factorial(n) {
    if (!Number.isInteger(n) || n < 0) {
      throw new Error("Invalid factorial");
    }
    if (n > 170) {
      throw new Error("Overflow");
    }
    let acc = 1;
    for (let i = 2; i <= n; i += 1) {
      acc *= i;
    }
    return acc;
  }

  function applyFunction(name, arg, angleMode) {
    const toRad = (x) => (angleMode === "DEG" ? (x * Math.PI) / 180 : x);
    const fromRad = (x) => (angleMode === "DEG" ? (x * 180) / Math.PI : x);

    switch (name) {
      case "sin":
        return cleanTrig(Math.sin(toRad(arg)));
      case "cos":
        return cleanTrig(Math.cos(toRad(arg)));
      case "tan": {
        const rad = toRad(arg);
        if (Math.abs(Math.cos(rad)) < 1e-12) throw new Error("Undefined");
        return cleanTrig(Math.tan(rad));
      }
      case "asin":
        if (arg < -1 || arg > 1) throw new Error("Domain error");
        return fromRad(Math.asin(arg));
      case "acos":
        if (arg < -1 || arg > 1) throw new Error("Domain error");
        return fromRad(Math.acos(arg));
      case "atan":
        return fromRad(Math.atan(arg));
      case "ln":
        if (arg <= 0) throw new Error("Domain error");
        return Math.log(arg);
      case "log":
        if (arg <= 0) throw new Error("Domain error");
        return Math.log10(arg);
      case "sqrt":
        if (arg < 0) throw new Error("Domain error");
        return Math.sqrt(arg);
      case "abs":
        return Math.abs(arg);
      default:
        throw new Error(`Unknown function: ${name}`);
    }
  }

  function cleanTrig(value) {
    return Math.abs(value) < 1e-12 ? 0 : value;
  }

  function evaluateExpression(raw, angleMode = "DEG") {
    const normalized = normalizeExpression(raw);
    if (!normalized) throw new Error("Empty");

    const tokens = tokenize(normalized);
    let pos = 0;

    const peek = () => tokens[pos];
    const consume = () => tokens[pos++];

    function parseAddSub() {
      let left = parseMulDiv();
      while (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const right = parseMulDiv();
        left = op === "+" ? left + right : left - right;
      }
      return left;
    }

    function parseMulDiv() {
      let left = parseUnary();
      while (peek() && peek().type === "op" && (peek().value === "*" || peek().value === "/")) {
        const op = consume().value;
        const right = parseUnary();
        if (op === "/") {
          if (right === 0) throw new Error("Cannot divide by 0");
          left /= right;
        } else {
          left *= right;
        }
      }
      return left;
    }

    function parseUnary() {
      if (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const val = parseUnary();
        return op === "-" ? -val : val;
      }
      return parsePower();
    }

    function parsePower() {
      const base = parsePostfix();
      if (peek() && peek().type === "op" && peek().value === "^") {
        consume();
        const exponent = parseUnary();
        const res = Math.pow(base, exponent);
        if (!Number.isFinite(res)) throw new Error("Math error");
        return res;
      }
      return base;
    }

    function parsePostfix() {
      let val = parsePrimary();
      while (peek() && peek().type === "op" && (peek().value === "!" || peek().value === "%")) {
        const op = consume().value;
        if (op === "!") {
          val = factorial(val);
        } else {
          val /= 100;
        }
      }
      return val;
    }

    function parsePrimary() {
      const tok = peek();
      if (!tok) throw new Error("Incomplete expression");

      if (tok.type === "num") {
        consume();
        return tok.value;
      }

      if (tok.type === "fn") {
        const name = consume().value;
        if (!peek() || peek().type !== "op" || peek().value !== "(") {
          throw new Error(`Expected ( after ${name}`);
        }
        consume(); // '('
        const arg = parseAddSub();
        if (!peek() || peek().type !== "op" || peek().value !== ")") {
          throw new Error("Missing )");
        }
        consume(); // ')'
        return applyFunction(name, arg, angleMode);
      }

      if (tok.type === "op" && tok.value === "(") {
        consume();
        const val = parseAddSub();
        if (!peek() || peek().type !== "op" || peek().value !== ")") {
          throw new Error("Missing )");
        }
        consume();
        return val;
      }

      throw new Error("Invalid syntax");
    }

    const result = parseAddSub();
    if (pos < tokens.length) {
      throw new Error("Invalid syntax");
    }
    if (!Number.isFinite(result)) {
      throw new Error("Math error");
    }
    return cleanFloat(result);
  }

  function cleanFloat(num) {
    if (Object.is(num, -0)) return 0;
    const rounded = Number(num.toPrecision(12));
    return Object.is(rounded, -0) ? 0 : rounded;
  }

  function formatNumber(num) {
    if (!Number.isFinite(num)) return "Error";
    const cleaned = cleanFloat(num);
    const abs = Math.abs(cleaned);
    if (abs !== 0 && (abs >= 1e12 || abs < 1e-7)) {
      return cleaned.toExponential(6).replace(/\.?0+e/, "E").replace("e", "E");
    }
    return cleaned.toString();
  }

  // Export parser for optional Node verification
  if (typeof module !== "undefined" && module.exports) {
    module.exports = { evaluateExpression, formatNumber };
    return;
  }

  // UI Controller
  const calculatorEl = document.querySelector(".calculator");
  const exprEl = document.getElementById("expression");
  const resultEl = document.getElementById("result");
  const previewEl = document.getElementById("preview");
  const memBadge = document.getElementById("mem-badge");
  const angleIndicator = document.getElementById("angle-indicator");
  const angleBtn = document.getElementById("angle-btn");
  const copyBtn = document.getElementById("copy-btn");
  const themeToggle = document.getElementById("theme-toggle");
  const historyToggle = document.getElementById("history-toggle");
  const historyPanel = document.getElementById("history-panel");
  const historyList = document.getElementById("history-list");
  const historyEmpty = document.getElementById("history-empty");
  const clearHistoryBtn = document.getElementById("clear-history");
  const modeButtons = document.querySelectorAll(".mode-btn");

  const state = {
    expression: "",
    lastResult: 0,
    lastExpression: "",
    justEvaluated: false,
    hasError: false,
    memory: loadNumber(STORAGE_KEYS.memory, 0),
    angleMode: localStorage.getItem(STORAGE_KEYS.angle) === "RAD" ? "RAD" : "DEG",
    history: loadJson(STORAGE_KEYS.history, []),
  };

  const savedTheme = localStorage.getItem(STORAGE_KEYS.theme);
  if (savedTheme === "light" || savedTheme === "dark") {
    document.documentElement.setAttribute("data-theme", savedTheme);
  }

  const savedMode = localStorage.getItem(STORAGE_KEYS.mode);
  if (savedMode === "scientific") {
    setMode("scientific");
  }

  function loadJson(key, fallback) {
    try {
      const raw = localStorage.getItem(key);
      return raw ? JSON.parse(raw) : fallback;
    } catch {
      return fallback;
    }
  }

  function loadNumber(key, fallback) {
    const val = Number(localStorage.getItem(key));
    return Number.isFinite(val) ? val : fallback;
  }

  function saveState() {
    try {
      localStorage.setItem(STORAGE_KEYS.history, JSON.stringify(state.history.slice(0, 40)));
      localStorage.setItem(STORAGE_KEYS.memory, String(state.memory));
      localStorage.setItem(STORAGE_KEYS.angle, state.angleMode);
    } catch {
      // Ignore storage quota errors
    }
  }

  function isOperator(ch) {
    return ch === "+" || ch === "−" || ch === "×" || ch === "÷" || ch === "^";
  }

  function setMode(mode) {
    const isSci = mode === "scientific";
    calculatorEl.classList.toggle("scientific", isSci);
    modeButtons.forEach((btn) => {
      const active = btn.dataset.mode === mode;
      btn.classList.toggle("active", active);
      btn.setAttribute("aria-selected", String(active));
    });
    try {
      localStorage.setItem(STORAGE_KEYS.mode, mode);
    } catch {
      // ignore
    }
  }

  function getCurrentValue() {
    if (state.hasError) return null;
    if (!state.expression) return state.lastResult;
    try {
      return evaluateExpression(state.expression, state.angleMode);
    } catch {
      return state.justEvaluated ? state.lastResult : null;
    }
  }

  function insertText(token) {
    if (state.hasError) {
      state.expression = "";
      state.hasError = false;
    }

    if (state.justEvaluated) {
      if (isOperator(token) || token === "%" || token === "!") {
        state.expression = formatNumber(state.lastResult);
      } else {
        state.expression = "";
      }
      state.justEvaluated = false;
    }

    const last = state.expression.slice(-1);

    // Replace consecutive binary operators
    if (isOperator(token)) {
      if (!state.expression && token !== "−") {
        state.expression = "0" + token;
        render();
        return;
      }
      if (isOperator(last)) {
        state.expression = state.expression.slice(0, -1) + token;
        render();
        return;
      }
    }

    // Prevent multiple decimals in the same number segment
    if (token === ".") {
      const match = state.expression.match(/[\d.]*$/);
      if (match && match[0].includes(".")) return;
      if (!match || match[0] === "") {
        state.expression += "0.";
        render();
        return;
      }
    }

    state.expression += token;
    render();
  }

  function insertFunction(name) {
    if (state.hasError) {
      state.expression = "";
      state.hasError = false;
    }
    if (state.justEvaluated) {
      state.expression = `${name}(${formatNumber(state.lastResult)})`;
      state.justEvaluated = false;
      render();
      return;
    }
    state.expression += `${name}(`;
    render();
  }

  function clearAll() {
    state.expression = "";
    state.lastExpression = "";
    state.lastResult = 0;
    state.justEvaluated = false;
    state.hasError = false;
    render();
  }

  function backspace() {
    if (state.hasError) {
      clearAll();
      return;
    }
    if (state.justEvaluated) {
      state.justEvaluated = false;
      state.expression = formatNumber(state.lastResult);
    }
    // Delete whole function token like "sin(" if at end
    const fnMatch = state.expression.match(/(asin|acos|atan|sqrt|sin|cos|tan|log|abs|ln)\($/);
    if (fnMatch) {
      state.expression = state.expression.slice(0, -fnMatch[0].length);
    } else {
      state.expression = state.expression.slice(0, -1);
    }
    render();
  }

  function toggleSign() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      state.lastResult = cleanFloat(-state.lastResult);
      state.expression = formatNumber(state.lastResult);
      state.justEvaluated = false;
      render();
      return;
    }
    if (!state.expression) {
      state.expression = "−";
      render();
      return;
    }
    // Toggle sign of trailing number or parenthesized value
    const match = state.expression.match(/(−|\-)?(\d+\.?\d*|[πe])$/);
    if (match) {
      const start = state.expression.length - match[0].length;
      const before = state.expression.slice(0, start);
      const sign = match[1];
      const num = match[2];
      if (sign && (!before || isOperator(before.slice(-1)) || before.slice(-1) === "(")) {
        state.expression = before + num;
      } else if (sign) {
        state.expression = before + "+" + num;
      } else {
        state.expression = before + "−" + num;
      }
    } else {
      state.expression = `−(${state.expression})`;
    }
    render();
  }

  function applyUnaryWrap(kind) {
    const val = getCurrentValue();
    if (state.hasError) return;
    const baseExpr = state.justEvaluated
      ? formatNumber(state.lastResult)
      : state.expression || (val !== null ? formatNumber(val) : "0");

    if (kind === "square") {
      state.expression = `(${baseExpr})^2`;
    } else if (kind === "inverse") {
      state.expression = `1÷(${baseExpr})`;
    }
    state.justEvaluated = false;
    evaluate();
  }

  function autoCloseParens(expr) {
    let balance = 0;
    for (const ch of expr) {
      if (ch === "(") balance += 1;
      else if (ch === ")") balance -= 1;
    }
    return balance > 0 ? expr + ")".repeat(balance) : expr;
  }

  function evaluate() {
    if (!state.expression || state.hasError) return;

    const exprToRun = autoCloseParens(state.expression);

    try {
      const value = evaluateExpression(exprToRun, state.angleMode);
      const formatted = formatNumber(value);
      state.history.unshift({ expr: exprToRun, value: formatted });
      if (state.history.length > 40) state.history.pop();
      state.lastExpression = `${exprToRun} =`;
      state.lastResult = value;
      state.expression = "";
      state.justEvaluated = true;
      state.hasError = false;
      saveState();
      render();
    } catch (err) {
      state.lastExpression = exprToRun;
      state.hasError = true;
      resultEl.textContent = err.message || "Error";
      resultEl.classList.add("error");
      previewEl.textContent = "";
      exprEl.textContent = state.lastExpression;
    }
  }

  function renderPreview() {
    if (!state.expression || state.hasError) {
      previewEl.textContent = "";
      return;
    }
    try {
      const closed = autoCloseParens(state.expression);
      const val = evaluateExpression(closed, state.angleMode);
      const formatted = formatNumber(val);
      previewEl.textContent = formatted !== state.expression ? `= ${formatted}` : "";
    } catch {
      previewEl.textContent = "";
    }
  }

  function renderHistory() {
    historyList.innerHTML = "";
    historyEmpty.classList.toggle("hidden", state.history.length > 0);

    state.history.forEach((item) => {
      const li = document.createElement("li");
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "history-item";
      btn.innerHTML = `<div class="history-expr"></div><div class="history-val"></div>`;
      btn.querySelector(".history-expr").textContent = item.expr;
      btn.querySelector(".history-val").textContent = item.value;
      btn.addEventListener("click", () => {
        state.expression = item.value.replace(/-/g, "−");
        state.justEvaluated = false;
        state.hasError = false;
        render();
      });
      li.appendChild(btn);
      historyList.appendChild(li);
    });
  }

  function render() {
    resultEl.classList.remove("error");

    if (state.justEvaluated) {
      exprEl.textContent = state.lastExpression;
      resultEl.textContent = formatNumber(state.lastResult);
      previewEl.textContent = "";
    } else if (state.expression) {
      exprEl.textContent = state.lastExpression;
      resultEl.textContent = state.expression;
      renderPreview();
    } else {
      exprEl.textContent = "";
      resultEl.textContent = "0";
      previewEl.textContent = "";
    }

    memBadge.classList.toggle("hidden", state.memory === 0);
    angleIndicator.textContent = state.angleMode;
    angleBtn.textContent = state.angleMode;
    renderHistory();

    // Keep latest digits visible when overflowing
    resultEl.scrollLeft = resultEl.scrollWidth;
    exprEl.scrollLeft = exprEl.scrollWidth;
  }

  function handleAction(action) {
    switch (action) {
      case "clear":
        clearAll();
        break;
      case "backspace":
        backspace();
        break;
      case "equals":
        evaluate();
        break;
      case "negate":
        toggleSign();
        break;
      case "square":
        applyUnaryWrap("square");
        break;
      case "inverse":
        applyUnaryWrap("inverse");
        break;
      case "ans":
        insertText(formatNumber(state.lastResult).replace(/-/g, "−"));
        break;
      case "toggle-angle":
        state.angleMode = state.angleMode === "DEG" ? "RAD" : "DEG";
        saveState();
        render();
        break;
      case "mc":
        state.memory = 0;
        saveState();
        render();
        break;
      case "mr":
        if (state.memory !== 0) {
          insertText(formatNumber(state.memory).replace(/-/g, "−"));
        }
        break;
      case "mplus": {
        const val = getCurrentValue();
        if (val !== null) {
          state.memory = cleanFloat(state.memory + val);
          saveState();
          render();
        }
        break;
      }
      case "mminus": {
        const val = getCurrentValue();
        if (val !== null) {
          state.memory = cleanFloat(state.memory - val);
          saveState();
          render();
        }
        break;
      }
      default:
        break;
    }
  }

  function flashButton(selector) {
    const el = document.querySelector(selector);
    if (!el) return;
    el.classList.add("pressed");
    setTimeout(() => el.classList.remove("pressed"), 110);
  }

  // Click listeners
  calculatorEl.addEventListener("click", (e) => {
    const btn = e.target.closest("button");
    if (!btn) return;
    if (btn.dataset.insert !== undefined) {
      insertText(btn.dataset.insert);
    } else if (btn.dataset.fn) {
      insertFunction(btn.dataset.fn);
    } else if (btn.dataset.action) {
      handleAction(btn.dataset.action);
    }
  });

  modeButtons.forEach((btn) => {
    btn.addEventListener("click", () => setMode(btn.dataset.mode));
  });

  themeToggle.addEventListener("click", () => {
    const next =
      document.documentElement.getAttribute("data-theme") === "light" ? "dark" : "light";
    document.documentElement.setAttribute("data-theme", next);
    try {
      localStorage.setItem(STORAGE_KEYS.theme, next);
    } catch {
      // ignore
    }
  });

  historyToggle.addEventListener("click", () => {
    const open = historyPanel.classList.toggle("open");
    historyToggle.classList.toggle("active", open);
    historyToggle.setAttribute("aria-expanded", String(open));
  });

  clearHistoryBtn.addEventListener("click", () => {
    state.history = [];
    saveState();
    renderHistory();
  });

  copyBtn.addEventListener("click", async () => {
    const text = resultEl.textContent.trim();
    if (!text) return;
    try {
      await navigator.clipboard.writeText(text);
      copyBtn.textContent = "Copied";
      copyBtn.classList.add("copied");
      setTimeout(() => {
        copyBtn.textContent = "Copy";
        copyBtn.classList.remove("copied");
      }, 1200);
    } catch {
      // Fallback ignored if clipboard permission unavailable
    }
  });

  // Keyboard support
  document.addEventListener("keydown", (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    const key = e.key;

    if ((key >= "0" && key <= "9") || key === "." || key === "(" || key === ")" || key === "%" || key === "!" || key === "^") {
      e.preventDefault();
      insertText(key);
      flashButton(`[data-insert="${CSS.escape(key)}"]`);
      return;
    }

    if (key === "+") {
      e.preventDefault();
      insertText("+");
      flashButton('[data-insert="+"]');
    } else if (key === "-") {
      e.preventDefault();
      insertText("−");
      flashButton('[data-insert="−"]');
    } else if (key === "*") {
      e.preventDefault();
      insertText("×");
      flashButton('[data-insert="×"]');
    } else if (key === "/") {
      e.preventDefault();
      insertText("÷");
      flashButton('[data-insert="÷"]');
    } else if (key === "Enter" || key === "=") {
      e.preventDefault();
      evaluate();
      flashButton('[data-action="equals"]');
    } else if (key === "Backspace") {
      e.preventDefault();
      backspace();
      flashButton('[data-action="backspace"]');
    } else if (key === "Escape" || key.toLowerCase() === "c") {
      e.preventDefault();
      clearAll();
      flashButton('[data-action="clear"]');
    } else if (key.toLowerCase() === "h") {
      e.preventDefault();
      historyToggle.click();
    } else if (key.toLowerCase() === "p") {
      e.preventDefault();
      insertText("π");
      flashButton('[data-insert="π"]');
    }
  });

  render();
})();
