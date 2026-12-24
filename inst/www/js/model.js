//_____________________________________________________________________________
// What a model may say, for the browser to say it while it is typed.
//
// The server decides (`R/model-text.R`): it parses the model as R does and
// checks every part of it, whatever was said here. This reads enough of one
// to find a function or a sign that a model cannot have, and says nothing of
// what it does not follow. Both are tested on the same models
// (`tests/testthat/fixtures/models.json`), and that the lists are the same.
//_____________________________________________________________________________


/** The functions a model may use, and the names their arguments may be given by (`model_functions` in R). */
export const MODEL_FUNCTIONS = {
  Condition: [],
  log: ['x', 'base'], log2: ['x'], log10: ['x'], log1p: ['x'], exp: ['x'], sqrt: ['x'], abs: ['x'],
  expm1: ['x'], sin: ['x'], cos: ['x'], tanh: ['x'], sign: ['x'], round: ['x', 'digits'], floor: ['x'], ceiling: ['x'],
  scale: ['x', 'center', 'scale'], I: ['x'], offset: ['object'], cbind: [],
  poly: ['x', 'degree', 'raw'],
  ns: ['x', 'df', 'knots', 'intercept', 'Boundary.knots'],
  bs: ['x', 'df', 'knots', 'degree', 'intercept', 'Boundary.knots'],
  s: ['k', 'fx', 'bs', 'm', 'by', 'id', 'sp', 'pc'],
  te: ['k', 'bs', 'm', 'd', 'by', 'fx', 'np', 'id', 'sp', 'pc'],
  ti: ['k', 'bs', 'm', 'd', 'by', 'fx', 'np', 'id', 'sp', 'pc'],
  t2: ['k', 'bs', 'm', 'd', 'by', 'id', 'sp', 'full'],
  factor: ['x', 'levels', 'labels', 'ordered'], ordered: ['x', 'levels', 'labels'], 'as.factor': ['x'], 'as.numeric': ['x'], 'as.integer': ['x'],
  'as.character': ['x'], droplevels: ['x'], relevel: ['x', 'ref'], interaction: ['drop'],
};

/** The package a function may have before it. */
const PACKAGES = { ...Object.fromEntries(Object.keys(MODEL_FUNCTIONS).filter(f => f !== 'Condition').map(f => [f, 'base'])),
  ns: 'splines', bs: 'splines', s: 'mgcv', te: 'mgcv', ti: 'mgcv', t2: 'mgcv', poly: 'stats', relevel: 'stats', offset: 'stats' };

/** The functions that may have a comparison in them. */
const TESTED = ['I', 'factor', 'as.factor', 'as.numeric', 'as.integer'];
const TESTS  = ['<', '>', '<=', '>=', '==', '!=', '&', '!'];

/** The arguments that take a column (`by`) or values worked out from columns; any other takes a constant. */
const OPEN = ['x', 'object', 'by'];

const LONGEST = 10000;
const DEEPEST = 40;

/** What a model may have, in a sentence. */
export const modelRules = () =>
  `A model can use the project's columns, + - : * / ^ %in%, random effects such as (1 | subject), comparisons inside I() such as I(age > 40), and these functions: ${Object.keys(MODEL_FUNCTIONS).map(f => `${f}()`).join(', ')}.`;

/**
 * What in a model the server would refuse, in a sentence, or null when
 * nothing was found. What is not finished yet is no problem here.
 * @param {string} text  The model as typed.
 */
export function modelProblem(text) {
  if (typeof text !== 'string' || !text.trim()) return null;
  if (text.length > LONGEST) return `The model is longer than ${LONGEST.toLocaleString('en-US')} characters.`;

  const said  = t => (t.length > 40 ? `${t.slice(0, 40)}...` : t);
  const no    = what => `${what} cannot be used in a model here. ${modelRules()}`;
  const NAME  = /^[A-Za-z.\u0080-\uffff][\w.\u0080-\uffff]*$/;
  // Strings and backticked names first, so that nothing in them is read; a
  // comment ends with its line.
  const tokens = text.match(/`(?:\\.|[^`\\])*`|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|#[^\n]*|%[^%\n]*%|:::?|\|\||\|>|<-|->|:=|[<>=!]=|&&|(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?|[A-Za-z.\u0080-\uffff][\w.\u0080-\uffff]*|\S/g) || [];
  const t     = tokens.filter(x => x[0] !== '#');
  const open  = [];   // what each bracket is of: a function, 'c', or null for a plain one

  for (let i = 0; i < t.length; i++) {
    const x = t[i], next = t[i + 1], here = open[open.length - 1], inside = open.some(Boolean);

    if (NAME.test(x)) {
      if (next === '::' || next === ':::') {
        if (next === '::' && PACKAGES[t[i + 2]] === x && t[i + 3] === '(') { i++; continue; }
        return no(`\`${said(x + next + (t[i + 2] || ''))}\``);
      }
      if (next === '(') {
        if (!(x === 'c' && inside) && !Object.prototype.hasOwnProperty.call(MODEL_FUNCTIONS, x)) return no(`\`${said(x)}()\``);
        if (open.length >= DEEPEST) return 'The model has too many brackets inside each other.';
        open.push(x);
        i++;
        continue;
      }
      if (next === '=') {
        if (!here || here === 'c') return no("'='");
        if (!MODEL_FUNCTIONS[here].includes(x)) return `\`${here}()\` has no argument '${said(x)}' in a model here. ${modelRules()}`;
        // The value of an argument that only takes a constant.
        const v = t[i + 2];
        if (v !== undefined && !OPEN.includes(x) && !/^(["'\d.(-]|TRUE$|FALSE$|c$)/.test(v)) return `\`${here}()\` takes a constant as its ${x} in a model here, not ${said(v)}.`;
        i++;
        continue;
      }
      if (['if', 'for', 'while', 'repeat', 'function', 'NULL', 'NA', 'Inf', 'NaN'].includes(x)) return no(`'${x}'`);
      continue;
    }

    if (x === '(') {
      if (t[i - 1] === ')' || /^[`"']/.test(t[i - 1] || '')) return no(`Calling what is not a plain function (\`${said(t[i - 1])}(\`)`);
      if (open.length >= DEEPEST) return 'The model has too many brackets inside each other.';
      open.push(null);
    }
    else if (x === ')') open.pop();
    else if (/^["']/.test(x)) {
      if (x === '"' || x === "'") return null;
      if (!inside) return no(`Text, such as ${said(x)},`);
      if (x.includes('~')) return `The text ${said(x)} has a ~ in it, which text in a model cannot have.`;
    }
    else if (/^[\d.]/.test(x)) { if (!Number.isFinite(Number(x))) return `'${said(x)}' is not a number a model can use.`; }
    else if (x[0] === '`') { if (x === '`') return null; }
    else if (x === '~') { if (i > 1) return no("A second '~'"); }
    else if (x === ',') { if (!here) return no("A ',' outside a function"); }
    else if (TESTS.includes(x)) { if (!open.some(f => TESTED.includes(f))) return `A comparison, ${said(x)}, is a term only inside I(). ${modelRules()}`; }
    else if (['%%', '%/%'].includes(x)) { if (!inside) return `'${x}' can only be used inside I(). ${modelRules()}`; }
    else if (!['+', '-', ':', '*', '/', '^', '|', '||', '%in%'].includes(x)) return no(`'${said(x)}'`);
  }
  return null;
}
