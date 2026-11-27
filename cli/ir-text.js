'use strict'

// A text form of Morphir IR that converts to and from the compact JSON (format version 4) exactly:
// parse(print(ir)) is the same JSON as ir. It is a view of the IR, not Elm source: every node is written out, and
// expression types are left to the reader to infer, as in format version 4.
//
//   package Acme.App
//
//   module Main
//
//   def quad (x : Basics.Int) : Basics.Int =
//       Acme.Lib:Calc:double (Acme.Lib:Calc:double x)
//
// Names of the package being printed are written Module.name, and so are those of Morphir.SDK unless the package
// has a module of the same name. Names in other packages are written in full, Package:Module:name. Dependencies are
// written as specification blocks after the package.

const formats = require('./ir-formats')

const SDK = 'Morphir.SDK'

// SDK functions written as infix operators when applied to two arguments, with Elm's precedence and associativity.
const OPERATORS = [
    ['Basics', 'composeLeft', '<<', 9, 'left'],
    ['Basics', 'composeRight', '>>', 9, 'right'],
    ['Basics', 'power', '^', 8, 'right'],
    ['Basics', 'multiply', '*', 7, 'left'],
    ['Basics', 'divide', '/', 7, 'left'],
    ['Basics', 'integerDivide', '//', 7, 'left'],
    ['Basics', 'add', '+', 6, 'left'],
    ['Basics', 'subtract', '-', 6, 'left'],
    ['Basics', 'append', '++', 5, 'right'],
    ['List', 'cons', '::', 5, 'right'],
    ['Basics', 'equal', '==', 4, 'none'],
    ['Basics', 'notEqual', '/=', 4, 'none'],
    ['Basics', 'lessThan', '<', 4, 'none'],
    ['Basics', 'greaterThan', '>', 4, 'none'],
    ['Basics', 'lessThanOrEqual', '<=', 4, 'none'],
    ['Basics', 'greaterThanOrEqual', '>=', 4, 'none'],
    ['Basics', 'and', '&&', 3, 'right'],
    ['Basics', 'or', '||', 2, 'right']
].map(([module, name, symbol, precedence, associativity]) => ({
    fqn: `${SDK}:${module}:${name}`, symbol, precedence, associativity
}))
const OPERATOR_BY_FQN = new Map(OPERATORS.map(op => [op.fqn, op]))
const OPERATOR_BY_SYMBOL = new Map(OPERATORS.map(op => [op.symbol, op]))

// ---- names ----------------------------------------------------------------------------------------------------

// Names in format 4 are strings where they read back exactly, word lists otherwise.
const words = name => typeof name === 'string' ? formats.nameFromString(name) : name
const pathWords = path => typeof path === 'string' ? formats.pathFromString(path) : path.map(words)
const fqnWords = fqn => typeof fqn === 'string' ? formats.fqNameFromString(fqn) : [pathWords(fqn[0]), pathWords(fqn[1]), words(fqn[2])]

const same = (a, b) => JSON.stringify(a) === JSON.stringify(b)

function camel(name) {
    const w = words(name)
    const s = formats.nameToCamelCase(w)
    if (!same(formats.nameFromString(s), w)) throw new Error(`Cannot write the name ${JSON.stringify(w)} as text`)
    return s
}

function title(name) {
    const w = words(name)
    const s = formats.nameToTitleCase(w)
    if (!same(formats.nameFromString(s), w)) throw new Error(`Cannot write the name ${JSON.stringify(w)} as text`)
    return s
}

const pathText = path => pathWords(path).map(title).join('.')

// ---- printing -------------------------------------------------------------------------------------------------

function print(ir) {
    if (ir.formatVersion !== formats.LEAN_FORMAT_VERSION) {
        throw new Error(`Expected IR format version ${formats.LEAN_FORMAT_VERSION}, found ${ir.formatVersion}`)
    }
    const [kind, packageName, dependencies, packageDef] = ir.distribution
    if (kind !== 'Library') throw new Error(`Unknown distribution: ${kind}`)

    const lines = [`package ${pathText(packageName)}`]
    const mainPackage = pathWords(packageName)
    const mainModules = packageDef.modules.map(([moduleName]) => JSON.stringify(pathWords(moduleName)))
    const printer = makePrinter(mainPackage, new Set(mainModules))
    for (const [moduleName, accessControlled] of packageDef.modules) {
        lines.push('', printer.moduleHeader('module', moduleName, accessControlled.access, accessControlled.value.doc))
        const moduleDef = accessControlled.value
        for (const [name, typeDef] of moduleDef.types) {
            lines.push('', ...printer.documented(typeDef.value.doc), printer.typeDefinition(name, typeDef))
        }
        for (const [name, valueDef] of moduleDef.values) {
            lines.push('', ...printer.documented(valueDef.value.doc), printer.valueDefinition(name, valueDef))
        }
    }
    for (const [dependencyName, packageSpec] of dependencies) {
        const dependencyModules = packageSpec.modules.map(([moduleName]) => JSON.stringify(pathWords(moduleName)))
        const specPrinter = makePrinter(pathWords(dependencyName), new Set(dependencyModules))
        lines.push('', '', `dependency ${pathText(dependencyName)}`)
        for (const [moduleName, moduleSpec] of packageSpec.modules) {
            lines.push('', specPrinter.moduleHeader('module', moduleName, 'Public', moduleSpec.doc))
            for (const [name, typeSpec] of moduleSpec.types) {
                lines.push('', ...specPrinter.documented(typeSpec.doc), specPrinter.typeSpecification(name, typeSpec.value))
            }
            for (const [name, valueSpec] of moduleSpec.values) {
                lines.push('', ...specPrinter.documented(valueSpec.doc), specPrinter.valueSpecification(name, valueSpec.value))
            }
        }
    }
    return lines.join('\n') + '\n'
}

function makePrinter(currentPackage, currentModules) {
    const isCurrent = pkg => same(pkg, currentPackage)
    const isShortSdk = (pkg, mod) => same(pkg, formats.pathFromString(SDK)) && !currentModules.has(JSON.stringify(mod))

    // A reference: Module.name for this package and the SDK, Package:Module:name otherwise.
    function qualified(fqn, nameCase) {
        const [pkg, mod, local] = fqnWords(fqn)
        const localText = nameCase === 'title' ? title(local) : camel(local)
        if (isCurrent(pkg) || isShortSdk(pkg, mod)) return `${mod.map(title).join('.')}.${localText}`
        return `${pkg.map(title).join('.')}:${mod.map(title).join('.')}:${localText}`
    }

    const typeParams = params => params.map(p => ' ' + camel(p)).join('')
    const access = a => a === 'Private' ? 'private ' : ''

    function moduleHeader(keyword, moduleName, moduleAccess, doc) {
        const docText = doc !== null && doc !== undefined ? ` ${JSON.stringify(doc)}` : ''
        return `${keyword} ${access(moduleAccess)}${pathText(moduleName)}${docText}`
    }

    const documented = doc => doc === '' ? [] : [`doc ${JSON.stringify(doc)}`]

    // ---- types

    function type(t, context = 'top') {
        const [tag, , ...rest] = t
        switch (tag) {
            case 'Variable':
                return camel(rest[0])
            case 'Reference': {
                const [fqn, args] = rest
                const head = qualified(fqn, 'title')
                if (args.length === 0) return head
                const text = [head, ...args.map(a => type(a, 'argument'))].join(' ')
                return context === 'argument' ? `(${text})` : text
            }
            case 'Tuple':
                return `( ${rest[0].map(e => type(e)).join(', ')} )`
            case 'Record':
                return rest[0].length === 0 ? '{}' : `{ ${fields(rest[0])} }`
            case 'ExtensibleRecord':
                return `{ ${camel(rest[0])} | ${fields(rest[1])} }`
            case 'Function': {
                const text = `${type(rest[0], 'function')} -> ${type(rest[1])}`
                return context === 'top' ? text : `(${text})`
            }
            case 'Unit':
                return '()'
            default:
                throw new Error(`Unknown type: ${tag}`)
        }
    }

    const fields = fs => fs.map(f => `${camel(f.name)} : ${type(f.tpe)}`).join(', ')

    const constructors = ctors => ctors
        .map(([name, args]) => [title(name), ...args.map(([argName, t]) => `(${camel(argName)} : ${type(t)})`)].join(' '))
        .join('\n    | ')

    function typeDefinition(name, accessControlled) {
        const def = accessControlled.value.value
        const head = `${access(accessControlled.access)}type`
        switch (def[0]) {
            case 'TypeAliasDefinition':
                return `${head} alias ${title(name)}${typeParams(def[1])} =\n    ${type(def[2])}`
            case 'CustomTypeDefinition':
                return `${head} ${title(name)}${typeParams(def[1])} =\n    ${access(def[2].access)}${constructors(def[2].value)}`
            default:
                throw new Error(`Unknown type definition: ${def[0]}`)
        }
    }

    function typeSpecification(name, spec) {
        switch (spec[0]) {
            case 'TypeAliasSpecification':
                return `type alias ${title(name)}${typeParams(spec[1])} =\n    ${type(spec[2])}`
            case 'OpaqueTypeSpecification':
                return `type ${title(name)}${typeParams(spec[1])}`
            case 'CustomTypeSpecification':
                return `type ${title(name)}${typeParams(spec[1])} =\n    ${constructors(spec[2])}`
            case 'DerivedTypeSpecification': {
                const { baseType, fromBaseType, toBaseType } = spec[2]
                return `type ${title(name)}${typeParams(spec[1])} =\n    derived ${type(baseType)} from ${qualified(fromBaseType, 'camel')} to ${qualified(toBaseType, 'camel')}`
            }
            default:
                throw new Error(`Unknown type specification: ${spec[0]}`)
        }
    }

    // ---- values

    function signature(inputs, output) {
        return inputs.map(([n, t]) => ` (${camel(n)} : ${type(t)})`).join('') + ` : ${type(output)}`
    }

    function valueDefinition(name, accessControlled) {
        const def = accessControlled.value.value
        return `${access(accessControlled.access)}def ${camel(name)}${definitionSignature(def)} =\n${indent(value(def.body), 1)}`
    }

    const definitionSignature = def => signature(def.inputTypes.map(([n, , t]) => [n, t]), def.outputType)

    function valueSpecification(name, spec) {
        return `def ${camel(name)}${signature(spec.inputs, spec.output)}`
    }

    function literal(lit) {
        const [tag, v] = lit
        switch (tag) {
            case 'BoolLiteral':
                return v ? 'True' : 'False'
            case 'CharLiteral':
                return `'${JSON.stringify(v).slice(1, -1).replace(/'/g, "\\'")}'`
            case 'StringLiteral':
                return JSON.stringify(v)
            case 'WholeNumberLiteral':
                return v < 0 ? `(${v})` : String(v)
            case 'FloatLiteral': {
                const s = Number.isInteger(v) ? `${v}.0` : String(v)
                return v < 0 ? `(${s})` : s
            }
            case 'DecimalLiteral':
                return v.startsWith('-') ? `(${v}d)` : `${v}d`
            default:
                throw new Error(`Unknown literal: ${tag}`)
        }
    }

    const ATOMIC = new Set(['Literal', 'Constructor', 'Tuple', 'List', 'Record', 'Variable', 'Reference', 'Field', 'FieldFunction', 'UpdateRecord', 'Unit'])

    // An operator application: Apply (Apply (Reference op) left) right.
    function asOperator(v) {
        if (v[0] !== 'Apply' || v[2][0] !== 'Apply' || v[2][2][0] !== 'Reference') return null
        const fqn = v[2][2][2]
        const op = OPERATOR_BY_FQN.get(typeof fqn === 'string' ? fqn : formats.fqNameToString(fqnWords(fqn)))
        return op ? { op, left: v[2][3], right: v[3] } : null
    }

    const isAtomic = v => ATOMIC.has(v[0]) && !asOperator(v)

    // Wraps a value in parentheses unless it can stand where an argument goes.
    const argument = v => isAtomic(v) ? value(v) : `(${value(v)})`

    function operand(v, op, side) {
        const inner = asOperator(v)
        if (inner) {
            const p = inner.op.precedence
            const needsParens = p < op.precedence ||
                (p === op.precedence && (op.associativity === 'none' || (side === 'left') !== (op.associativity === 'left')))
            return needsParens ? `(${value(v)})` : value(v)
        }
        return v[0] === 'Apply' || isAtomic(v) ? value(v) : `(${value(v)})`
    }

    function value(v) {
        const operator = asOperator(v)
        if (operator) {
            return `${operand(operator.left, operator.op, 'left')} ${operator.op.symbol} ${operand(operator.right, operator.op, 'right')}`
        }
        const [tag, , ...rest] = v
        switch (tag) {
            case 'Literal':
                return literal(rest[0])
            case 'Constructor':
                return qualified(rest[0], 'title')
            case 'Tuple':
                return `( ${rest[0].map(value).join(', ')} )`
            case 'List':
                return rest[0].length === 0 ? '[]' : `[ ${rest[0].map(value).join(', ')} ]`
            case 'Record':
                return rest[0].length === 0 ? '{}' : `{ ${rest[0].map(([n, e]) => `${camel(n)} = ${value(e)}`).join(', ')} }`
            case 'Variable':
                return camel(rest[0])
            case 'Reference':
                return qualified(rest[0], 'camel')
            case 'Field':
                return `${argument(rest[0])}.${camel(rest[1])}`
            case 'FieldFunction':
                return `.${camel(rest[0])}`
            case 'Apply': {
                // f a b: collect the arguments of nested applications.
                const args = []
                let f = v
                while (f[0] === 'Apply' && !asOperator(f)) {
                    args.unshift(f[3])
                    f = f[2]
                }
                return [argument(f), ...args.map(argument)].join(' ')
            }
            case 'Lambda':
                return `\\${patternArgument(rest[0])} -> ${value(rest[1])}`
            case 'LetDefinition':
                return `let ${camel(rest[0])}${definitionSignature(rest[1])} =\n${indent(value(rest[1].body), 1)}\nin\n${value(rest[2])}`
            case 'LetRecursion':
                return `let rec\n${rest[0].map(([n, d]) => indent(`${camel(n)}${definitionSignature(d)} =\n${indent(value(d.body), 1)}`, 1)).join('\nand\n')}\nin\n${value(rest[1])}`
            case 'Destructure':
                return `let ${pattern(rest[0])} =\n${indent(value(rest[1]), 1)}\nin\n${value(rest[2])}`
            case 'IfThenElse':
                return `if ${value(rest[0])} then\n${indent(value(rest[1]), 1)}\nelse\n${indent(value(rest[2]), 1)}`
            case 'PatternMatch':
                return `case ${value(rest[0])} of {\n${rest[1].map(([p, e]) => indent(`${pattern(p)} ->\n${indent(value(e), 1)}`, 1)).join('\n;\n')}\n}`
            case 'UpdateRecord':
                return `{ ${argument(rest[0])} | ${rest[1].map(([n, e]) => `${camel(n)} = ${value(e)}`).join(', ')} }`
            case 'Unit':
                return '()'
            default:
                throw new Error(`Unknown value: ${tag}`)
        }
    }

    // ---- patterns

    const isAtomicPattern = p =>
        ['WildcardPattern', 'TuplePattern', 'EmptyListPattern', 'LiteralPattern', 'UnitPattern'].includes(p[0]) ||
        (p[0] === 'AsPattern' && p[2][0] === 'WildcardPattern') ||
        (p[0] === 'ConstructorPattern' && p[3].length === 0)

    const patternArgument = p => isAtomicPattern(p) ? pattern(p) : `(${pattern(p)})`

    function pattern(p) {
        const [tag, , ...rest] = p
        switch (tag) {
            case 'WildcardPattern':
                return '_'
            case 'AsPattern':
                return rest[0][0] === 'WildcardPattern' ? camel(rest[1]) : `${patternArgument(rest[0])} as ${camel(rest[1])}`
            case 'TuplePattern':
                return `( ${rest[0].map(pattern).join(', ')} )`
            case 'ConstructorPattern':
                return [qualified(rest[0], 'title'), ...rest[1].map(patternArgument)].join(' ')
            case 'EmptyListPattern':
                return '[]'
            case 'HeadTailPattern': {
                const head = rest[0][0] === 'HeadTailPattern' || rest[0][0] === 'AsPattern' && rest[0][2][0] !== 'WildcardPattern'
                    ? `(${pattern(rest[0])})` : patternArgument(rest[0])
                const tail = rest[1][0] === 'AsPattern' && rest[1][2][0] !== 'WildcardPattern' ? `(${pattern(rest[1])})` : pattern(rest[1])
                return `${head} :: ${tail}`
            }
            case 'LiteralPattern':
                return literal(rest[0])
            case 'UnitPattern':
                return '()'
            default:
                throw new Error(`Unknown pattern: ${tag}`)
        }
    }

    return { moduleHeader, documented, typeDefinition, typeSpecification, valueDefinition, valueSpecification }
}

const indent = (text, levels) => text.split('\n').map(line => line === '' ? line : '    '.repeat(levels) + line).join('\n')

// ---- lexing ---------------------------------------------------------------------------------------------------

const SYMBOLS = ['->', '::', '==', '/=', '<=', '>=', '&&', '||', '++', '<<', '>>', '//',
    '(', ')', '[', ']', '{', '}', ',', ':', '=', '|', '\\', ';', '+', '-', '*', '/', '^', '<', '>', '_']

function lex(text) {
    const tokens = []
    let i = 0
    const push = token => tokens.push({ ...token, top: token.pos === 0 || text[token.pos - 1] === '\n' })
    const at = () => text[i]
    while (i < text.length) {
        const c = at()
        if (/\s/.test(c)) { i++; continue }
        if (c === '-' && text[i + 1] === '-') { while (i < text.length && at() !== '\n') i++; continue }
        const start = i
        if (c === '"') {
            i++
            while (at() !== '"') { if (at() === '\\') i++; i++ }
            i++
            push({ kind: 'string', value: JSON.parse(text.slice(start, i)), pos: start })
            continue
        }
        if (c === "'") {
            i++
            while (at() !== "'") { if (at() === '\\') i++; i++ }
            i++
            const inner = text.slice(start + 1, i - 1).replace(/\\'/g, "'")
            push({ kind: 'char', value: JSON.parse(`"${inner}"`), pos: start })
            continue
        }
        const prev = tokens[tokens.length - 1]
        const numberStart = /[0-9]/.test(c) || (c === '-' && /[0-9]/.test(text[i + 1] || '') && prev && prev.value === '(' && prev.kind === 'symbol')
        if (numberStart) {
            i++
            while (/[0-9.eE]/.test(at() || '') || ((at() === '-' || at() === '+') && /[eE]/.test(text[i - 1]))) i++
            const s = text.slice(start, i)
            if (at() === 'd') {
                i++
                push({ kind: 'decimal', value: s, pos: start })
            } else if (/[.eE]/.test(s)) {
                push({ kind: 'float', value: Number(s), pos: start })
            } else {
                push({ kind: 'int', value: Number(s), pos: start })
            }
            continue
        }
        if (c === '.' && /[a-z]/.test(text[i + 1] || '')) {
            // .field after a closing parenthesis or a name is a field access, otherwise a field function.
            const access = prev && (prev.kind === 'name' || (prev.kind === 'symbol' && [')', '}', ']'].includes(prev.value))) && /[^\s]/.test(text[i - 1])
            i++
            while (/[A-Za-z0-9]/.test(at() || '')) i++
            push({ kind: access ? 'fieldAccess' : 'fieldFunction', value: text.slice(start + 1, i), pos: start })
            continue
        }
        if (/[A-Za-z]/.test(c)) {
            // A possibly qualified name: Pkg.Path:Module.Path:name, Module.name, record.field.
            while (/[A-Za-z0-9]/.test(at() || '') || ((at() === '.' || at() === ':') && /[A-Za-z]/.test(text[i + 1] || ''))) i++
            push({ kind: 'name', value: text.slice(start, i), pos: start })
            continue
        }
        const symbol = SYMBOLS.find(s => text.startsWith(s, i))
        if (!symbol) throw new Error(`Unexpected character ${JSON.stringify(c)} at ${position(text, i)}`)
        i += symbol.length
        push({ kind: 'symbol', value: symbol, pos: start })
    }
    push({ kind: 'end', value: null, pos: text.length })
    return tokens
}

function position(text, offset) {
    const before = text.slice(0, offset).split('\n')
    return `line ${before.length}, column ${before[before.length - 1].length + 1}`
}

// ---- parsing --------------------------------------------------------------------------------------------------

// Reserved inside expressions and patterns. The words that start an entry (package, dependency, module, doc, type,
// def, private) are only read at the start of a line: expressions are always indented, so they stay usable as names.
const KEYWORDS = new Set(['let', 'rec', 'and', 'in', 'if', 'then', 'else', 'case', 'of', 'as', 'True', 'False'])
// Also reserved inside types, which are followed by these in derived type specifications.
const TYPE_KEYWORDS = new Set([...KEYWORDS, 'from', 'to'])

function parse(text) {
    const tokens = lex(text)
    let i = 0
    const peek = (k = 0) => tokens[i + k]
    const fail = message => { throw new Error(`${message} at ${position(text, peek().pos)}`) }
    const isSymbol = (s, k = 0) => peek(k).kind === 'symbol' && peek(k).value === s
    const isKeyword = (s, k = 0) => peek(k).kind === 'name' && peek(k).value === s
    const expectSymbol = s => { if (!isSymbol(s)) fail(`Expected ${s}`); i++ }
    const expectKeyword = s => { if (!isKeyword(s)) fail(`Expected ${s}`); i++ }
    const acceptSymbol = s => { if (isSymbol(s)) { i++; return true } return false }
    const acceptKeyword = s => { if (isKeyword(s)) { i++; return true } return false }
    const isPlainName = (k = 0) => peek(k).kind === 'name' && !KEYWORDS.has(peek(k).value) && !/[.:]/.test(peek(k).value)
    // A token at the start of a line begins a new entry, so it ends any expression, type or pattern before it.
    const atEntry = () => peek().top || peek().kind === 'end'
    function plainName() {
        if (!isPlainName()) fail('Expected a name')
        return formats.nameFromString(tokens[i++].value)
    }
    function path() {
        if (peek().kind !== 'name') fail('Expected a name')
        return formats.pathFromString(tokens[i++].value)
    }

    // The package whose modules are written Module.name, and its module names.
    let currentPackage = null
    let currentModules = new Set()
    const sdk = formats.pathFromString(SDK)

    // Module.Path.name or Package.Path:Module.Path:name -> [package, module, name]
    function resolve(text) {
        if (text.includes(':')) {
            const fqn = formats.fqNameFromString(text)
            if (!fqn) fail(`Not a fully-qualified name: ${text}`)
            return fqn
        }
        const parts = text.split('.')
        const mod = parts.slice(0, -1).map(formats.nameFromString)
        const local = formats.nameFromString(parts[parts.length - 1])
        const pkg = currentModules.has(JSON.stringify(mod)) ? currentPackage : sdk
        return [pkg, mod, local]
    }

    // ---- types

    function type() {
        const t = typeApplication()
        if (acceptSymbol('->')) return ['Function', null, t, type()]
        return t
    }

    function typeApplication() {
        if (peek().kind === 'name' && /^[A-Z]/.test(peek().value.split(/[.:]/).pop())) {
            const fqn = resolve(tokens[i++].value)
            const args = []
            while (startsTypeAtom()) args.push(typeAtom())
            return ['Reference', null, fqn, args]
        }
        return typeAtom()
    }

    const startsTypeAtom = () => !atEntry() &&
        ((peek().kind === 'name' && !TYPE_KEYWORDS.has(peek().value)) || isSymbol('(') || isSymbol('{'))

    function typeAtom() {
        if (peek().kind === 'name') {
            if (/^[A-Z]/.test(peek().value.split(/[.:]/).pop())) return ['Reference', null, resolve(tokens[i++].value), []]
            return ['Variable', null, plainName()]
        }
        if (acceptSymbol('(')) {
            if (acceptSymbol(')')) return ['Unit', null]
            const first = type()
            if (acceptSymbol(')')) return first
            const elems = [first]
            while (acceptSymbol(',')) elems.push(type())
            expectSymbol(')')
            return ['Tuple', null, elems]
        }
        if (acceptSymbol('{')) {
            if (acceptSymbol('}')) return ['Record', null, []]
            if (isPlainName() && isSymbol('|', 1)) {
                const variable = plainName()
                expectSymbol('|')
                const fs = typeFields()
                expectSymbol('}')
                return ['ExtensibleRecord', null, variable, fs]
            }
            const fs = typeFields()
            expectSymbol('}')
            return ['Record', null, fs]
        }
        fail('Expected a type')
    }

    function typeFields() {
        const fs = []
        do {
            const name = plainName()
            expectSymbol(':')
            fs.push({ name, tpe: type() })
        } while (acceptSymbol(','))
        return fs
    }

    function typeParams() {
        const params = []
        while (isPlainName()) params.push(plainName())
        return params
    }

    function constructors() {
        const ctors = []
        do {
            const name = formats.nameFromString(tokens[i++].value)
            const args = []
            while (isSymbol('(')) {
                i++
                const argName = plainName()
                expectSymbol(':')
                args.push([argName, type()])
                expectSymbol(')')
            }
            ctors.push([name, args])
        } while (acceptSymbol('|'))
        return ctors
    }

    function signatureInputs() {
        const inputs = []
        while (isSymbol('(') && peek(1).kind === 'name' && isSymbol(':', 2)) {
            i++
            const name = plainName()
            expectSymbol(':')
            inputs.push([name, type()])
            expectSymbol(')')
        }
        return inputs
    }

    // ---- values

    function value() {
        if (acceptKeyword('let')) return letValue()
        if (acceptKeyword('if')) {
            const condition = value()
            expectKeyword('then')
            const thenBranch = value()
            expectKeyword('else')
            return ['IfThenElse', null, condition, thenBranch, value()]
        }
        if (acceptKeyword('case')) {
            const subject = value()
            expectKeyword('of')
            expectSymbol('{')
            const cases = []
            do {
                const p = pattern()
                expectSymbol('->')
                cases.push([p, value()])
            } while (acceptSymbol(';'))
            expectSymbol('}')
            return ['PatternMatch', null, subject, cases]
        }
        if (acceptSymbol('\\')) {
            const p = patternAtom()
            expectSymbol('->')
            return ['Lambda', null, p, value()]
        }
        return operatorExpression(0)
    }

    function definition() {
        const inputs = signatureInputs()
        expectSymbol(':')
        const outputType = type()
        expectSymbol('=')
        return { inputTypes: inputs.map(([n, t]) => [n, null, t]), outputType, body: value() }
    }

    function letValue() {
        if (acceptKeyword('rec')) {
            const defs = []
            do {
                const name = plainName()
                defs.push([name, definition()])
            } while (acceptKeyword('and'))
            expectKeyword('in')
            return ['LetRecursion', null, defs, value()]
        }
        // let name (x : T) : T = ...  is a definition; let pattern = ...  is a destructuring.
        if (isPlainName() && (isSymbol(':', 1) || (isSymbol('(', 1) && peek(2).kind === 'name' && isSymbol(':', 3)))) {
            const name = plainName()
            const def = definition()
            expectKeyword('in')
            return ['LetDefinition', null, name, def, value()]
        }
        const p = pattern()
        expectSymbol('=')
        const bound = value()
        expectKeyword('in')
        return ['Destructure', null, p, bound, value()]
    }

    function operatorExpression(minPrecedence) {
        let left = application()
        for (;;) {
            const token = peek()
            const op = token.kind === 'symbol' && OPERATOR_BY_SYMBOL.get(token.value)
            if (!op || op.precedence < minPrecedence) return left
            i++
            const nextMin = op.associativity === 'right' ? op.precedence : op.precedence + 1
            const right = operatorExpression(nextMin)
            left = ['Apply', null, ['Apply', null, ['Reference', null, formats.fqNameFromString(op.fqn)], left], right]
            if (op.associativity === 'none') {
                const after = peek()
                const again = after.kind === 'symbol' && OPERATOR_BY_SYMBOL.get(after.value)
                if (again && again.precedence === op.precedence) fail('Operators that do not associate need parentheses')
            }
        }
    }

    const startsAtom = () => {
        const t = peek()
        if (atEntry()) return false
        if (t.kind === 'name') return !KEYWORDS.has(t.value) || t.value === 'True' || t.value === 'False'
        if (t.kind === 'symbol') return ['(', '[', '{'].includes(t.value)
        return ['string', 'char', 'int', 'float', 'decimal', 'fieldFunction'].includes(t.kind)
    }

    function application() {
        let f = atom()
        while (startsAtom()) f = ['Apply', null, f, atom()]
        return f
    }

    function atom() {
        let v = atomWithoutAccess()
        while (peek().kind === 'fieldAccess') v = ['Field', null, v, formats.nameFromString(tokens[i++].value)]
        return v
    }

    function atomWithoutAccess() {
        const t = peek()
        switch (t.kind) {
            case 'string': i++; return ['Literal', null, ['StringLiteral', t.value]]
            case 'char': i++; return ['Literal', null, ['CharLiteral', t.value]]
            case 'int': i++; return ['Literal', null, ['WholeNumberLiteral', t.value]]
            case 'float': i++; return ['Literal', null, ['FloatLiteral', t.value]]
            case 'decimal': i++; return ['Literal', null, ['DecimalLiteral', t.value]]
            case 'fieldFunction': i++; return ['FieldFunction', null, formats.nameFromString(t.value)]
            case 'name': return nameAtom()
        }
        if (acceptSymbol('(')) {
            if (acceptSymbol(')')) return ['Unit', null]
            const first = value()
            if (acceptSymbol(')')) return first
            const elems = [first]
            while (acceptSymbol(',')) elems.push(value())
            expectSymbol(')')
            return ['Tuple', null, elems]
        }
        if (acceptSymbol('[')) {
            if (acceptSymbol(']')) return ['List', null, []]
            const elems = [value()]
            while (acceptSymbol(',')) elems.push(value())
            expectSymbol(']')
            return ['List', null, elems]
        }
        if (acceptSymbol('{')) {
            if (acceptSymbol('}')) return ['Record', null, []]
            if (isPlainName() && isSymbol('=', 1)) {
                const fields = recordFields()
                expectSymbol('}')
                return ['Record', null, fields]
            }
            const subject = atom()
            expectSymbol('|')
            const fields = recordFields()
            expectSymbol('}')
            return ['UpdateRecord', null, subject, fields]
        }
        fail('Expected a value')
    }

    function recordFields() {
        const fields = []
        do {
            const name = plainName()
            expectSymbol('=')
            fields.push([name, value()])
        } while (acceptSymbol(','))
        return fields
    }

    function nameAtom() {
        const text = tokens[i++].value
        if (text === 'True' || text === 'False') return ['Literal', null, ['BoolLiteral', text === 'True']]
        if (KEYWORDS.has(text)) { i--; fail(`Unexpected ${text}`) }
        const segments = text.split(/[.:]/)
        if (!/[.:]/.test(text)) return ['Variable', null, formats.nameFromString(text)]
        if (/^[a-z]/.test(segments[0]) && !text.includes(':')) {
            // record.field.field
            let v = ['Variable', null, formats.nameFromString(segments[0])]
            for (const s of segments.slice(1)) v = ['Field', null, v, formats.nameFromString(s)]
            return v
        }
        // Module.name or Package:Module:name, possibly followed by .field accesses.
        let end = segments.length
        if (!text.includes(':')) {
            // The first lowercase segment after the module path is the local name.
            end = segments.findIndex((s, k) => k > 0 && /^[a-z]/.test(s)) + 1 || segments.length
        }
        const head = text.includes(':') ? text : segments.slice(0, end).join('.')
        const fqn = resolve(head)
        const local = head.split(/[.:]/).pop()
        let v = /^[A-Z]/.test(local) ? ['Constructor', null, fqn] : ['Reference', null, fqn]
        if (!text.includes(':')) for (const s of segments.slice(end)) v = ['Field', null, v, formats.nameFromString(s)]
        return v
    }

    // ---- patterns

    function pattern() {
        let p = patternApplication()
        if (acceptSymbol('::')) p = ['HeadTailPattern', null, p, pattern()]
        if (acceptKeyword('as')) p = ['AsPattern', null, p, plainName()]
        return p
    }

    function patternApplication() {
        if (peek().kind === 'name' && /^[A-Z]/.test(peek().value.split(/[.:]/).pop()) && /[.:]/.test(peek().value)) {
            const fqn = resolve(tokens[i++].value)
            const args = []
            while (startsPatternAtom()) args.push(patternAtom())
            return ['ConstructorPattern', null, fqn, args]
        }
        return patternAtom()
    }

    const startsPatternAtom = () => {
        const t = peek()
        if (atEntry()) return false
        if (t.kind === 'name') return !KEYWORDS.has(t.value) || t.value === 'True' || t.value === 'False'
        if (t.kind === 'symbol') return ['(', '[', '_'].includes(t.value)
        return ['string', 'char', 'int', 'float', 'decimal'].includes(t.kind)
    }

    function patternAtom() {
        const t = peek()
        switch (t.kind) {
            case 'string': i++; return ['LiteralPattern', null, ['StringLiteral', t.value]]
            case 'char': i++; return ['LiteralPattern', null, ['CharLiteral', t.value]]
            case 'int': i++; return ['LiteralPattern', null, ['WholeNumberLiteral', t.value]]
            case 'float': i++; return ['LiteralPattern', null, ['FloatLiteral', t.value]]
            case 'decimal': i++; return ['LiteralPattern', null, ['DecimalLiteral', t.value]]
            case 'name':
                if (t.value === 'True' || t.value === 'False') { i++; return ['LiteralPattern', null, ['BoolLiteral', t.value === 'True']] }
                if (/[.:]/.test(t.value)) return ['ConstructorPattern', null, resolve(tokens[i++].value), []]
                return ['AsPattern', null, ['WildcardPattern', null], plainName()]
        }
        if (acceptSymbol('_')) return ['WildcardPattern', null]
        if (acceptSymbol('[')) { expectSymbol(']'); return ['EmptyListPattern', null] }
        if (acceptSymbol('(')) {
            if (acceptSymbol(')')) return ['UnitPattern', null]
            const first = pattern()
            if (acceptSymbol(')')) return first
            const elems = [first]
            while (acceptSymbol(',')) elems.push(pattern())
            expectSymbol(')')
            return ['TuplePattern', null, elems]
        }
        fail('Expected a pattern')
    }

    // ---- definitions

    const access = () => acceptKeyword('private') ? 'Private' : 'Public'
    const doc = () => acceptKeyword('doc') ? (peek().kind === 'string' ? tokens[i++].value : fail('Expected a string')) : null
    const moduleDoc = () => peek().kind === 'string' && !peek().top ? tokens[i++].value : null

    // Names of the modules in a package block, read ahead so references to later modules resolve.
    function modulesAhead() {
        const modules = new Set()
        for (let k = i; tokens[k].kind !== 'end' && !(tokens[k].kind === 'name' && tokens[k].value === 'dependency'); k++) {
            if (tokens[k].kind === 'name' && tokens[k].value === 'module') {
                const next = tokens[k + 1].value === 'private' ? tokens[k + 2] : tokens[k + 1]
                modules.add(JSON.stringify(formats.pathFromString(next.value)))
            }
        }
        return modules
    }

    const startsEntry = () => peek().top && (isKeyword('type') || isKeyword('def') || isKeyword('doc') ||
        (isKeyword('private') && (isKeyword('type', 1) || isKeyword('def', 1))))

    function typeDefinition() {
        const typeAccess = access()
        expectKeyword('type')
        if (acceptKeyword('alias')) {
            const name = formats.nameFromString(tokens[i++].value)
            const params = typeParams()
            expectSymbol('=')
            return [name, typeAccess, ['TypeAliasDefinition', params, type()]]
        }
        const name = formats.nameFromString(tokens[i++].value)
        const params = typeParams()
        expectSymbol('=')
        const ctorAccess = access()
        return [name, typeAccess, ['CustomTypeDefinition', params, { access: ctorAccess, value: constructors() }]]
    }

    function typeSpecification() {
        expectKeyword('type')
        if (acceptKeyword('alias')) {
            const name = formats.nameFromString(tokens[i++].value)
            const params = typeParams()
            expectSymbol('=')
            return [name, ['TypeAliasSpecification', params, type()]]
        }
        const name = formats.nameFromString(tokens[i++].value)
        const params = typeParams()
        if (!acceptSymbol('=')) return [name, ['OpaqueTypeSpecification', params]]
        if (acceptKeyword('derived')) {
            const baseType = type()
            expectKeyword('from')
            const fromBaseType = resolve(tokens[i++].value)
            expectKeyword('to')
            const toBaseType = resolve(tokens[i++].value)
            return [name, ['DerivedTypeSpecification', params, { baseType, fromBaseType, toBaseType }]]
        }
        return [name, ['CustomTypeSpecification', params, constructors()]]
    }

    function moduleDefinition() {
        const types = []
        const values = []
        while (startsEntry()) {
            const entryDoc = doc() ?? ''
            if (isKeyword('type') || (isKeyword('private') && isKeyword('type', 1))) {
                const [name, typeAccess, def] = typeDefinition()
                types.push([name, { access: typeAccess, value: { doc: entryDoc, value: def } }])
            } else {
                const valueAccess = access()
                expectKeyword('def')
                const name = plainName()
                values.push([name, { access: valueAccess, value: { doc: entryDoc, value: definition() } }])
            }
        }
        return { types, values }
    }

    function moduleSpecification() {
        const types = []
        const values = []
        while (startsEntry()) {
            const entryDoc = doc() ?? ''
            if (isKeyword('type')) {
                const [name, spec] = typeSpecification()
                types.push([name, { doc: entryDoc, value: spec }])
            } else {
                expectKeyword('def')
                const name = plainName()
                const inputs = signatureInputs()
                expectSymbol(':')
                values.push([name, { doc: entryDoc, value: { inputs, output: type() } }])
            }
        }
        return { types, values }
    }

    expectKeyword('package')
    const packageName = path()
    currentPackage = packageName
    currentModules = modulesAhead()
    const modules = []
    while (acceptKeyword('module')) {
        const moduleAccess = access()
        const moduleName = path()
        const docText = moduleDoc()
        const { types, values } = moduleDefinition()
        modules.push([moduleName, { access: moduleAccess, value: { types, values, doc: docText } }])
    }
    const dependencies = []
    while (acceptKeyword('dependency')) {
        const dependencyName = path()
        currentPackage = dependencyName
        currentModules = modulesAhead()
        const specs = []
        while (acceptKeyword('module')) {
            const moduleName = path()
            const docText = moduleDoc()
            const { types, values } = moduleSpecification()
            specs.push([moduleName, { types, values, doc: docText }])
        }
        dependencies.push([dependencyName, { modules: specs }])
    }
    if (peek().kind !== 'end') fail('Unexpected text')

    return {
        formatVersion: formats.LEAN_FORMAT_VERSION,
        distribution: formats.leanDistribution(['Library', packageName, dependencies, { modules }])
    }
}

module.exports = { print, parse }
