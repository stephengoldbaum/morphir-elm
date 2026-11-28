'use strict'

// Converts Morphir IR (format version 3) to its lean encoding, marked "encoding": "lean":
//
// - Names, paths and fully-qualified names are written as strings ("addBoxes", "Morphir.SDK",
//   "Morphir.SDK:Basics:add") wherever the string reads back as exactly the same name. Others keep the list form,
//   which the lean reader also accepts.
// - The type on each expression and pattern node is dropped (written as null). Definitions keep their input and
//   output types and type definitions are unchanged, so the expression types are inferred again when the IR is read.

const LEAN_ENCODING = 'lean'

// The lean encoding is format version 3 with "encoding": "lean"; the plain one has no encoding member.
const isLean = ir => ir.formatVersion === 3 && ir.encoding === LEAN_ENCODING
const isPlain = ir => ir.formatVersion === 3 && ir.encoding === undefined

// Tags of the nodes whose second element is an attribute: types, values and patterns.
const ATTRIBUTED = new Set([
    // Type
    'Variable', 'Reference', 'Tuple', 'Record', 'ExtensibleRecord', 'Function', 'Unit',
    // Value
    'Literal', 'Constructor', 'List', 'Field', 'FieldFunction', 'Apply', 'Lambda', 'LetDefinition',
    'LetRecursion', 'Destructure', 'IfThenElse', 'PatternMatch', 'UpdateRecord',
    // Pattern
    'WildcardPattern', 'AsPattern', 'TuplePattern', 'ConstructorPattern', 'EmptyListPattern', 'HeadTailPattern',
    'LiteralPattern', 'UnitPattern'
])

// Tags of type definitions and specifications whose second element is a list of type parameter names (which would
// otherwise look like a path).
const WITH_TYPE_PARAMETERS = new Set([
    'TypeAliasDefinition', 'CustomTypeDefinition', 'TypeAliasSpecification', 'OpaqueTypeSpecification',
    'CustomTypeSpecification', 'DerivedTypeSpecification'
])

// ---- names, as Morphir.IR.Name and Morphir.IR.Path read and write them ----------------------------------------

const capitalize = word => word.charAt(0).toUpperCase() + word.slice(1)

const nameToCamelCase = name => name.length === 0 ? '' : name[0] + name.slice(1).map(capitalize).join('')
const nameToTitleCase = name => name.map(capitalize).join('')

// Morphir.IR.Name.fromString
const nameFromString = string => (string.match(/([a-zA-Z][a-z]*|[0-9]+)/g) || []).map(word => word.toLowerCase())

// Morphir.IR.Path.fromString
const pathFromString = string => string.split(/[^\w\s]+/).map(nameFromString)

const pathToString = path => path.map(nameToTitleCase).join('.')

const fqNameToString = ([packagePath, modulePath, localName]) =>
    `${pathToString(packagePath)}:${pathToString(modulePath)}:${nameToCamelCase(localName)}`

const fqNameFromString = string => {
    const parts = string.split(':')
    return parts.length === 3 ? [pathFromString(parts[0]), pathFromString(parts[1]), nameFromString(parts[2])] : null
}

const isName = x => Array.isArray(x) && x.length > 0 && x.every(word => typeof word === 'string')
const isPath = x => Array.isArray(x) && x.length > 0 && x.every(isName)
const isFQName = x => Array.isArray(x) && x.length === 3 && isPath(x[0]) && isPath(x[1]) && isName(x[2])

const same = (a, b) => JSON.stringify(a) === JSON.stringify(b)

// The string form of a name, path or fully-qualified name, or the original when the string would not read back
// exactly.
function compactName(x) {
    if (isFQName(x)) {
        const s = fqNameToString(x)
        return same(fqNameFromString(s), x) ? s : null
    }
    if (isPath(x)) {
        const s = pathToString(x)
        return same(pathFromString(s), x) ? s : null
    }
    if (isName(x)) {
        const s = nameToCamelCase(x)
        return same(nameFromString(s), x) ? s : null
    }
    return null
}

// ---- conversion ---------------------------------------------------------------------------------------------

function lean(x) {
    if (Array.isArray(x)) {
        if (isName(x) || isPath(x) || isFQName(x)) {
            const s = compactName(x)
            if (s !== null) return s
            // A path or fully-qualified name whose parts are fine on their own.
            return isName(x) ? x : x.map(lean)
        }
        if (typeof x[0] === 'string' && WITH_TYPE_PARAMETERS.has(x[0]) && Array.isArray(x[1])) {
            return [x[0], x[1].map(lean), ...x.slice(2).map(lean)]
        }
        if (typeof x[0] === 'string' && ATTRIBUTED.has(x[0]) && x.length >= 2) {
            return [x[0], null, ...x.slice(2).map(lean)]
        }
        return x.map(lean)
    }
    if (x !== null && typeof x === 'object') {
        const out = {}
        for (const [key, value] of Object.entries(x)) {
            if (key === 'inputTypes' && Array.isArray(value)) {
                // [name, attribute, type]: the attribute is the value's type annotation.
                out[key] = value.map(([name, _attribute, tpe]) => [lean(name), null, lean(tpe)])
            } else {
                out[key] = lean(value)
            }
        }
        return out
    }
    return x
}

// Format version 3 IR -> its lean encoding.
function toLean(ir) {
    if (!isPlain(ir)) {
        throw new Error(`Expected plain IR format version 3, found version ${ir.formatVersion}${ir.encoding ? ' encoded ' + ir.encoding : ''}`)
    }
    return { formatVersion: 3, encoding: LEAN_ENCODING, distribution: lean(ir.distribution) }
}

module.exports = {
    LEAN_ENCODING,
    isLean,
    isPlain,
    toLean,
    leanDistribution: lean,
    nameToCamelCase,
    nameToTitleCase,
    nameFromString,
    pathFromString,
    pathToString,
    fqNameToString,
    fqNameFromString
}
