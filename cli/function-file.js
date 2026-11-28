'use strict'

// Function files: one function, compiled against the published specifications of the packages it imports.
//
//   {
//     "formatVersion": 3,
//     "encoding": "lean",
//     "function": "Checks:Fx:checkFx",
//     "imports": [ { "package": "Fictonia.Fx", "specificationHash": "sha256:..." } ],
//     "definition": <the value definition, lean encoded: no expression types>
//   }
//
// The hash covers the package's public specification (types and value signatures, without docs), so a change that
// could affect the function shows up as a different hash.

const crypto = require('crypto')
const formats = require('./ir-formats')

const SDK = 'Morphir.SDK'

const public_ = accessControlled => accessControlled.access === 'Public'

// The public specification of a package definition (format 3 or 4), as Morphir.IR.Package.definitionToSpecification
// derives it, without docs.
function specification(packageDef) {
    return packageDef.modules
        .filter(([, accessControlled]) => public_(accessControlled))
        .map(([moduleName, accessControlled]) => {
            const moduleDef = accessControlled.value
            const types = moduleDef.types
                .filter(([, typeDef]) => public_(typeDef))
                .map(([name, typeDef]) => {
                    const def = typeDef.value.value
                    if (def[0] === 'TypeAliasDefinition') return [name, ['TypeAliasSpecification', def[1], def[2]]]
                    return [name, public_(def[2])
                        ? ['CustomTypeSpecification', def[1], def[2].value]
                        : ['OpaqueTypeSpecification', def[1]]]
                })
            const values = moduleDef.values
                .filter(([, valueDef]) => public_(valueDef))
                .map(([name, valueDef]) => {
                    const def = valueDef.value.value
                    return [name, { inputs: def.inputTypes.map(([n, , t]) => [n, t]), output: def.outputType }]
                })
            return [moduleName, { types, values }]
        })
}

// The hash of a package's public specification, from its IR (any format version). Names are compared in their
// lean form, so the same specification hashes the same whichever encoding the IR was written in.
function specificationHash(ir) {
    const [, , , packageDef] = ir.distribution
    const lean = formats.leanDistribution(specification(packageDef))
    return 'sha256:' + crypto.createHash('sha256').update(JSON.stringify(lean)).digest('hex')
}

const packageOf = ir => {
    const name = ir.distribution[1]
    return typeof name === 'string' ? name : formats.pathToString(name)
}

// The packages a definition refers to, other than the SDK and its own.
function importedPackages(definition, ownPackage) {
    const packages = new Set()
    const walk = x => {
        if (typeof x === 'string') {
            const fqn = x.includes(':') ? formats.fqNameFromString(x) : null
            if (fqn) packages.add(formats.pathToString(fqn[0]))
        } else if (Array.isArray(x)) {
            // Literal strings are data, not names.
            if (x[0] === 'Literal' || x[0] === 'LiteralPattern') return
            x.forEach(walk)
        } else if (x !== null && typeof x === 'object') {
            Object.values(x).forEach(walk)
        }
    }
    walk(definition)
    packages.delete(SDK)
    packages.delete(ownPackage)
    return [...packages].sort()
}

// Builds a function file from the IR of a one-module project and the IR of each package it imports.
function functionFile(projectIR, functionName, dependencyIRs) {
    const lean = formats.toLean(projectIR)
    const [, packageName, , packageDef] = lean.distribution
    const ownPackage = typeof packageName === 'string' ? packageName : formats.pathToString(packageName)
    const candidates = []
    for (const [moduleName, moduleAccess] of packageDef.modules) {
        for (const [name, valueDef] of moduleAccess.value.values) {
            const fqn = formats.fqNameToString([
                formats.pathFromString(ownPackage),
                typeof moduleName === 'string' ? formats.pathFromString(moduleName) : moduleName,
                typeof name === 'string' ? formats.nameFromString(name) : name
            ])
            if (public_(valueDef) && (!functionName || fqn.endsWith(':' + functionName))) candidates.push([fqn, valueDef.value.value])
        }
    }
    if (candidates.length !== 1) {
        throw new Error(candidates.length === 0
            ? `No exposed function${functionName ? ' named ' + functionName : ''} in the module`
            : `The module exposes ${candidates.length} functions (${candidates.map(c => c[0]).join(', ')}); name one with --name`)
    }
    const [fqn, definition] = candidates[0]
    const byPackage = new Map(dependencyIRs.map(ir => [packageOf(ir), ir]))
    const imports = importedPackages(definition, ownPackage).map(pkg => {
        const ir = byPackage.get(pkg)
        if (!ir) throw new Error(`The function uses ${pkg}, but no specification for it was given`)
        return { package: pkg, specificationHash: specificationHash(ir) }
    })
    return { formatVersion: 3, encoding: formats.LEAN_ENCODING, function: fqn, imports, definition }
}

// Checks that the given dependency IRs are the specifications a function file was compiled against. Returns the
// problems; an empty list means they match.
function checkImports(file, dependencyIRs) {
    const byPackage = new Map(dependencyIRs.map(ir => [packageOf(ir), ir]))
    return file.imports.flatMap(({ package: pkg, specificationHash: hash }) => {
        const ir = byPackage.get(pkg)
        if (!ir) return [`${pkg} is not among the dependencies`]
        return specificationHash(ir) === hash ? [] : [`${pkg} has changed since the function was checked against it`]
    })
}

module.exports = { specificationHash, functionFile, checkImports }
