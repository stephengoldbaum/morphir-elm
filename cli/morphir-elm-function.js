#!/usr/bin/env node

'use strict'

// Guard against Node 24 EBADF double-close on GC (finos/morphir-elm#1282)
require('./ebadf-guard')

// NPM imports
const fs = require('fs')
const os = require('os')
const path = require('path')
const childProcess = require('child_process')
const commander = require('commander')
const functionFiles = require('./function-file')

// Set up Commander
const program = new commander.Command()
program
    .name('morphir-elm function')
    .description('Type-check one function against the packages it imports and write it as a function file.')
    .argument('<source>', 'An Elm module with one exposed function (or several, with --name), e.g. module Checks.Fx exposing (checkFx).')
    .option('-s, --spec <path...>', 'The morphir-ir.json of each package the module imports.', [])
    .option('-n, --name <name>', 'The function to take, when the module exposes several.')
    .option('-o, --output <path>', 'Where to write the function file. Standard output when omitted.')
    .parse(process.argv)

const opts = program.opts()
const source = program.args[0]

function main() {
    const text = fs.readFileSync(source).toString()
    const match = text.match(/^\s*(?:port\s+)?module\s+([A-Z][\w.]*)/m)
    if (!match) throw new Error(`${source} does not start with a module declaration`)
    const segments = match[1].split('.')
    if (segments.length < 2) throw new Error(`The module name needs a package and a module part, like Checks.Fx; found ${match[1]}`)

    // A throwaway project: the package is the module name without its last part.
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'morphir-function-'))
    try {
        const sourcePath = path.join(dir, 'src', ...segments) + '.elm'
        fs.mkdirSync(path.dirname(sourcePath), { recursive: true })
        fs.writeFileSync(sourcePath, text)
        fs.writeFileSync(path.join(dir, 'morphir.json'), JSON.stringify({
            name: segments.slice(0, -1).join('.'),
            sourceDirectory: 'src',
            exposedModules: [segments[segments.length - 1]],
            localDependencies: opts.spec.map(p => path.resolve(p))
        }))
        const make = childProcess.spawnSync(process.execPath, [path.join(__dirname, 'morphir-elm.js'), 'make', '-p', dir, '-o', path.join(dir, 'morphir-ir.json')], { encoding: 'utf8' })
        const irPath = path.join(dir, 'morphir-ir.json')
        if (make.status !== 0 || !fs.existsSync(irPath)) {
            // The compiler's own report: type errors with their source positions.
            const report = (make.stdout + make.stderr).split('\n')
                .filter(line => !/Loading|Successfully loaded|href:|pathname:|DEV mode/.test(line))
                .join('\n')
            throw new Error(`The function does not compile:\n${report}`)
        }
        const projectIR = JSON.parse(fs.readFileSync(irPath).toString())
        const dependencyIRs = opts.spec.map(p => JSON.parse(fs.readFileSync(p).toString()))
        const file = functionFiles.functionFile(projectIR, opts.name, dependencyIRs)
        const out = JSON.stringify(file, null, 2)
        if (opts.output) fs.writeFileSync(opts.output, out + '\n')
        else process.stdout.write(out + '\n')
    } finally {
        fs.rmSync(dir, { recursive: true, force: true })
    }
}

try {
    main()
} catch (err) {
    console.error(err.message)
    process.exit(1)
}
