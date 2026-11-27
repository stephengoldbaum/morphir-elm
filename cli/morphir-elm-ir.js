#!/usr/bin/env node

'use strict'

// Guard against Node 24 EBADF double-close on GC (finos/morphir-elm#1282)
require('./ebadf-guard')

// NPM imports
const fs = require('fs')
const commander = require('commander')
const cli = require('./cli')
const formats = require('./ir-formats')
const irText = require('./ir-text')

// Set up Commander
const program = new commander.Command()
program
    .name('morphir-elm ir')
    .description('Convert Morphir IR between formats. "json" is the current format (version 3, with a type on every node); "lean" is format version 4 (names as strings, expression types inferred when read); "text" is a readable form of format 4 that converts back exactly.')
    .option('-i, --input <path>', 'The IR to read, in any format.', 'morphir-ir.json')
    .option('-o, --output <path>', 'Where to write the result. Standard output when omitted.')
    .requiredOption('-t, --to <format>', 'json | lean | text')
    .option('--indent', 'Indent the JSON.', false)
    .parse(process.argv)

const opts = program.opts()

async function main() {
    const raw = fs.readFileSync(opts.input === '-' ? 0 : opts.input).toString()
    // JSON in any format version, or the text form.
    const input = raw.trimStart().startsWith('{') ? JSON.parse(raw) : irText.parse(raw)
    // Everything goes through the current format first, so the output never depends on the input format.
    const current = input.formatVersion === 3 ? input : await cli.readIR(input)
    let result
    switch (opts.to) {
        case 'json':
            result = current
            break
        case 'lean':
            result = formats.toLean(current)
            break
        case 'text':
            result = irText.print(formats.toLean(current))
            break
        default:
            throw new Error(`Unknown format: ${opts.to}`)
    }
    const text = typeof result === 'string' ? result : JSON.stringify(result, null, opts.indent ? 2 : 0)
    if (opts.output) {
        fs.writeFileSync(opts.output, text)
    } else {
        process.stdout.write(text + '\n')
    }
}

main().catch(err => {
    console.error(typeof err === 'string' ? err : err.stack || err)
    process.exit(1)
})
