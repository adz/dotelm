// These are the pinned kernels, not the janitor replacements. No browser or Elm compiler is needed.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const context = vm.createContext({ DataView, ArrayBuffer });
for (let n = 2; n <= 9; n++) context[`F${n}`] = f => f;
context.A2 = (f, a, b) => f(a, b);
context.__Utils_chr = x => x;
context.__Utils_Tuple2 = (a, b) => ({ a, b });
context.__Debug_crash = () => { throw new Error('Elm crash'); };
for (const path of ['elm-core/src/Elm/Kernel/Utils.js', 'elm-core/src/Elm/Kernel/String.js', 'elm-json/src/Elm/Kernel/Json.js']) {
    // The Elm compiler substitutes these symbolic decoder tags before JavaScript emission.
    const source = fs.readFileSync(new URL(`../vendor/${path}`, import.meta.url), 'utf8')
        .replace(/__1_\w+/g, tag => JSON.stringify(tag))
        .replace(/(_Json_\w+)__PROD/g, '$1');
    vm.runInContext(source, context);
}
const run = code => vm.runInContext(code, context, { timeout: 100 });
assert.equal(run('_Utils_eq(new DataView(new ArrayBuffer(0)), new DataView(new ArrayBuffer(1)))'), true);
assert.equal(run('_Utils_eq(new DataView(Uint8Array.of(1).buffer), new DataView(Uint8Array.of(2).buffer))'), true);
for (const expression of [
    '_String_foldr((_, n) => n + 1, 0, "\\udc00")',
    '_String_any(_ => false, "\\udc00")',
    '_String_all(_ => true, "\\udc00")'
]) assert.throws(() => run(expression), { code: 'ERR_SCRIPT_EXECUTION_TIMEOUT' });

// pr-9/22 propose accepting these browser-only collections. The official kernel does not.
for (const name of ['TouchList', 'HTMLCollection', 'NodeList']) {
    run(`class ${name} {}; globalThis.${name} = ${name}`);
    assert.equal(run(`_Json_isArray(new ${name}())`), false);
}
assert.equal(run('_Json_isArray([1, 2])'), true);
assert.equal(run('_Json_isArray({0: 1, length: 1})'), false);

// pr-22/32 repair this private virtual-DOM helper, not Elm's public (==).
// Its official list traversal reads an undefined array length and therefore compares no children.
assert.equal(run('_Json_equality({$: "__1_ONE_OF", __decoders: {a: _Json_decodeInt, b: {}}}, {$: "__1_ONE_OF", __decoders: {a: _Json_decodeBool, b: {}}})'), true);
assert.equal(run('(() => { const f = x => x; return _Json_equality(_Json_mapMany(f, [_Json_decodeInt]), _Json_mapMany(f, [_Json_decodeBool])); })()'), false);
console.log('Pinned Elm janitor oracle: Bytes, bounded endless-loop probes, browser array-likes, decoder list/array equality passed.');
