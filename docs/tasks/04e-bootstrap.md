# 4e. Trusted signatures and the vendored source graph

**Needs:** 04d. **Parallel with:** 04f. **Own:** `Bootstrap*.fs`, `library-signatures/`, catalog/vendor-inference tests and
project entries. **Read:** task 04; `kernel-types.md`; corpus B; vendored source modules and their package manifests.

Implement exactly `Bootstrap.load`, `Bootstrap.sources`, `Bootstrap.dependencies`, `Bootstrap.context`, `Bootstrap.policyKey`
and the opaque `Catalog` contract. Origins are explicit context inputs; policy keys permit immutable reconfiguration comparisons.
No caller reparses source text or gives a module authority based on its claimed name. This task can test resolution/inference
now; the complete checker/coverage proof is 04g, not an unfinished dependency on 04f.

- Validate pinned package versions, module exposure and dependency visibility; construct canonical module identities and
  the correct default/core primitive contexts. Context construction retains good edges beside bad imports and returns
  blocked inputs/problems so local independent checking can continue. It must not secretly scan/check every body per edit.
- Supply the reviewed fixed kernel-view inventory and nominal headers from data, not compiler conditionals. Distinct bag,
  HTTP and raw-JSON views stay distinct. Select views by authorised enclosing declaration before inference. Include qualified
  kernel references with no explicit kernel import, and private helper bodies. No universal casts or inferred fallback.
- Supply generic legacy manager-slot templates and port shape/payload policies. Validate header authority/slots/local arity;
  bind supplied values to symbolic external IDs. Do not skip manager helpers, register managers, or implement kernels.
- Keep signature provenance/source checksums with the catalog. Source/header mismatches and missing/extra views are explicit
  catalog errors. Fixture mutation authority is explicit and separate from the production package catalog.

**Tests first / done**

- Resolve/infer every module in `vendor/*/src`, including private source modules, and assert every exact public scheme in B.
  No list of exclusions beyond the already specified JavaScript/runtime boundary; no special treatment of exported bodies.
- All mutation, authority, raw-carrier, implicit-kernel and cross-view rejection tests in `kernel-types.md`; assert complete
  exact errors at the view use or catalog entry. A wrong byte-reader offset in a private helper is not silently trusted.
- Accepted ports have the exact declared schemes; invalid union/polymorphic/open-record/function payloads and ordinary-module
  ports have R011 goldens. Application kernel/effect declarations have exact R010s. Bad imports retain unrelated good work.
- A synthetic library using unrelated nominal names (`Parcel`, `Route`, `Engine`) and renamed slot data checks with exactly
  its declared schemes. Search compiler implementation files for the prohibited effect/program spellings from AGENTS;
  signature data and test fixtures are not implementation branches. A normal `type Token = Token` remains inhabited.
- Hash/inventory validation detects missing and unused owner keys. Tests never modify `vendor/`. No runtime or .NET assembly
  is needed. `mise run check` passes independently of 04f.
