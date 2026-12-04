# eqwalizer_support (local copy)

Copy of the `eqwalizer_support` library from
https://github.com/WhatsApp/erlang-language-platform/tree/main/eqwalizer/eqwalizer_support
(`eqwalizer_specs.erl` at commit `96145c9ed6`, 2026-12-01), used only by
ELP/eqWAlizer through `.elp.toml`. It is not built by the Wings makefiles.

ELP uses this copy instead of the one it bundles. The local changes in
`src/eqwalizer_specs.erl` are:

- The block after `%% -------- array --------`: specs for the `array`
  functions that take `array:array()` instead of `array(Type)`. With the
  OTP 29 `array` type, eqWAlizer hangs on calls checked against
  `array(Type)` (the module fails with "receiving message" after about
  4 minutes).
- `'wx_object:call'/2,3` returns `dynamic()` instead of `term()`, as the
  upstream overrides of `gen_server:call/2,3` and `gen_statem:call/2,3`
  do: the reply type depends on the request.
- `'wx:batch'/1`, `'wx:foreach'/2`, `'wx:map'/2`, `'wx:foldl'/3` and
  `'wx:foldr'/3` get the specs of the `lists` functions they wrap (OTP
  specs them with `function()` and `term()`).
- `'erlang:list_to_tuple'/1` returns `dynamic()` instead of `tuple()`.
  eqWAlizer types `element(N, T)` with a non-literal `N` as the union of
  the element types of `T`, which is `term()` for a plain `tuple()`; the
  common `element(V+1, list_to_tuple(Vs))` vertex-table lookup then
  fails. With `dynamic()` such lookups are trusted (not checked).
- `'sofs:to_external'/1` returns `dynamic()` instead of
  `external_set()` (which is `term()`), so the element types are not
  lost on every `sofs` round trip; the caller's use decides.
- `'sofs:from_external'/2` returns `dynamic()` instead of `anyset()`.
  The real result is `a_set()` or `ordset()` depending on the type
  argument, which a spec cannot express, and no function needing a
  relation, family or set of sets accepts `anyset()`. Rewriting the
  calls as `sofs:relation/2` would type them, but sorts again: 325 ms
  against 19 ms for 300,000 edges in `wings_we_build`. Neither type
  checks the real precondition of `from_external/2`: a sorted list
  without duplicates. All 44 calls were reviewed on 2026-12-05; the two
  with unsorted input (`wings_face_cmd:do_bridge/10` and the dragged
  vertices in `wings_draw:split_2/3`) are fixed.

Remove the `array` block once the upstream library or OTP's `array` type
is fixed. When updating, copy the upstream files again and re-add the
local changes.

Licensed under MIT or Apache-2.0, see `LICENSE-MIT` and `LICENSE-APACHE`.
