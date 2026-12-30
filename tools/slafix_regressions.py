#!/usr/bin/env python3
"""Small native-only SLA regressions; full suites belong in GHA."""
import argparse
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[1]
CASES = {
    "extend_slice": (42, None),
    "update_box": (42, None),
    "dyn_borrow_escape": (None, "borrowed capture"),
    "dyn_borrow_alias": (None, "borrowed capture"),
    "dyn_borrow_vec": (None, "borrowed capture"),
    "dyn_borrow_struct": (None, "borrowed capture"),
    "dyn_borrow_local": (42, None),
    "dyn_owned_escape": (42, None),
    "update_box_rc": (42, None),
    "extend_slice_param": (42, None),
    "dyn_borrow_nested": (None, "borrowed capture"),
    "dyn_mut_escape": (None, "borrowed capture"),
    "update_refcell_rc": (42, None),
    "dyn_borrow_block": (None, "borrowed capture"),
    "dyn_borrow_outer_assign": (None, "borrowed capture"),
    "dyn_borrow_outer_vec": (None, "borrowed capture"),
    "dyn_owned_outer_assign": (42, None),
    "dyn_borrow_if_assign": (None, "borrowed capture"),
    "dyn_borrow_loop_assign": (None, "borrowed capture"),
    "dyn_borrow_forward": (None, "borrowed capture"),
    "dyn_owned_forward": (42, None),
    "dyn_drop_rc": (42, None),
    "dyn_drop_nested": (42, None),
    "dyn_drop_vec": (42, None),
    "dyn_drop_overwrite": (42, None),
    "dyn_drop_forward": (42, None),
    "dyn_drop_fresh_arg": (42, None),
    "dyn_drop_loop": (42, None),
    "dyn_drop_fn_item": (42, None),
    "dyn_drop_return": (42, None),
    "dyn_drop_struct_update": (42, None),
    "dyn_drop_borrow_param": (42, None),
    "deep_drop_box_param": (42, None),
    "deep_drop_refcell_param": (42, None),
    "deep_drop_box_vec": (42, None),
    "deep_drop_box_nested": (42, None),
    "deep_drop_fresh_param": (42, None),
    "deep_drop_forward": (42, None),
    "deep_drop_borrow_param": (42, None),
    "deep_drop_vec_copy": (42, None),
    "deep_drop_return": (42, None),
    "deep_drop_array_enum": (42, None),
    "deep_drop_fresh_loop": (42, None),
    "deep_drop_field_arg": (42, None),
    "deep_drop_param_overwrite": (42, None),
    "deep_drop_box_assign": (42, None),
    "deep_drop_refcell_return": (42, None),
    "dyn_call_alias": (42, None),
    "dyn_call_box": (42, None),
    "dyn_call_field": (42, None),
    "dyn_call_binder": (42, None),
    "dyn_summary_block": (None, "borrowed capture"),
    "dyn_summary_if": (None, "borrowed capture"),
    "dyn_summary_shadow": (None, "borrowed capture"),
    "dyn_summary_for": (None, "borrowed capture"),
    "dyn_summary_while": (None, "borrowed capture"),
    "dyn_summary_while_chain": (None, "borrowed capture"),
    "dyn_summary_local_shadow": (42, None),
    "dyn_summary_owned_block": (42, None),
    "dyn_summary_owned_if": (42, None),
    "dyn_summary_owned_for": (42, None),
    "dyn_summary_owned_shadow": (42, None),
    "vec_clear_rc": (42, None),
    "vec_clear_nested": (42, None),
    "vec_truncate_rc": (42, None),
    "vec_truncate_nested": (42, None),
    "bob_strict_u128": (42, None),
    "u128_expression_home": (42, None),
    "u128_typed_argument": (None, "expected a struct/enum value"),
    "bob_str_borrow": (42, None),
    "str_borrow_owned_reject": (None, "ref argument passed to plain parameter"),
    "trait_ref_item": (42, None),
    "trait_ref_io": (42, None),
    "trait_ref_self": (42, None),
    "trait_ref_mut": (42, None),
    "trait_ref_readonly_reject": (None, "has no method 'put_to'"),
    "trait_ref_shadow_reject": (None, "has no method 'put_to'"),
    "trait_ref_match_shadow_reject": (None, "has no method 'put_to'"),
    "trait_ref_ambiguous_reject": (None, "is ambiguous between trait impls"),
    "trait_ref_mut_return_reject": (None, "&mut return values are frozen"),
    "bob_box_str_borrow": (42, None),
    "box_str_borrow_nested": (42, None),
    "box_str_owned_reject": (None, "ref argument passed to plain parameter"),
    "box_str_mut_borrow_reject": (None, "ref argument passed to plain parameter"),
    "box_nonstr_borrow_reject": (None, "expected a string"),
    # S-2 (ruling 2026-12-30): compat-only &mut-self return downgrade
    "mutret_self_field": (42, None),
    "mutret_self_index": (42, None),
    "mutret_self_branch": (42, None),
    "mutret_self_forward": (42, None),
    "mutret_self_generic": (42, None),
    "mutret_native_reject": (None, "&mut return values are frozen"),
    "mutret_param_reject": (None, "provenance is not provably"),
    "mutret_mixed_reject": (None, "provenance is not provably"),
    "mutret_alias_reject": (None, "provenance is not provably"),
    "mutret_alias_pure_reject": (None, "provenance is not provably"),
    "mutret_local_reject": (None, "provenance is not provably"),
    "mutret_forward_other_reject": (None, "provenance is not provably"),
    "mutret_closure_reject": (None, "provenance is not provably"),
    "mutret_free_reject": (None, "&mut return values are frozen"),
    "mutret_static_reject": (None, "undefined variable 'G'"),
    "mutret_option_reject": (None, "wraps a &mut"),
    "mutret_option_native_reject": (None, "&mut fields are frozen"),
    "mutret_tuple_reject": (None, "wraps a &mut"),
    "mutret_struct_reject": (None, "wraps a &mut"),
    "mutret_vec_reject": (None, "wraps a &mut"),
    # bob wall cli.rt:132 words!(s, '\n'): char literal receiver
    "bob_char_literal_recv": (42, None),
    # bob wall cli.rt:166 cli.as_str().span(4, n)
    "bob_as_str_span": (42, None),
    # bob wall cli.rt:178 (10..25).contains(&k)
    "bob_range_contains": (42, None),
    # bob cli.rt:180: computed &String (get().ok_or_else()?) as string arg in compat
    "bob_w4_get_ok_or_else_try": (42, None),
    # bob cli.rt:213: Option == Some(&b'.') / == None in compat
    "bob_w5_opt_eq_some_ref": (42, None),
    # bob cli.rt:222: two ? on Result<_, Box<String>> in one fn (per-site err binder)
    "bob_w6_two_try_box_err": (42, None),
    # bob cli.rt:226: *(if c {&mut a} else {&mut b}) = v / match form in compat
    "bob_w7_deref_branch_assign": (42, None),
    # bob cli.rt:231: ? boxes Result<_,T> error into Result<_,Box<T>> (From) in compat
    "bob_w8_try_from_box": (42, None),
    # bob cli.rt:271: f(g()?) with Vec payload as Vec argument in compat
    "bob_w9_try_vec_arg": (42, None),
    # bob cli.rt:301: return <unit expr>; in a void fn in compat
    "bob_w10_return_unit_expr": (42, None),
    # bob cli.rt:351: Quoted(&m.mat.name, true) &String place into &str field in compat
    "bob_w11_ref_string_field_to_str": (42, None),
    # bob cli.rt:397: let mut x = None typed by Option struct field; Option.map closure takes expected payload in compat
    "bob_w12_none_let_struct_field_map": (42, None),
}


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", type=pathlib.Path,
                        default=ROOT / "_build/default/bin/main.exe")
    parser.add_argument("--run-prefix", default="",
                        help="wrapper for running x86-64 outputs on a "
                             "non-x86 host, e.g. qemu-x86_64")
    parser.add_argument("cases", nargs="*", choices=list(CASES))
    args = parser.parse_args()
    failed = 0
    with tempfile.TemporaryDirectory(prefix="slafix-native-") as directory:
        for name in args.cases or CASES:
            expected, diagnostic = CASES[name]
            binary = pathlib.Path(directory) / name
            source = ROOT / "test/slafix" / (name + ".sla")
            result = subprocess.run(
                [str(args.compiler.resolve()), "build", str(source),
                 "--cold", "-o", str(binary)], capture_output=True,
                text=True, encoding="utf-8", timeout=60)
            if diagnostic is not None:
                ok = result.returncode > 0 and diagnostic in result.stderr
                evidence = f"compile={result.returncode}, diagnostic={diagnostic!r}"
            elif result.returncode:
                ok = False
                evidence = f"compile={result.returncode}"
            else:
                run = subprocess.run(args.run_prefix.split() + [str(binary)], capture_output=True,
                                      text=True, encoding="utf-8", timeout=10)
                ok = (run.returncode == expected and run.stdout == ""
                      and run.stderr == "")
                if name.startswith("mutret_self_"):
                    # the downgrade must be explicit, with file:line
                    marker = f"warning: {source}:"
                    ok = ok and marker in result.stderr and \
                        "downgrade S-2" in result.stderr
                evidence = (f"native exit={run.returncode}, expected={expected}, "
                            f"stdout={run.stdout!r}, stderr={run.stderr!r}")
            print(f"{'PASS' if ok else 'FAIL'} {name}: {evidence}", flush=True)
            if not ok:
                failed += 1
                print(result.stderr[-4000:], flush=True)
    print(f"{len(args.cases or CASES) - failed} passed; {failed} failed", flush=True)
    return int(failed != 0)


if __name__ == "__main__":
    raise SystemExit(main())
