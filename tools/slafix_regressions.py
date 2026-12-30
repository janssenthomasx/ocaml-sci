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
    "borrow_escape_rc_return": (None, "error.BorrowEscape"),
    "borrow_escape_box_return": (None, "error.BorrowEscape"),
    "borrow_escape_store": (None, "error.BorrowEscape"),
    "borrow_escape_asstr_return": (None, "error.BorrowEscape"),
    "borrow_escape_local_use": (42, None),
    "borrow_escape_self_view": (42, None),
    # S-2 (ruling 2026-12-30 09:12 CST): bare &mut return sourced from the
    # &mut self receiver is a rattle_compat downgrade; everything else stays
    # frozen.  epoch86 audit: alias laundering and wrapped returns closed.
    "mutret_self_field": (42, None),
    "mutret_self_forward": (42, None),
    "mutret_self_generic": (42, None),
    "mutret_native_reject": (None, "&mut return values are frozen"),
    "mutret_param_reject": (None, "&mut return values are frozen"),
    "mutret_alias_reassign_reject": (None, "&mut return values are frozen"),
    "mutret_alias_shadow_reject": (None, "&mut return values are frozen"),
    "mutret_wrap_option_param_reject": (None, "wraps a &mut"),
    "mutret_wrap_tuple_local_reject": (None, "wraps a &mut"),
    "mutret_wrap_struct_param_reject": (None, "wraps a &mut"),
    "mutret_wrap_option_self_reject": (None, "wraps a &mut"),
    "mutret_wrap_native_reject": (None, "&mut fields are frozen"),
    # &st("..") against &String borrows the temporary's (ptr, len) pair;
    # c4383ae spilled only the ptr and the callee read len 0 (silent).
    "ref_temp_string_arg": (42, None),
    # Option/Result ==: the payload compares only when both sides hold that
    # variant; c4383ae dereferenced the uninitialised None payload
    # (Option<&u8> == None / first() of "" == Some(&b'.') segfaulted).
    "opt_ref_eq_none": (42, None),
    "result_eq_variant_payload": (42, None),
    "opt_nested_eq": (42, None),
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
