(* Regression tests for the direct .o parser/encoder
   (Obj_parse / Obj_encode).  Standalone: run
   ./_build/default/test/obj_encode_test.exe *)

let failures = ref 0

let check name cond =
  if cond then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s\n%!" name
  end

let ascii_bytes src =
  match Obj_parse.parse src with
  | Error fb -> Error fb.Obj_parse.fb_why
  | Ok items ->
      let rec go = function
        | [] -> Error "no .ascii found"
        | Obj_parse.Directive (Obj_parse.D_ascii b) :: _ -> Ok b
        | _ :: r -> go r
      in
      go items

let () =
  (* strip_comment escaped-quote defect (muse relay 66463):
     an escaped quote inside .ascii must not end the string,
     so a following # is data, not a comment start. *)
  check "ascii escaped quote then hash"
    (ascii_bytes "    .ascii \"a\\\"#b\"\n" = Ok "a\"#b");
  check "ascii escaped backslash then hash inside"
    (ascii_bytes "    .ascii \"a\\\\#b\"\n" = Ok "a\\#b");
  check "ascii hash only"
    (ascii_bytes "    .ascii \"#not comment\"\n" = Ok "#not comment");
  check "ascii then real comment"
    (ascii_bytes "    .ascii \"x\" # comment\n" = Ok "x");
  check "ascii trailing escaped backslash then comment"
    (ascii_bytes "    .ascii \"a\\\\\" # comment\n" = Ok "a\\");
  check "ascii octal escape then hash"
    (ascii_bytes "    .ascii \"a\\012#b\"\n" = Ok "a\n#b");
  (* whole-unit fallback: unknown shape is Error, never partial *)
  check "unknown mnemonic falls back"
    (match
       Obj_encode.encode_string
         ".intel_syntax noprefix\n.text\nh:\n    vaddpd ymm0, ymm1, ymm2\n"
     with
     | Error _ -> true
     | Ok _ -> false);
  (* minimal direct encode produces an ELF relocatable *)
  check "minimal encode is ELF"
    (match
       Obj_encode.encode_string
         (".intel_syntax noprefix\n.text\n.globl f\nf:\n"
          ^ "    lea rax, [rip + msg]\n    ret\n"
          ^ "    .section .rodata\nmsg:\n    .ascii \"a\\\"#b\"\n"
          ^ "    .section .note.GNU-stack,\"\",@progbits\n")
     with
     | Ok bytes ->
         String.length bytes > 64
         && String.sub bytes 0 4 = "\x7fELF"
     | Error _ -> false);
  if !failures > 0 then begin
    Printf.printf "%d failures\n%!" !failures;
    exit 1
  end else
    Printf.printf "all obj_encode tests passed\n%!"
