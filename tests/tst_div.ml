(* Check quotient-only operations against the full division with remainder. *)
let check a b =
  let q, r = Z.div_rem a b in
  let inexact = not (Z.equal r Z.zero) in
  let negative = Z.sign a <> Z.sign b in
  let test name op expected =
    let actual = op a b in
    if not (Z.equal actual expected) then
      failwith (Printf.sprintf "%s %s %s: expected %s, got %s"
                  name (Z.to_string a) (Z.to_string b)
                  (Z.to_string expected) (Z.to_string actual))
  in
  test "div" Z.div q;
  test "fdiv" Z.fdiv (if inexact && negative then Z.pred q else q);
  test "cdiv" Z.cdiv (if inexact && not negative then Z.succ q else q)

let signs a b =
  check a b;
  check (Z.neg a) b;
  check a (Z.neg b);
  check (Z.neg a) (Z.neg b)

let () =
  let limb n = Z.shift_left Z.one (n * Sys.word_size) in
  let limit = Z.of_int max_int in
  let quotients = [Z.zero; Z.one; Z.of_int 3; Z.pred limit; limit; Z.succ limit;
                   Z.pred (limb 1); limb 1] in
  (* Exact and nearly exact multiples can require all the low limbs.
     Rounding can move the result out of the immediate range. *)
  List.iter (fun n ->
    List.iter (fun b ->
      List.iter (fun q ->
        List.iter (fun r -> signs Z.(q * b + r) b)
          [Z.minus_one; Z.zero; Z.one; Z.shift_right b 1; Z.pred b]
      ) quotients
    ) [Z.succ (limb n); Z.pred (limb (n+1)); Z.(of_int 7 * limb n + limit)]
  ) [0; 1; 2; 5; 32];
  (* For prefix quotient 3, remainder 2 can be inconclusive while
     remainder 3 suffices even for the largest possible divisor tail. *)
  let low = limb 2 and y = Z.succ (limb 1) in
  List.iter (fun r ->
    let a = Z.((of_int 3 * y + of_int r) * low) in
    let b = Z.(y * low + (low - one)) in
    signs a b;
    signs Z.(a + (low - one)) b
  ) [2; 3; 4];
  (* For radix B, ceil((B^3 - 1) / B) = B^2.  The unguarded trial
     quotient B^2 - 1 would wrap to zero when rounded up. *)
  signs Z.(limb 3 - one) (limb 1);
  (* The leading quotient may be too large by more than one. *)
  signs Z.(limb 3 + limb 2) Z.(of_int 6 * limb 2 - one);
  (* After a multi-unit correction the prefix remainder is zero.
     The last limb still decides both exactness and rounding. *)
  let b = Z.(of_int 6 * limb 2 - limb 1 + one) in
  List.iter (fun r -> signs Z.(limit * b + r) b)
    [Z.minus_one; Z.zero; Z.one];
  (* Here the trial quotient exceeds the leading divisor limb, but
     only the last limb reveals that it is one too high. *)
  let b = Z.(of_int 5 * limb 3 + one) in
  signs Z.(limit * b - one) b;
  (* Rounding a large quotient can carry into a new limb. *)
  List.iter (fun b -> signs Z.(limb 3 * b - one) b)
    [Z.of_int 7; limb 2; Z.succ (limb 2); limb 9];
  (* Exercise both sides of the local remainder buffer limit, with
     quotients both shorter and longer than the divisor. *)
  List.iter (fun n ->
    let b = Z.(limb n - of_int 17) in
    List.iter (fun q ->
      List.iter (fun r -> signs Z.(q * b + r) b) [Z.minus_one; Z.zero; Z.one]
    ) [limb 2; limb n; limb (n+1)]
  ) [8; 9];
  signs (Z.of_int min_int) Z.one;
  List.iter (fun op ->
    try ignore (op (limb 3) Z.zero); assert false
    with Division_by_zero -> ()
  ) [Z.div; Z.fdiv; Z.cdiv]
