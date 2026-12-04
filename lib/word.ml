(******************************************************************************)
(*        256-bit integers: bounds and conversions of uint256 and int256       *)
(******************************************************************************)

(* tinysol represents integer values as arbitrary-precision integers (Zarith),
   and enforces the bounds of the Solidity types uint256 and int256 *)

let two_256 = Z.shift_left Z.one 256

(* uint256 ranges over [0, 2^256 - 1] *)
let uint_max = Z.pred two_256

(* int256 ranges over [-2^255, 2^255 - 1] *)
let int_max = Z.pred (Z.shift_left Z.one 255)
let int_min = Z.neg (Z.shift_left Z.one 255)

let fits_uint (n : Z.t) : bool = Z.sign n >= 0 && Z.leq n uint_max
let fits_int (n : Z.t) : bool = Z.leq int_min n && Z.leq n int_max

(* explicit conversions between int256 and uint256: as in Solidity, they
   reinterpret the two's complement representation, and never revert *)
let uint_of_int (n : Z.t) : Z.t = if Z.sign n < 0 then Z.add n two_256 else n
let int_of_uint (n : Z.t) : Z.t = if Z.gt n int_max then Z.sub n two_256 else n
