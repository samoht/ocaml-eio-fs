open! Hermetic

let o_rdonly = 0x0
let o_rdwr = 0x2
let o_append = 0x400
let o_creat = 0x40
let o_directory = 0x10000
let o_excl = 0x80
let o_nofollow = 0x20000
let o_trunc = 0x200
let empty = 0
let ( + ) = ( lor )
let mem a b = a land b = a
