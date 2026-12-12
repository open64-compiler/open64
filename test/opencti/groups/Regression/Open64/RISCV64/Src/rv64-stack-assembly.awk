# Recover effective frame displacements from the fixture's address sequences.
# Check the compiler-generated spill and reload against the local slot.
function signed_word(n) {
    if (n >= 2147483648) return n - 4294967296
    if (n < -2147483648) return n + 4294967296
    return n
}

/^lui t0,[0-9]+$/ {
    split($0, fields, /[ ,]+/)
    scratch = signed_word(fields[3] * 4096)
    materialized = 1
    address = 0
    next
}
/^addiw t0,t0,-?[0-9]+$/ {
    if (!materialized || address) bad = 1
    split($0, fields, /[ ,]+/)
    scratch = signed_word(scratch + fields[4])
    next
}
/^add sp,sp,t0$/ {
    if (!materialized || address) bad = 1
    if (scratch < 0 && adjustments == 0) {
        frame = -scratch
    } else if (scratch != frame || adjustments != 1 || access != 4) {
        bad = 1
    }
    adjustments++
    materialized = 0
    next
}
/^add t0,sp,t0$/ {
    if (!materialized || address || adjustments != 1) bad = 1
    address = 1
    next
}
/^(ld|sd) [a-z0-9]+,0\(t0\)$/ {
    if (!address || adjustments != 1 || scratch < 0 || scratch + 8 > frame ||
        scratch % 8 != 0) bad = 1
    split($0, fields, /[ ,()]+/)
    position[++access] = scratch
    mnemonic[access] = fields[1]
    reg[access] = fields[2]
    address = 0
    materialized = 0
    next
}
/^(addi (t1|t2|a0),(a0|a1|t1|t2),0|(add|xor|mul) (t1|t2),(t1|t2),(t1|t2))$/ {
    next
}
/^jalr zero,0\(ra\)$/ {
    returns++
    if (adjustments != 2) bad = 1
    next
}
{ bad = 1 }
END {
    if (bad || adjustments != 2 || returns != 1 || access != 4 ||
        frame <= 2047 || frame % 16 != 0 || position[2] <= 2047 ||
        position[1] != position[3] || position[2] != position[4] ||
        position[1] == position[2] || mnemonic[1] != "sd" || mnemonic[2] != "sd" ||
        mnemonic[3] != "ld" || mnemonic[4] != "ld" ||
        reg[1] != "a0" || reg[2] != "t1" || reg[4] != "t1") {
        print "Unexpected RV64 frame or spill layout"
        exit 1
    }
    printf "ABI-aligned frame: %d bytes\n", frame
    printf "Local element: %d(sp)\n", position[1]
    printf "Register spill and reload: %d(sp)\n", position[2]
}
