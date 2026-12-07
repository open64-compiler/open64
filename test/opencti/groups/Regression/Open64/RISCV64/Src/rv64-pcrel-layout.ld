ENTRY(_start)

PHDRS
{
    /* Keep this freestanding fixture in one load segment for the pinned
       QEMU worker. The test updates the data between reads. */
    image PT_LOAD FILEHDR PHDRS FLAGS(7);
}

SECTIONS
{
    /* Keep the two AUIPC sites on opposite sides of the same word.
       The displacements exercise HI20 rounding with opposite LO12 signs. */
    .text.before 0x11000 : { pcrel-before.o(.text) } :image
    .data 0x12800 : { *(.data) } :image
    .text.after 0x14004 : { pcrel-after.o(.text) *(.text.start) } :image
}
