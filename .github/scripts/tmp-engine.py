import sys, pefile, struct, bisect, re
from capstone import Cs, CS_ARCH_X86, CS_MODE_64
pe = pefile.PE(sys.argv[1], fast_load=True)
print("timestamp", hex(pe.FILE_HEADER.TimeDateStamp), "symbols", pe.FILE_HEADER.NumberOfSymbols)
img = pe.get_memory_mapped_image()
base = pe.OPTIONAL_HEADER.ImageBase
d = pe.OPTIONAL_HEADER.DATA_DIRECTORY[3]
fn = sorted(struct.unpack_from("<III", img, d.VirtualAddress + 12 * i)[:2] for i in range(d.Size // 12))
starts = [f[0] for f in fn]
def text(rva):
    m = re.match(rb"[\x20-\x7e\n]{4,300}", img[rva:rva + 301])
    return m.group(0).decode() if m else None
cs = Cs(CS_ARCH_X86, CS_MODE_64)
addr = [0x2a0c56,0x1f5b66,0x3c0613,0x3bd356,0x1fba3a,0x1f9dbd,0x207260,0x1f9d5e,0x1fa09d,0x205f50,0x1fefc3,0x2a37a7,0x2a3abb,0x34274,0x35d46,0x36240,0x362c8,0x35bea,0x25e507,0x298a68,0x298805,0x319ca,0x94a3,0xac975,0x27e54b,0x27e0a3,0x27f89e,0xdff52,0x6f48c,0x34e7,0x277577,0x277907,0x9e584,0x3259e,0x318e4,0x31a60,0x3e979,0x31ccd,0x12ee,0x1406]
for a in addr:
    i = bisect.bisect_right(starts, a) - 1
    s, e = fn[i]
    print("==", hex(a), "function", hex(s), "size", e - s)
    n = 0
    for ins in cs.disasm(bytes(img[s:e]), s):
        m = re.search(r"\[rip ([+-]) (0x[0-9a-f]+)\]", ins.op_str)
        if m:
            t = ins.address + ins.size + (1 if m.group(1) == "+" else -1) * int(m.group(2), 16)
            if 0 < t < len(img) and text(t) and n < 40:
                n += 1
                print("   ", hex(ins.address), ins.mnemonic, repr(text(t))[:300])
for a in [0x423620,0x41f5d0,0x41dfb0,0x41dfc0,0x42fa08,0x42fa30,0x42f560,0x3cddc0,0x42fa58,0x3ce5c0,0x3ceef0,0x3ceed0,0x373bc2,0x37dc6,0x40bb0a,0x364d45]:
    b = bytes(img[a:a + 48]); print("data", hex(a), b[:24].hex(), repr(text(a)), [repr(text(v - base)) for v in struct.unpack("<3Q", b[:24]) if base < v < base + len(img)])
