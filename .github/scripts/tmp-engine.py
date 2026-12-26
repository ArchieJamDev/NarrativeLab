import sys, pefile, struct, bisect, re, subprocess
from capstone import Cs, CS_ARCH_X86, CS_MODE_64
raw = open(sys.argv[1], "rb").read()
pe = pefile.PE(data=raw, fast_load=True)
img = pe.get_memory_mapped_image()
base = pe.OPTIONAL_HEADER.ImageBase
p, n = pe.FILE_HEADER.PointerToSymbolTable, pe.FILE_HEADER.NumberOfSymbols
strs = p + 18 * n
secs = [s.VirtualAddress for s in pe.sections]
sym = {}
i = 0
while i < n:
    e = raw[p + 18 * i: p + 18 * i + 18]
    v, sec, ty, cl, aux = struct.unpack("<IhHBB", e[8:])
    name = e[:8].rstrip(b"\0") if e[:4] != b"\0\0\0\0" else raw[strs + struct.unpack("<I", e[4:8])[0]:].split(b"\0", 1)[0][:300] if False else None
    if name is None:
        o = strs + struct.unpack("<I", e[4:8])[0]
        name = raw[o:raw.index(b"\0", o)]
    if 0 < sec <= len(secs) and (cl == 2 or cl == 3) and not name.startswith(b"."):
        sym.setdefault(secs[sec - 1] + v, name.decode("latin1"))
    i += 1 + aux
keys = sorted(sym)
def near(a):
    k = keys[bisect.bisect_right(keys, a) - 1]
    return sym[k] + ("+0x%x" % (a - k) if a != k else "")
addr = [0x2a0c56,0x1f5b66,0x3c0613,0x3bd356,0x1fba3a,0x1f9dbd,0x207260,0x1f9d5e,0x1fa09d,0x205f50,0x1fefc3,0x2a37a7,0x2a3abb,0x34274,0x423620,0x41f5d0,0x41dfb0,0x41dfc0,0x35d46,0x36240,0x362c8,0x35bea,0x3cddc0,0x42fa08,0x42fa30,0x42f560,0x42fa58,0x3ce5c0,0x3ceef0,0x3ceed0,0x357530,0x357380,0x357470,0x3572b0,0x25e507,0x298a68,0x298805,0x319ca,0x94a3,0xac975,0x27e54b,0x3259e,0x318e4,0x373bc2,0x364d45,0x3e979,0x31ccd,0x3c1340,0x12ee]
out = [hex(a) + " " + near(a) for a in addr]
print("\n".join(out))
def text(rva):
    m = re.match(rb"[\x20-\x7e\n]{3,300}", img[rva:rva + 301])
    return m.group(0).decode() if m else None
cs = Cs(CS_ARCH_X86, CS_MODE_64)
s, e = 0x32588, 0x32588 + 11089
for ins in cs.disasm(bytes(img[s:e]), s):
    if ins.address < 0x33c00: continue
    note = ""
    m = re.search(r"\[rip ([+-]) (0x[0-9a-f]+)\]", ins.op_str)
    if m:
        t = ins.address + ins.size + (1 if m.group(1) == "+" else -1) * int(m.group(2), 16)
        if 0 < t < len(img): note = repr(text(t)) + " " + near(t)
    elif ins.mnemonic in ("call",) and ins.op_str.startswith("0x"):
        note = near(int(ins.op_str, 16))
    if note or 0x34220 < ins.address < 0x342a0: print(hex(ins.address), ins.mnemonic, ins.op_str if not note else "", note[:260])
