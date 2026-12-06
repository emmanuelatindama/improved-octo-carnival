"""Multiply every GIF frame delay by K (default 4) without re-encoding.

Patches the Graphic Control Extension delay fields by walking the GIF block
structure, so pixels/palettes are byte-identical. Applies to loose .gif files
and to every .gif inside a .pptx package.
"""
import sys, zipfile, shutil, glob, os, io

K = 4


def slow(data: bytes, k: int = K):
    out = bytearray(data[:13]); pos = 13
    if data[10] & 0x80:
        n = 3 * (2 ** ((data[10] & 7) + 1)); out += data[pos:pos + n]; pos += n
    delays = []
    while pos < len(data):
        b = data[pos]
        if b == 0x3B:
            out += data[pos:]; break
        if b == 0x21:
            label = data[pos + 1]; out += data[pos:pos + 2]; pos += 2
            if label == 0xF9:
                size = data[pos]
                blk = bytearray(data[pos:pos + 1 + size])
                d = blk[2] | (blk[3] << 8)
                d2 = min(65535, d * k)
                blk[2] = d2 & 0xFF; blk[3] = d2 >> 8
                delays.append((d, d2))
                out += blk; pos += 1 + size
            while True:
                sz = data[pos]; out += data[pos:pos + 1 + sz]; pos += 1 + sz
                if sz == 0:
                    break
        elif b == 0x2C:
            out += data[pos:pos + 10]; lp = data[pos + 9]; pos += 10
            if lp & 0x80:
                n = 3 * (2 ** ((lp & 7) + 1)); out += data[pos:pos + n]; pos += n
            out += data[pos:pos + 1]; pos += 1
            while True:
                sz = data[pos]; out += data[pos:pos + 1 + sz]; pos += 1 + sz
                if sz == 0:
                    break
        else:
            raise ValueError(f"unexpected block 0x{b:02X} at {pos}")
    return bytes(out), delays


def report(name, delays):
    if not delays:
        print(f"  {name}: no delays found"); return
    b = sorted({d for d, _ in delays}); a = sorted({d for _, d in delays})
    print(f"  {name}: {len(delays)} frames, delays(cs) {b} -> {a}")


def patch_file(path):
    data = open(path, "rb").read()
    new, delays = slow(data)
    open(path, "wb").write(new)
    report(os.path.basename(path), delays)


def patch_pptx(path):
    tmp = path + ".tmp"
    with zipfile.ZipFile(path) as zin, zipfile.ZipFile(tmp, "w") as zout:
        for info in zin.infolist():
            data = zin.read(info.filename)
            if info.filename.lower().endswith(".gif"):
                data, delays = slow(data)
                report(info.filename, delays)
            zout.writestr(info, data, compress_type=info.compress_type)
    shutil.move(tmp, path)


if __name__ == "__main__":
    for arg in sys.argv[1:]:
        print(arg)
        if arg.lower().endswith(".pptx"):
            patch_pptx(arg)
        elif os.path.isdir(arg):
            for g in sorted(glob.glob(os.path.join(arg, "*.gif"))):
                patch_file(g)
        else:
            patch_file(arg)
