# Makes a picture that is the web page of Enlightening Fortran, too: rename enfor.png to enfor.html and open it in a browser.
#   python3 build_png.py [card.ppm [../index.html [enfor.png]]]        card.ppm: see card.f90; needs nothing but Python
#
# The page is in a text chunk (tEXt) behind the header of the picture. A program for pictures skips it. A browser takes
# the bytes before it for text, runs the script and does not look at the rest, which is in an unfinished comment <!--
# After loading, the script replaces everything, also the bytes at the start, with the page. The page is there in ASCII only.
import json, re, struct, sys, zlib

names = sys.argv[1:] + ['card.ppm', '../index.html', 'enfor.png'][len(sys.argv) - 1:]


def chunk(kind, data):
    return struct.pack('>I', len(data)) + kind + data + struct.pack('>I', zlib.crc32(kind + data))


def rows(w, h, pixels):                         # each row with the filter that has the smallest sum
    before = bytes(3 * w)
    for y in range(h):
        row = pixels[3 * w * y:3 * w * (y + 1)]
        left = bytes(3) + row[:-3]
        corner = bytes(3) + before[:-3]
        tries = [row, bytes((a - b) & 255 for a, b in zip(row, left)), bytes((a - b) & 255 for a, b in zip(row, before)),
                 bytes((a - (b + c) // 2) & 255 for a, b, c in zip(row, left, before)),
                 bytes((a - paeth(b, c, d)) & 255 for a, b, c, d in zip(row, left, before, corner))]
        k = min(range(5), key=lambda k: sum(min(v, 256 - v) for v in tries[k]))
        yield bytes([k]) + tries[k]
        before = row


def paeth(a, b, c):
    p, q, r = abs(b - c), abs(a - c), abs(a + b - 2 * c)
    return a if p <= q and p <= r else b if q <= r else c


ppm = open(names[0], 'rb').read()
m = re.match(rb'P6\s+(\d+)\s+(\d+)\s+255\s', ppm)
w, h = int(m[1]), int(m[2])
page = open(names[1], encoding='utf-8').read()
text = json.dumps(page).replace('<', '\\x3C').replace('\x7f', '\\x7F')         # so there is no </script> or <!-- in it
html = ('Enlightening Fortran\0'                                               # the keyword of the chunk
        '<!DOCTYPE html><meta charset="utf-8"><title>Enlightening Fortran</title>'
        '<style>html{background:#0a130f;font-size:0;color:transparent}</style>'
        '<script>addEventListener("load",function(){var p=' + text + ';'
        'document.open();document.write(p);document.close()})</script><!--')
image = zlib.compress(b''.join(rows(w, h, ppm[m.end():])), 9)
rest = b''.join(chunk(b'IDAT', image[k:k + 65536]) for k in range(0, len(image), 65536)) + chunk(b'IEND', b'')
data = html.encode('ascii')
out = b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 2, 0, 0, 0)) + chunk(b'tEXt', data) + rest
hidden = out[out.rindex(b'<!--', 0, 41 + len(data)) + 4:]                      # would the browser see an end of the comment?
if b'-->' in hidden or b'--!>' in hidden or hidden[:1] == b'>' or hidden[:2] == b'->':
    sys.exit('the picture contains the end of a comment by chance; change it a little')
open(names[2], 'wb').write(out)
print(names[2], len(out), 'bytes, the picture alone', len(out) - len(data) - 12)
