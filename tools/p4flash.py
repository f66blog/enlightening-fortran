# Writes a program made with "enfor -esp32p4" into the flash memory of an ESP32-P4, so that it starts when the power comes, without
# another computer. What was there before is lost for the board, so it is saved into a file first.
#
#   pip install esptool
#   python p4flash.py program [port]                   saves the whole flash memory, if there is no file yet; then writes
#   python p4flash.py -restore FILE [port]             writes the saved contents back: everything is as before
#   python p4flash.py -image program                   only makes the two files that would be written
#
# port: COM5, /dev/cu.usbmodem101 ...; without it the board is looked for. The file with the old contents gets the name
# flash-<address of the chip>.bin and is written into the present directory. Keep it.
# Afterwards: python p4run.py -connect               to type commands. p4run.py program works as before, too.
#
# How it works: the program in ROM loads the parts for the internal memory from 2000h, like the bootloader that is usually there.
# The part for the external memory lies behind it; the program fetches it itself, see read_flash in rt/psram.c.
import hashlib, os, re, struct, subprocess, sys, tempfile, time

from p4run import is_s31, segments

START = 0x2000                                 # where the ROM of the ESP32-P4 looks
FLASH_AT = 12                                  # distance from the entry to flash_at in rt/bare32.s


def image(entry, parts):                       # the format of Espressif: header, segments, sum, hash
    parts = [(a, bytearray(d + b'\0' * (-len(d) % 4))) for a, d in parts]
    late = b''.join(bytes(d) for a, d in parts if a < 0x4FF40000)
    near = [(a, d) for a, d in parts if a >= 0x4FF40000]
    size = 24 + sum(8 + len(d) for _, d in near)
    size = (size | 15) + 1 + 32
    late_at = (START + size + 4095) & ~4095
    if late:
        for a, d in near:
            if a <= entry < a + len(d):
                if struct.unpack_from('<I', d, entry + FLASH_AT - a)[0] != 0:
                    sys.exit('this program was made with an older enfor')
                struct.pack_into('<I', d, entry + FLASH_AT - a, late_at)
    out = struct.pack('<4BI', 0xE9, len(near), 2, 0x40, entry)                       # DIO, 40 MHz, 16 MB
    out += struct.pack('<4BHBHH4xB', 0xEE, 0, 0, 0, 18, 0, 301, 0xFFFF, 1)           # chip 18, revision 3.1 and later
    check = 0xEF
    for a, d in near:
        out += struct.pack('<II', a, len(d)) + d
        for c in d:
            check ^= c
    out += b'\0' * (15 - len(out) % 16) + bytes([check])
    out += hashlib.sha256(out).digest()
    assert len(out) == size
    return out, late_at, late


HELP = '''
esptool has failed; nothing else is done. A board whose program ends at once cannot always be reached. Put it into the download
mode: hold the button BOOT (or the one for G0 or G35), press and release the one for the reset or connect the cable, then
release the first one. Then try again. The old contents of the flash memory are safe in the file.'''


def find():
    from serial.tools.list_ports import comports
    ports = [p.device for p in comports() if p.vid == 0x303A]
    return ports[0] if ports else None


def esptool(port, *words, read=False, last=False):       # last: then the board starts what is in its flash memory
    command = [sys.executable, '-m', 'esptool', '--chip', 'esp32p4', '--after', 'hard-reset' if last else 'no-reset']
    command += (['--port', port] if port else []) + list(words)
    for turn in range(5):
        if not port:                           # the number can change
            found = find()
            if found:
                command[5:5] = ['--port', found]
            else:
                print('no port of an ESP32-P4 is there; waiting', flush=True)
                time.sleep(3)
                continue
        print('esptool', ' '.join(words), '' if turn == 0 else '(again)', flush=True)
        try:
            r = subprocess.run(command, stdout=subprocess.PIPE if read else None, stderr=subprocess.STDOUT if read else None,
                               text=True, timeout=30 if read else None)
            if r.returncode == 0:
                return r.stdout
            if read:
                print(r.stdout)
        except subprocess.TimeoutExpired:
            print('the board does not answer within 30 seconds; is another program, like p4run.py, still using the port?')
        if not port:
            del command[5:7]
        time.sleep(1.5)
    sys.exit(HELP)


def main():
    words = sys.argv[1:]
    if len(words) not in (1, 2, 3) or words[0] == '-restore' and len(words) < 2:
        sys.exit('usage: python p4flash.py program [port], or -restore file [port], or -image program')
    if words[0] == '-restore':
        port = words[2] if len(words) > 2 else None
        if os.path.getsize(words[1]) < 0x100000:
            sys.exit('this is not a complete copy of the flash memory')
        esptool(port, 'write-flash', '--flash-mode', 'keep', '--flash-freq', 'keep', '--flash-size', 'keep', '0x0', words[1], last=True)
        print('The flash memory has its old contents again.')
        return
    only = words[0] == '-image'
    name = words[1] if only else words[0]
    with open(name, 'rb') as f:
        entry, parts = segments(f.read())
    if is_s31(parts):
        sys.exit('this program is for the ESP32-S31; it cannot be written into the flash memory yet, use p4run.py')
    first, late_at, late = image(entry, parts)
    if only:
        with open(name + '-2000.bin', 'wb') as f:
            f.write(first)
        with open(name + '-%x.bin' % late_at, 'wb') as f:
            f.write(late)
        print('%s-2000.bin, %s-%x.bin' % (name, name, late_at))
        return
    port = words[1] if len(words) > 1 else None
    text = esptool(port, 'flash-id', read=True)
    print(text)
    m = re.search(r'MAC:\s*([0-9a-f:]+)', text, re.I)
    n = re.search(r'Detected flash size:\s*(\d+)MB', text)
    if not m or not n:
        sys.exit('the flash memory does not answer; nothing is written')
    security = esptool(port, 'get-security-info', read=True)
    if re.search(r'(Secure Boot|Flash Encryption):\s*Enabled', security, re.I):
        print(security)
        sys.exit('the chip only starts signed or encrypted programs; nothing is written')
    size = int(n[1]) << 20
    old = 'flash-' + m[1].replace(':', '') + '.bin'
    if not os.path.exists(old) or os.path.getsize(old) != size:
        print('First the present contents, %d MB, are saved in %s; this takes some minutes.' % (int(n[1]), os.path.abspath(old)))
        esptool(port, 'read-flash', '0x0', hex(size), old + '.part')
        if os.path.getsize(old + '.part') != size:
            sys.exit('the copy is not complete; nothing is written')
        os.replace(old + '.part', old)
    print('The old contents are in', os.path.abspath(old))
    if input('Shall %s be written into the flash memory now? yes or no: ' % name).strip().lower() not in ('y', 'yes'):
        sys.exit('nothing is written')
    with tempfile.TemporaryDirectory() as d:
        a, b = os.path.join(d, 'first.bin'), os.path.join(d, 'late.bin')
        with open(a, 'wb') as f:
            f.write(first)
        with open(b, 'wb') as f:
            f.write(late)
        esptool(port, 'write-flash', '--flash-mode', 'keep', '--flash-freq', 'keep', '--flash-size', 'keep', hex(START), a,
                *([hex(late_at), b] if late else []), last=True)
    print('Ready. It starts by itself now; to type commands: python p4run.py -connect')
    print('To get the old contents back: python p4flash.py -restore', old)


if __name__ == '__main__':
    main()
