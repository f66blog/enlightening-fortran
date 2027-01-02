# Loads a program made with "enfor -esp32p4" into the internal memory of an ESP32-P4 and starts it, or one made with
# "enfor -esp32s31" into that of an ESP32-S31 (esptool 5.4 or newer). Nothing is written to the
# flash memory: after a reset the board does what it did before.
#
#   pip install esptool
#   python p4run.py -connect [port]         talks to a program that is running already, see p4flash.py
#   python p4run.py program [port]          port: COM5, /dev/cu.usbmodem101 ...; without it esptool looks for the board
#
# The board must be connected by its USB Serial/JTAG port (CoreP4X: "Debug"). If it is not found, put it into download mode
# first. The output of the program appears here, what is typed goes to the program after Enter (ctrl-D: end of the input).
# A program that sends character 5 (samples/shell.f90) gets every key at once and shows it itself.
# The exit code of the program is the one of this script.
import atexit, struct, sys, threading, time

keys = threading.Event()                      # the program wants every key


def is_s31(parts):
    return all(0x2F010000 <= a < a + len(d) <= 0x2F069000 for a, d in parts)


def segments(data):                            # the parts of the ELF file: address, bytes
    if data[:5] != b'\x7fELF\x01' or struct.unpack_from('<H', data, 18)[0] != 243:
        sys.exit('this is not a program for RISC-V with 32 bits (option -esp32p4)')
    entry, table = struct.unpack_from('<II', data, 24)
    count = struct.unpack_from('<H', data, 44)[0]
    parts = []
    for k in range(count):
        kind, place, address, _, size = struct.unpack_from('<5I', data, table + 32 * k)
        if kind == 1 and size:
            parts.append((address, data[place:place + size]))
    if not is_s31(parts) and not all(0x4FF40000 <= a < 0x4FFA0000 or 0x48000000 <= a < 0x4A000000 for a, _ in parts):
        sys.exit('this program is for another computer (use the option -esp32p4 or -esp32s31)')
    return entry, parts


def load(esp, entry, parts):
    block = esp.ESP_RAM_BLOCK
    for address, data in parts:
        data += b'\0' * (-len(data) % 4)
        esp.mem_begin(len(data), (len(data) + block - 1) // block, block, address)
        for n, at in enumerate(range(0, len(data), block)):
            esp.mem_block(data[at:at + block], n)
    esp.mem_finish(entry)


def send_late(port, parts, out):               # what belongs into the external memory, as soon as the program has started it
    for address, data in parts:
        end = time.time() + 10
        while (c := port.read(1)) != b'\x02':
            out.write(c)
            out.flush()
            if c == b'\x04' or time.time() > end:
                sys.exit('the program did not ask for its second part')
        for at in range(0, len(data), 4096):
            port.write(data[at:at + 4096])
        port.flush()


def show(port, out):                           # until the program sends 4 and its exit code
    ended = begun = False
    while True:
        text = port.read(max(1, port.in_waiting))
        if not begun:                          # the program may have asked twice, see send_late
            text = text.lstrip(b'\x02')
            begun = bool(text)
        for c in text:
            if ended:
                return c
            if c == 4:
                ended = True
            elif c == 5 and sys.stdin.isatty():
                keys.set()
            else:
                out.write(bytes([c]))
        out.flush()


def windows_key():                             # None: nothing is typed; special keys as terminals send them
    import msvcrt
    if not msvcrt.kbhit():
        return None
    c = msvcrt.getwch()
    if c in '\0\xe0':                         # the second half is always there, but kbhit does not see it
        return {'H': '\x1b[A', 'P': '\x1b[B', 'M': '\x1b[C', 'K': '\x1b[D', 'G': '\x1b[H', 'O': '\x1b[F',
                'S': '\x1b[3~'}.get(msvcrt.getwch(), '')
    return c


def typing():                                  # True: at least one key is there
    if sys.platform == 'win32':
        import msvcrt
        time.sleep(0.01)
        return msvcrt.kbhit()
    import select
    return bool(select.select([sys.stdin], [], [], 0.02)[0])


def send(port, text):
    port.write(text.encode('ascii', 'replace'))


def keyboard(port):
    port.write(b'\x05')                       # the program must not show the input again
    if sys.stdin.isatty():
        while not keys.is_set():               # lines, until the program asks for keys
            if typing():
                line = sys.stdin.readline()
                if not line:
                    port.write(b'\x04')
                    return
                port.write(line.rstrip('\r\n').encode('latin-1', 'replace') + b'\r')
        port.write(b'\x06')
        if sys.platform != 'win32':
            import os, termios, tty
            old = termios.tcgetattr(sys.stdin)
            atexit.register(termios.tcsetattr, sys.stdin, termios.TCSADRAIN, old)
            tty.setcbreak(sys.stdin)           # ctrl-C still ends this program
            while True:
                send(port, os.read(sys.stdin.fileno(), 256).decode('utf-8', 'replace'))
        while True:
            c = windows_key()
            if c is None:
                time.sleep(0.01)
            elif c == '\x03':
                import _thread
                _thread.interrupt_main()
                return
            elif c:
                send(port, c)
    for line in sys.stdin:
        port.write(line.rstrip('\r\n').encode('latin-1', 'replace') + b'\r')
    port.write(b'\x04')


def typist(port):
    import serial
    try:
        keyboard(port)
    except serial.SerialTimeoutException:
        print('\nThe program on the board does not read what is typed; it seems to have stopped. ctrl-C ends this one.', flush=True)
    except (OSError, serial.SerialException):
        print('\nThe connection is gone. ctrl-C ends this program.', flush=True)


def find_port():
    if len(sys.argv) == 3:
        return sys.argv[2]
    from serial.tools.list_ports import comports
    ports = [p.device for p in comports() if p.vid == 0x303A]
    if len(ports) != 1:
        sys.exit('name the port; found: ' + (' '.join(ports) or 'none of Espressif'))
    return ports[0]


def talk(port):
    port.timeout = 0.05
    port.write_timeout = 2                     # otherwise not even ctrl-C ends this when the program does not read
    threading.Thread(target=typist, args=(port,), daemon=True).start()
    try:
        code = show(port, sys.stdout.buffer)
    except KeyboardInterrupt:
        code = 130
    port.close()
    sys.exit(code)


def connect():                                 # without a reset: that is what the two control lines would do
    import serial
    port = serial.Serial()
    port.port = find_port()
    port.baudrate = 115200
    port.dtr = port.rts = False
    port.open()
    print('connected to', port.port, '- ctrl-C ends this program, not the other one', flush=True)
    if sys.stdin.isatty():
        keys.set()
    talk(port)


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit('usage: python p4run.py program [port], or python p4run.py -connect [port]')
    if sys.argv[1] == '-connect':
        connect()
    with open(sys.argv[1], 'rb') as f:
        entry, parts = segments(f.read())
    try:
        from esptool.cmds import detect_chip
        import esptool
    except ImportError:
        sys.exit('esptool 5 is missing: pip install esptool')
    esp = detect_chip(find_port())
    chip = 'ESP32-S31' if is_s31(parts) else 'ESP32-P4'
    if esp.CHIP_NAME != chip:
        sys.exit('this is an ' + esp.CHIP_NAME + ', but the program is for the ' + chip)
    print(esp.get_chip_description(), '-', sum(len(d) for _, d in parts), 'bytes', flush=True)
    load(esp, entry, [p for p in parts if is_s31([p]) or p[0] >= 0x4FF40000])
    port = esp._port
    port.timeout = 0.05
    send_late(port, [p for p in parts if not is_s31([p]) and p[0] < 0x4FF40000], sys.stdout.buffer)
    talk(port)


if __name__ == '__main__':
    main()
