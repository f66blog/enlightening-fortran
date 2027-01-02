# Sends a program to a Linux that answers at a serial port with a shell, and runs it there, e.g. on the Metalio E-Ink4 Plus.
#
#   enfor -rv32linux -o hello hello.f90
#   python tools/linrun.py COM9 hello [arguments]
#
# The program stays in /tmp until the next start of Linux. If it reads from the keyboard, start it with python -m
# serial.tools.miniterm instead. Needs pyserial, which comes with esptool.
import base64, gzip, hashlib, os, re, sys, time
import serial

def until(port, what, seconds):
    '''what the other side sends, up to the pattern'''
    got, end = b'', time.time() + seconds
    while time.time() < end:
        got += port.read(port.in_waiting or 1)
        m = re.search(what, got)
        if m: return got, m
    sys.exit('no answer from the shell; the last it said: %r' % got[-200:])

def main():
    if len(sys.argv) < 3: sys.exit('usage: python linrun.py port program [arguments]')
    with open(sys.argv[2], 'rb') as f: data = f.read()
    name = '/tmp/' + (re.sub(r'[^A-Za-z0-9_.-]', '_', os.path.basename(sys.argv[2])) or 'program')
    port = serial.Serial()
    port.port, port.baudrate, port.timeout, port.write_timeout = sys.argv[1], 115200, 0.2, 10
    port.dtr = port.rts = False                      # these two would reset the chip
    port.open()
    count = 0
    def do(command, seconds=20):                     # one line; the shell says when it is done, and how it went
        nonlocal count
        count += 1
        port.write(('%s;echo "<$?:%d>"\n' % (command, count)).encode())
        got, m = until(port, rb'<(\d+):%d>' % count, seconds)
        return int(m[1]), got
    port.write(b'\x03\n')
    time.sleep(0.5)
    port.reset_input_buffer()
    do('stty -echo')
    packed = gzip.compress(data, 9)
    decode = do('echo QQ==|base64 -d|grep -q A')[0] == 0
    step = 540 if decode else 180
    if do(': >%s.gz' % name)[0]: sys.exit('the shell can not write to /tmp')
    for k in range(0, len(packed), step):
        part = packed[k:k+step]
        if decode: command = 'echo %s|base64 -d>>%s.gz' % (base64.b64encode(part).decode(), name)
        else: command = "printf '%s'>>%s.gz" % (''.join('\\%03o' % b for b in part), name)
        if do(command)[0]: sys.exit('the shell did not take the program')
        print('\rsending: %3d %%' % min(100, 100 * (k + step) // len(packed)), end='', flush=True)
    print()
    status, got = do('gunzip -f %s.gz&&chmod 755 %s&&md5sum %s' % (name, name, name), 60)
    if status or hashlib.md5(data).hexdigest().encode() not in got: sys.exit('it did not arrive as it was: %r' % got[-200:])
    print('it is there as', name)
    count += 1
    port.write(('%s;echo "<$?:%d>";stty echo\n' % (' '.join([name] + ["'%s'" % a.replace("'", "'\\''") for a in sys.argv[3:]]), count)).encode())
    done, got = re.compile(rb'<(\d+):%d>' % count), b''
    try:
        while True:
            got += port.read(port.in_waiting or 1)
            m = done.search(got)
            cut = m.start() if m else max(0, len(got) - 16)
            sys.stdout.write(got[:cut].decode('utf-8', 'replace').replace('\r\n', '\n')); sys.stdout.flush()
            if m: break
            got = got[cut:]
    except KeyboardInterrupt:
        port.write(b'\x03\nstty echo\n')
        sys.exit('stopped')
    if int(m[1]): print('(ended with %d)' % int(m[1]))

main()
