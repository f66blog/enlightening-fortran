# Shows what an ESP32-P4 says while it starts from its flash memory: resets the board and prints everything, for 20 seconds.
#   python p4log.py [port]                 the output is also added to p4log.txt
import sys, time

import serial
from serial.tools.list_ports import comports


def find():
    if len(sys.argv) > 1:
        return sys.argv[1]
    ports = [p.device for p in comports() if p.vid == 0x303A]
    return ports[0] if ports else None


def attach(reset):
    name = find()
    if not name:
        return None
    try:
        port = serial.Serial()
        port.port, port.baudrate, port.timeout = name, 115200, 0.05
        port.dtr = port.rts = False
        port.open()
        if reset:                              # dtr stays off: not the download mode
            port.rts = True
            port.dtr = False                   # Windows only sends the first line together with this one
            time.sleep(0.2)
            port.rts = False
            port.dtr = False
        return port
    except (OSError, serial.SerialException):
        return None


log = open('p4log.txt', 'ab')


def note(text):
    print('\n[%5.1f s] %s' % (time.time() - start, text), flush=True)
    log.write(('\r\n[%5.1f s] %s\r\n' % (time.time() - start, text)).encode())


start = time.time()
port, reset = None, True
note('waiting for the board')
while time.time() - start < 20:
    if port is None:
        port = attach(reset)
        if port is None:
            time.sleep(0.05)
            continue
        note('connected' + (', reset' if reset else ''))
        reset = False
    try:
        data = port.read(max(1, port.in_waiting))
    except (OSError, serial.SerialException):
        note('the connection is gone')
        try:
            port.close()
        except OSError:
            pass
        port = None
        continue
    if data:
        log.write(data)
        sys.stdout.write(data.decode('latin-1'))
        sys.stdout.flush()
note('end')
log.close()
