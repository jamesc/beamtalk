# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# TEMPORARY (BT-6821): what kqueue, poll and select say about a FIFO at end of file.
import os, select
def fresh(data):
    if os.path.exists("kqf"): os.unlink("kqf")
    os.mkfifo("kqf")
    r = os.open("kqf", os.O_RDONLY | os.O_NONBLOCK); w = os.open("kqf", os.O_WRONLY)
    if data: os.write(w, data)
    return r, w
def kq(r, k=None):
    k = k or select.kqueue()
    ev = k.control([select.kevent(r, select.KQ_FILTER_READ, select.KQ_EV_ADD)], 4, 0.5)
    return k, [("EOF" if e.flags & select.KQ_EV_EOF else "-", e.data) for e in ev]
r, w = fresh(b"cdef"); os.close(w)
print("writer closed, 4 bytes left  : kqueue", kq(r)[1])
os.read(r, 10)
print("writer closed, drained       : kqueue(new)", kq(r)[1])
p = select.poll(); p.register(r, select.POLLIN); print("   poll", p.poll(500), "select", select.select([r], [], [], .5)[0], "read", os.read(r, 5))
r, w = fresh(b""); k, e = kq(r); print("open writer, empty           : kqueue", e)
os.close(w); print("then the writer closes       : kqueue", [(hex(x.flags), x.data) for x in k.control(None, 4, 0.5)], "read", os.read(r, 5))
r, w = os.pipe(); os.close(w); print("anonymous pipe, writer closed: kqueue", kq(r)[1])
