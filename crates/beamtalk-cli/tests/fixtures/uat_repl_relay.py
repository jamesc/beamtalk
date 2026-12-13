# Verbatim copy of RELAY in jamesc/beamtalk-uat lib/repl.ts (read-only reference; BT-5971).
# uat's terminal for an interactive REPL: a ConPTY on Windows, pty.fork elsewhere.
import json, os, sys
spec = json.loads(sys.argv[1])
cmd, args, cwd = spec["cmd"], spec["args"], spec["cwd"]

def posix():
    import pty, select
    pid, fd = pty.fork()
    if pid == 0:
        os.chdir(cwd)
        os.execvpe(cmd, [cmd] + args, os.environ)
    inp, out = sys.stdin.fileno(), sys.stdout.fileno()
    fds = [fd, inp]
    while True:
        r, _, _ = select.select(fds, [], [], 0.2)
        if fd in r:
            try:
                d = os.read(fd, 65536)
            except OSError:
                d = b""
            if not d:
                break
            os.write(out, d)
        if inp in r:
            d = os.read(inp, 65536)
            if d:
                os.write(fd, d)
            else:
                fds.remove(inp)
    _, st = os.waitpid(pid, 0)
    code = os.waitstatus_to_exitcode(st)
    return code if code >= 0 else 128 - code

def windows():
    import ctypes, subprocess, threading
    from ctypes import wintypes as w
    k32 = ctypes.WinDLL("kernel32", use_last_error=True)
    def check(ok):
        if not ok:
            raise ctypes.WinError(ctypes.get_last_error())
    class COORD(ctypes.Structure):
        _fields_ = [("X", w.SHORT), ("Y", w.SHORT)]
    class STARTUPINFOW(ctypes.Structure):
        _fields_ = [("cb", w.DWORD), ("lpReserved", w.LPWSTR), ("lpDesktop", w.LPWSTR), ("lpTitle", w.LPWSTR),
                    ("dwX", w.DWORD), ("dwY", w.DWORD), ("dwXSize", w.DWORD), ("dwYSize", w.DWORD),
                    ("dwXCountChars", w.DWORD), ("dwYCountChars", w.DWORD), ("dwFillAttribute", w.DWORD),
                    ("dwFlags", w.DWORD), ("wShowWindow", w.WORD), ("cbReserved2", w.WORD),
                    ("lpReserved2", ctypes.c_void_p), ("hStdInput", w.HANDLE), ("hStdOutput", w.HANDLE),
                    ("hStdError", w.HANDLE)]
    class STARTUPINFOEXW(ctypes.Structure):
        _fields_ = [("StartupInfo", STARTUPINFOW), ("lpAttributeList", ctypes.c_void_p)]
    class PROCESS_INFORMATION(ctypes.Structure):
        _fields_ = [("hProcess", w.HANDLE), ("hThread", w.HANDLE), ("dwProcessId", w.DWORD), ("dwThreadId", w.DWORD)]
    k32.CreatePseudoConsole.argtypes = [COORD, w.HANDLE, w.HANDLE, w.DWORD, ctypes.POINTER(w.HANDLE)]
    k32.CreatePseudoConsole.restype = ctypes.c_long
    k32.ClosePseudoConsole.argtypes = [w.HANDLE]
    k32.InitializeProcThreadAttributeList.argtypes = [ctypes.c_void_p, w.DWORD, w.DWORD, ctypes.POINTER(ctypes.c_size_t)]
    k32.UpdateProcThreadAttribute.argtypes = [ctypes.c_void_p, w.DWORD, ctypes.c_size_t, ctypes.c_void_p, ctypes.c_size_t, ctypes.c_void_p, ctypes.c_void_p]
    k32.CreateProcessW.argtypes = [w.LPCWSTR, w.LPWSTR, ctypes.c_void_p, ctypes.c_void_p, w.BOOL, w.DWORD, ctypes.c_void_p, w.LPCWSTR, ctypes.c_void_p, ctypes.c_void_p]
    k32.ReadFile.argtypes = [w.HANDLE, ctypes.c_void_p, w.DWORD, ctypes.POINTER(w.DWORD), ctypes.c_void_p]
    k32.WriteFile.argtypes = [w.HANDLE, ctypes.c_void_p, w.DWORD, ctypes.POINTER(w.DWORD), ctypes.c_void_p]
    k32.WaitForSingleObject.argtypes = [w.HANDLE, w.DWORD]
    k32.GetExitCodeProcess.argtypes = [w.HANDLE, ctypes.POINTER(w.DWORD)]
    k32.CloseHandle.argtypes = [w.HANDLE]
    def pipe():
        r, wr = w.HANDLE(), w.HANDLE()
        check(k32.CreatePipe(ctypes.byref(r), ctypes.byref(wr), None, 0))
        return r, wr
    in_r, in_w = pipe()    # we write keystrokes to in_w; the console reads in_r
    out_r, out_w = pipe()  # the console renders to out_w; we read out_r
    hpc = w.HANDLE()
    hr = k32.CreatePseudoConsole(COORD(200, 50), in_r, out_w, 0, ctypes.byref(hpc))
    if hr != 0:
        raise OSError("CreatePseudoConsole failed: 0x%08x" % (hr & 0xFFFFFFFF))
    k32.CloseHandle(in_r)
    k32.CloseHandle(out_w)
    size = ctypes.c_size_t(0)
    k32.InitializeProcThreadAttributeList(None, 1, 0, ctypes.byref(size))
    attrs = (ctypes.c_byte * size.value)()
    check(k32.InitializeProcThreadAttributeList(attrs, 1, 0, ctypes.byref(size)))
    PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE = 0x00020016
    check(k32.UpdateProcThreadAttribute(attrs, 0, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, hpc, ctypes.sizeof(w.HANDLE), None, None))
    si = STARTUPINFOEXW()
    si.StartupInfo.cb = ctypes.sizeof(STARTUPINFOEXW)
    # STARTF_USESTDHANDLES with NULL handles: the child must not inherit our redirected
    # stdio; it gets the pseudo console's.
    si.StartupInfo.dwFlags = 0x100
    si.lpAttributeList = ctypes.cast(attrs, ctypes.c_void_p)
    pi = PROCESS_INFORMATION()
    line = ctypes.create_unicode_buffer(subprocess.list2cmdline([cmd] + args))
    EXTENDED_STARTUPINFO_PRESENT, CREATE_UNICODE_ENVIRONMENT = 0x00080000, 0x00000400
    check(k32.CreateProcessW(None, line, None, None, False, EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT, None, cwd, ctypes.byref(si), ctypes.byref(pi)))
    out = sys.stdout.buffer
    def read_console():
        buf = ctypes.create_string_buffer(65536)
        n = w.DWORD()
        while k32.ReadFile(out_r, buf, 65536, ctypes.byref(n), None) and n.value:
            out.write(buf.raw[: n.value])
            out.flush()
    def write_console():
        n = w.DWORD()
        while True:
            d = os.read(0, 65536)
            if not d or not k32.WriteFile(in_w, d, len(d), ctypes.byref(n), None):
                return
    reader = threading.Thread(target=read_console, daemon=True)
    reader.start()
    threading.Thread(target=write_console, daemon=True).start()
    k32.WaitForSingleObject(pi.hProcess, 0xFFFFFFFF)
    code = w.DWORD()
    k32.GetExitCodeProcess(pi.hProcess, ctypes.byref(code))
    # Closing the console flushes its last frame and ends the reader; drain it first.
    k32.ClosePseudoConsole(hpc)
    reader.join(10)
    return code.value

sys.exit(windows() if os.name == "nt" else posix())
