//! Socket, selector and file channel natives: sun.nio.ch (libnio) and the
//! java.net natives they rest on (libnet). IPv4 only: isIPv6Supported is
//! false, so the JDK never asks for AF_INET6 sockets.
use crate::natives::{Entry, NOOP, ONE, ZERO};
use crate::natives_io::io_error;
use crate::offset;
use crate::sys::{describe, errno};
use crate::threads;
use crate::types::*;
use crate::vm::*;
use libc::{c_int, pollfd, sockaddr_in};
use std::ffi::CStr;
use std::io::Error;
use std::net::{IpAddr, Ipv4Addr, ToSocketAddrs};

macro_rules! names {
    ($($m:ident $class:literal)*) => { $(macro_rules! $m { ($s:expr) => { concat!($class, ".", $s) } })* };
}
names! {
    io "sun/nio/ch/IOUtil"
    fd "sun/nio/ch/FileDispatcherImpl"
    net "sun/nio/ch/Net"
    ea "sun/nio/ch/EPollArrayWrapper"
    ep "sun/nio/ch/EPoll"
    ext "sun/net/ExtendedOptionsImpl"
    ps "java/net/PlainSocketImpl"
    ni "java/net/NetworkInterface"
}

const INTERRUPT_FD: NativeFn = |_, a| {
    let b = 1u8;
    call_now(|| unsafe { libc::write(a.i(0), &b as *const u8 as *const _, 1) as i64 }).map_err(io_error)?;
    Ok(0)
};
const EVENT_SIZE: NativeFn = |_, _| Ok(size_of::<libc::epoll_event>() as u64);
const DATA_OFFSET: NativeFn = |_, _| Ok(std::mem::offset_of!(libc::epoll_event, u64) as u64);
const EPOLL_CREATE: NativeFn = |_, _| Ok(call_now(|| unsafe { libc::epoll_create1(libc::EPOLL_CLOEXEC) as i64 }).map_err(io_error)? as u64);

pub const ENTRIES: &[Entry] = &[
    // ---- IOUtil
    (io!("initIDs()V"), NOOP),
    (io!("randomBytes([B)Z"), ZERO),
    (io!("makePipe(Z)J"), |_, a| {
        let mut p = [0; 2];
        let flags = libc::O_CLOEXEC | if a.z(0) { 0 } else { libc::O_NONBLOCK };
        call_now(|| unsafe { libc::pipe2(p.as_mut_ptr(), flags) as i64 }).map_err(io_error)?;
        Ok((p[0] as u64) << 32 | p[1] as u64)
    }),
    (io!("drain(I)Z"), |_, a| {
        let mut b = [0u8; 128];
        let mut any = false;
        loop {
            match call_now(|| unsafe { libc::read(a.i(0), b.as_mut_ptr() as *mut _, b.len()) as i64 }) {
                Ok(n) => {
                    any |= n > 0;
                    if n < b.len() as i64 {
                        return Ok(any.v());
                    }
                }
                Err(libc::EAGAIN) => return Ok(any.v()),
                Err(libc::EINTR) => {}
                Err(e) => return Err(io_error(e)),
            }
        }
    }),
    (io!("configureBlocking(Ljava/io/FileDescriptor;Z)V"), |_, a| set_blocking(fd_of(a.r(0))?, a.z(1)).map(|_| 0).map_err(io_error)),
    (io!("fdVal(Ljava/io/FileDescriptor;)I"), |_, a| Ok(fd_of(a.r(0))?.v())),
    (io!("setfdVal(Ljava/io/FileDescriptor;I)V"), |_, a| set_fd(a.r(0), a.i(1)).map(|_| 0)),
    (io!("fdLimit()I"), |_, _| Ok(unsafe { libc::sysconf(libc::_SC_OPEN_MAX) }.clamp(0, i32::MAX as i64) as u64)),
    (io!("iovMax()I"), |_, _| Ok(1024)),
    // ---- FileDispatcherImpl (SocketDispatcher reuses these)
    (fd!("init()V"), NOOP),
    (fd!("read0(Ljava/io/FileDescriptor;JI)I"), |_, a| transfer(a, true, |fd| unsafe { libc::read(fd, a.l(1) as *mut _, a.i(2) as usize) })),
    (fd!("pread0(Ljava/io/FileDescriptor;JIJ)I"), |_, a| transfer(a, true, |fd| unsafe { libc::pread(fd, a.l(1) as *mut _, a.i(2) as usize, a.l(3)) })),
    (fd!("readv0(Ljava/io/FileDescriptor;JI)J"), |_, a| transfer(a, true, |fd| unsafe { libc::readv(fd, a.l(1) as *const _, a.i(2)) })),
    (fd!("write0(Ljava/io/FileDescriptor;JI)I"), |_, a| transfer(a, false, |fd| unsafe { libc::write(fd, a.l(1) as *const _, a.i(2) as usize) })),
    (fd!("pwrite0(Ljava/io/FileDescriptor;JIJ)I"), |_, a| transfer(a, false, |fd| unsafe { libc::pwrite(fd, a.l(1) as *const _, a.i(2) as usize, a.l(3)) })),
    (fd!("writev0(Ljava/io/FileDescriptor;JI)J"), |_, a| transfer(a, false, |fd| unsafe { libc::writev(fd, a.l(1) as *const _, a.i(2)) })),
    (fd!("force0(Ljava/io/FileDescriptor;Z)I"), |_, a| {
        let f = fd_of(a.r(0))?;
        call(|| unsafe { if a.z(1) { libc::fsync(f) } else { libc::fdatasync(f) } } as i64).map_err(io_error)?;
        Ok(0)
    }),
    (fd!("seek0(Ljava/io/FileDescriptor;J)J"), |_, a| {
        let f = fd_of(a.r(0))?;
        let (off, whence) = if a.l(1) < 0 { (0, libc::SEEK_CUR) } else { (a.l(1), libc::SEEK_SET) };
        status(call_now(|| unsafe { libc::lseek(f, off, whence) }), false)
    }),
    (fd!("truncate0(Ljava/io/FileDescriptor;J)I"), |_, a| {
        let f = fd_of(a.r(0))?;
        status(call_now(|| unsafe { libc::ftruncate(f, a.l(1)) as i64 }), false)
    }),
    (fd!("size0(Ljava/io/FileDescriptor;)J"), |_, a| Ok(fstat(a.r(0))?.st_size.v())),
    (fd!("lock0(Ljava/io/FileDescriptor;ZJJZ)I"), lock),
    (fd!("release0(Ljava/io/FileDescriptor;JJ)V"), |_, a| {
        let f = fd_of(a.r(0))?;
        let l = flock(libc::F_UNLCK, a.l(1), a.l(2));
        call_now(|| unsafe { libc::fcntl(f, libc::F_SETLK, &l) as i64 }).map_err(io_error)?;
        Ok(0)
    }),
    (fd!("close0(Ljava/io/FileDescriptor;)V"), |_, a| {
        let f = fd_of(a.r(0))?;
        if f >= 0 {
            set_fd(a.r(0), -1)?;
            unsafe { libc::close(f) };
        }
        Ok(0)
    }),
    (fd!("preClose0(Ljava/io/FileDescriptor;)V"), |_, a| {
        pre_close(fd_of(a.r(0))?);
        Ok(0)
    }),
    (fd!("closeIntFD(I)V"), |_, a| {
        unsafe { libc::close(a.i(0)) };
        Ok(0)
    }),
    // ---- FileChannelImpl, FileKey, MappedByteBuffer
    ("sun/nio/ch/FileChannelImpl.initIDs()J", |_, _| Ok(unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as u64)),
    ("sun/nio/ch/FileChannelImpl.map0(IJJ)J", |_, a| {
        // map0(this, mode, position, length): MAP_RO 0, MAP_RW 1, MAP_PV 2
        let f = fd_of(a.r(0).get_ref(offset!(b"sun/nio/ch/FileChannelImpl", b"fd", b"Ljava/io/FileDescriptor;")))?;
        let prot = if a.i(1) == 0 { libc::PROT_READ } else { libc::PROT_READ | libc::PROT_WRITE };
        let flags = if a.i(1) == 2 { libc::MAP_PRIVATE } else { libc::MAP_SHARED };
        let p = unsafe { libc::mmap(std::ptr::null_mut(), a.l(3) as usize, prot, flags, f, a.l(2)) };
        if p != libc::MAP_FAILED {
            return Ok(p as u64);
        }
        Err(match errno() {
            libc::ENOMEM => throw("java/lang/OutOfMemoryError", "Map failed"),
            e => io_error(e),
        })
    }),
    ("sun/nio/ch/FileChannelImpl.unmap0(JJ)I", |_, a| Ok(unsafe { libc::munmap(a.l(0) as *mut _, a.l(1) as usize) }.v())),
    ("sun/nio/ch/FileChannelImpl.transferTo0(Ljava/io/FileDescriptor;JJLjava/io/FileDescriptor;)J", |_, a| {
        let (src, dst) = (fd_of(a.r(1))?, fd_of(a.r(4))?);
        let mut off = a.l(2);
        match call(|| unsafe { libc::sendfile(dst, src, &mut off, a.l(3) as usize) as i64 }) {
            Err(libc::EINVAL | libc::ENOSYS) => Ok(UNSUPPORTED_CASE.v()),
            r => status(r, false),
        }
    }),
    ("sun/nio/ch/FileKey.initIDs()V", NOOP),
    ("sun/nio/ch/FileKey.init(Ljava/io/FileDescriptor;)V", |_, a| {
        let st = fstat(a.r(1))?;
        a.r(0).set(offset!(b"sun/nio/ch/FileKey", b"st_dev", b"J"), st.st_dev);
        a.r(0).set(offset!(b"sun/nio/ch/FileKey", b"st_ino", b"J"), st.st_ino);
        Ok(0)
    }),
    ("java/nio/MappedByteBuffer.isLoaded0(JJI)Z", ONE),
    ("java/nio/MappedByteBuffer.load0(JJ)V", NOOP),
    ("java/nio/MappedByteBuffer.force0(Ljava/io/FileDescriptor;JJ)V", |_, a| {
        call(|| unsafe { libc::msync(a.l(2) as *mut _, a.l(3) as usize, libc::MS_SYNC) as i64 }).map_err(io_error)?;
        Ok(0)
    }),
    // ---- NativeThread: blocked threads are not signalled
    ("sun/nio/ch/NativeThread.init()V", NOOP),
    ("sun/nio/ch/NativeThread.current()J", ZERO),
    ("sun/nio/ch/NativeThread.signal(J)V", NOOP),
    // ---- jdk.net socket options: SO_FLOW_SLA is Solaris only
    (ext!("init()V"), NOOP),
    (ext!("flowSupported()Z"), ZERO),
    (ext!("setFlowOption(Ljava/io/FileDescriptor;Ljdk/net/SocketFlow;)V"), |_, _| Err(no_flow())),
    (ext!("getFlowOption(Ljava/io/FileDescriptor;Ljdk/net/SocketFlow;)V"), |_, _| Err(no_flow())),
    (ext!("keepAliveOptionsSupported()Z"), ONE),
    (ext!("setTcpKeepAliveProbes(Ljava/io/FileDescriptor;I)V"), |_, a| set_tcp(a, libc::TCP_KEEPCNT)),
    (ext!("setTcpKeepAliveTime(Ljava/io/FileDescriptor;I)V"), |_, a| set_tcp(a, libc::TCP_KEEPIDLE)),
    (ext!("setTcpKeepAliveIntvl(Ljava/io/FileDescriptor;I)V"), |_, a| set_tcp(a, libc::TCP_KEEPINTVL)),
    (ext!("getTcpKeepAliveProbes(Ljava/io/FileDescriptor;)I"), |_, a| get_tcp(a, libc::TCP_KEEPCNT)),
    (ext!("getTcpKeepAliveTime(Ljava/io/FileDescriptor;)I"), |_, a| get_tcp(a, libc::TCP_KEEPIDLE)),
    (ext!("getTcpKeepAliveIntvl(Ljava/io/FileDescriptor;)I"), |_, a| get_tcp(a, libc::TCP_KEEPINTVL)),
    // ---- Net
    (net!("initIDs()V"), NOOP),
    (net!("isIPv6Available0()Z"), ZERO),
    (net!("isExclusiveBindAvailable()I"), |_, _| Ok((-1).v())),
    (net!("canIPv6SocketJoinIPv4Group0()Z"), ZERO),
    (net!("canJoin6WithIPv4Group0()Z"), ZERO),
    (net!("socket0(ZZZZ)I"), |_, a| Ok(new_socket(a.z(1), a.z(2))?.v())),
    (net!("bind0(Ljava/io/FileDescriptor;ZZLjava/net/InetAddress;I)V"), |_, a| bind(fd_of(a.r(0))?, a.r(3), a.i(4)).map(|_| 0)),
    (net!("listen(Ljava/io/FileDescriptor;I)V"), |_, a| listen(fd_of(a.r(0))?, a.i(1))),
    (net!("connect0(ZLjava/io/FileDescriptor;Ljava/net/InetAddress;I)I"), |_, a| {
        let (f, sa) = (fd_of(a.r(1))?, sockaddr(a.r(2), a.i(3))?);
        match call(|| connect(f, &sa)) {
            Ok(_) => Ok(1),
            Err(libc::EINPROGRESS) => Ok(UNAVAILABLE.v()),
            Err(libc::EINTR) => Ok(INTERRUPTED.v()),
            Err(e) => Err(socket_error(e)),
        }
    }),
    (net!("shutdown(Ljava/io/FileDescriptor;I)V"), |_, a| {
        let f = fd_of(a.r(0))?;
        match call_now(|| unsafe { libc::shutdown(f, a.i(1)) as i64 }) {
            Ok(_) | Err(libc::ENOTCONN) => Ok(0),
            Err(e) => Err(socket_error(e)),
        }
    }),
    (net!("localPort(Ljava/io/FileDescriptor;)I"), |_, a| Ok(port_of(&sock_name(fd_of(a.r(0))?, false)?).v())),
    (net!("remotePort(Ljava/io/FileDescriptor;)I"), |_, a| Ok(port_of(&sock_name(fd_of(a.r(0))?, true)?).v())),
    (net!("localInetAddress(Ljava/io/FileDescriptor;)Ljava/net/InetAddress;"), |_, a| Ok(new_inet4(None, addr_of(&sock_name(fd_of(a.r(0))?, false)?))?.v())),
    (net!("remoteInetAddress(Ljava/io/FileDescriptor;)Ljava/net/InetAddress;"), |_, a| Ok(new_inet4(None, addr_of(&sock_name(fd_of(a.r(0))?, true)?))?.v())),
    (net!("getIntOption0(Ljava/io/FileDescriptor;ZII)I"), |_, a| Ok(get_option(fd_of(a.r(0))?, a.i(2), a.i(3))?.v())),
    (net!("setIntOption0(Ljava/io/FileDescriptor;ZIIIZ)V"), |_, a| set_option(fd_of(a.r(0))?, a.i(2), a.i(3), a.i(4))),
    (net!("poll(Ljava/io/FileDescriptor;IJ)I"), |_, a| {
        let mut p = [pollfd { fd: fd_of(a.r(0))?, events: a.i(1) as i16, revents: 0 }];
        match poll(&mut p, a.l(2)) {
            Ok(0) | Err(libc::EINTR) => Ok(0),
            Ok(_) => Ok(p[0].revents as u16 as u64),
            Err(e) => Err(socket_error(e)),
        }
    }),
    (net!("pollinValue()S"), |_, _| Ok(libc::POLLIN as u64)),
    (net!("polloutValue()S"), |_, _| Ok(libc::POLLOUT as u64)),
    (net!("pollerrValue()S"), |_, _| Ok(libc::POLLERR as u64)),
    (net!("pollhupValue()S"), |_, _| Ok(libc::POLLHUP as u64)),
    (net!("pollnvalValue()S"), |_, _| Ok(libc::POLLNVAL as u64)),
    (net!("pollconnValue()S"), |_, _| Ok(libc::POLLOUT as u64)),
    // ---- socket channels
    ("sun/nio/ch/ServerSocketChannelImpl.initIDs()V", NOOP),
    ("sun/nio/ch/ServerSocketChannelImpl.accept0(Ljava/io/FileDescriptor;Ljava/io/FileDescriptor;[Ljava/net/InetSocketAddress;)I", |_, a| {
        let (f, sa) = match accept(fd_of(a.r(1))?) {
            Ok(x) => x,
            Err(libc::EAGAIN) => return Ok(UNAVAILABLE.v()),
            Err(libc::EINTR) => return Ok(INTERRUPTED.v()),
            Err(e) => return Err(socket_error(e)),
        };
        set_fd(a.r(2), f)?;
        let k = boot_class(b"java/net/InetSocketAddress")?;
        init_class(k)?;
        let ia = handle(new_inet4(None, addr_of(&sa))?);
        let x = handle(new_object(k)?);
        crate::vm::call(declared(k, b"<init>", b"(Ljava/net/InetAddress;I)V")?, &[x.get().v(), ia.get().v(), port_of(&sa).v()])?;
        a.r(3).set_elem(0, x.get());
        Ok(1)
    }),
    ("sun/nio/ch/SocketChannelImpl.checkConnect(Ljava/io/FileDescriptor;ZZ)I", |_, a| {
        let f = fd_of(a.r(0))?;
        let mut p = [pollfd { fd: f, events: libc::POLLOUT, revents: 0 }];
        match poll(&mut p, if a.z(1) { -1 } else { 0 }) {
            Ok(0) => return Ok(if a.z(1) { 0 } else { UNAVAILABLE.v() }),
            Ok(_) => {}
            Err(libc::EINTR) => return Ok(INTERRUPTED.v()),
            Err(e) => return Err(socket_error(e)),
        }
        match get_option(f, libc::SOL_SOCKET, libc::SO_ERROR)? {
            0 => Ok(1),
            e => Err(socket_error(e)),
        }
    }),
    ("sun/nio/ch/SocketChannelImpl.sendOutOfBandData(Ljava/io/FileDescriptor;B)I", |_, a| status(send_urgent(fd_of(a.r(0))?, a.raw(1) as u8), false)),
    // ---- selectors
    (ea!("init()V"), NOOP),
    (ea!("epollCreate()I"), EPOLL_CREATE),
    (ea!("epollCtl(IIII)V"), |_, a| match epoll_ctl(a.i(1), a.i(2), a.i(3), a.i(4)) {
        0 | libc::EBADF | libc::ENOENT | libc::EPERM => Ok(0),
        e => Err(io_error(e)),
    }),
    // (this, address, count, timeout, epfd)
    (ea!("epollWait(JIJI)I"), |_, a| epoll_wait(a.i(4), a.l(1), a.i(2), a.l(3))),
    (ea!("sizeofEPollEvent()I"), EVENT_SIZE),
    (ea!("offsetofData()I"), DATA_OFFSET),
    (ea!("interrupt(I)V"), INTERRUPT_FD),
    (ep!("eventSize()I"), EVENT_SIZE),
    (ep!("eventsOffset()I"), ZERO),
    (ep!("dataOffset()I"), DATA_OFFSET),
    (ep!("epollCreate()I"), EPOLL_CREATE),
    (ep!("epollCtl(IIII)I"), |_, a| Ok(epoll_ctl(a.i(0), a.i(1), a.i(2), a.i(3)).v())),
    (ep!("epollWait(IJI)I"), |_, a| epoll_wait(a.i(0), a.l(1), a.i(2), -1)),
    ("sun/nio/ch/PollArrayWrapper.poll0(JIJ)I", |_, a| {
        let p = unsafe { std::slice::from_raw_parts_mut(a.l(1) as *mut pollfd, a.i(2) as usize) };
        match poll(p, a.l(3)) {
            Err(libc::EINTR) => Ok(0),
            r => Ok(r.map_err(io_error)? as u64),
        }
    }),
    ("sun/nio/ch/PollArrayWrapper.interrupt(I)V", INTERRUPT_FD),
    // ---- java.net
    ("java/net/InetAddress.init()V", NOOP),
    ("java/net/Inet4Address.init()V", NOOP),
    ("java/net/Inet6Address.init()V", NOOP),
    ("java/net/InetAddressImplFactory.isIPv6Supported()Z", ZERO),
    ("java/net/Inet4AddressImpl.getLocalHostName()Ljava/lang/String;", |_, _| Ok(new_string(&host_name())?.v())),
    ("java/net/Inet4AddressImpl.lookupAllHostAddr(Ljava/lang/String;)[Ljava/net/InetAddress;", lookup_host),
    ("java/net/Inet4AddressImpl.getHostByAddr([B)Ljava/lang/String;", |_, _| Err(throw_new("java/net/UnknownHostException"))),
    ("java/net/Inet4AddressImpl.isReachable0([BI[BI)Z", ZERO),
    ("java/net/DatagramPacket.init()V", NOOP),
    ("java/net/SocketInputStream.init()V", NOOP),
    ("java/net/SocketInputStream.socketRead0(Ljava/io/FileDescriptor;[BIII)I", socket_read),
    ("java/net/SocketOutputStream.init()V", NOOP),
    ("java/net/SocketOutputStream.socketWrite0(Ljava/io/FileDescriptor;[BII)V", socket_write),
    (ps!("initProto()V"), NOOP),
    (ps!("socketCreate(Z)V"), |_, a| {
        // Server sockets get SO_REUSEADDR, as in libnet.
        let server = a.r(0).get_ref(offset!(b"java/net/SocketImpl", b"serverSocket", b"Ljava/net/ServerSocket;"));
        set_fd(impl_fd(a.r(0))?, new_socket(a.z(1), !server.is_null())?).map(|_| 0)
    }),
    (ps!("socketConnect(Ljava/net/InetAddress;II)V"), ps_connect),
    (ps!("socketBind(Ljava/net/InetAddress;I)V"), |_, a| {
        let f = open_fd(a.r(0))?;
        bind(f, a.r(1), a.i(2))?;
        a.r(0).set_ref(offset!(b"java/net/SocketImpl", b"address", b"Ljava/net/InetAddress;"), a.r(1));
        let port = if a.i(2) == 0 { port_of(&sock_name(f, false)?) } else { a.i(2) };
        a.r(0).set(offset!(b"java/net/SocketImpl", b"localport", b"I"), port);
        Ok(0)
    }),
    (ps!("socketListen(I)V"), |_, a| listen(open_fd(a.r(0))?, a.i(1))),
    (ps!("socketAccept(Ljava/net/SocketImpl;)V"), ps_accept),
    (ps!("socketAvailable()I"), |_, a| {
        let f = open_fd(a.r(0))?;
        let mut n = 0i32;
        call_now(|| unsafe { libc::ioctl(f, libc::FIONREAD, &mut n) as i64 }).map_err(socket_error)?;
        Ok(n.v())
    }),
    (ps!("socketClose0(Z)V"), |_, a| {
        // (this, useDeferredClose): the first of two steps only wakes the
        // threads blocked on the socket.
        let fdo = impl_fd(a.r(0))?;
        let f = fd_of(fdo)?;
        if f >= 0 && a.z(1) {
            pre_close(f);
        } else if f >= 0 {
            set_fd(fdo, -1)?;
            unsafe { libc::close(f) };
        }
        Ok(0)
    }),
    (ps!("socketShutdown(I)V"), |_, a| {
        unsafe { libc::shutdown(open_fd(a.r(0))?, a.i(1)) };
        Ok(0)
    }),
    (ps!("socketSetOption0(IZLjava/lang/Object;)V"), |_, a| {
        let f = open_fd(a.r(0))?;
        // SO_TIMEOUT and others live in Java.
        let Some((level, name)) = socket_option(a.i(1)) else { return Ok(0) };
        let (on, v) = (a.z(2), a.r(3));
        let int = !v.is_null() && v.klass().name.is(b"java/lang/Integer");
        let mut v = if int { v.get(offset!(b"java/lang/Integer", b"value", b"I")) } else { on as i32 };
        if name == libc::SO_LINGER && level == libc::SOL_SOCKET && !on {
            v = -1;
        }
        set_option(f, level, name, v)
    }),
    (ps!("socketGetOption(ILjava/lang/Object;)I"), |_, a| {
        let f = open_fd(a.r(0))?;
        // SO_BINDADDR fills in an InetAddressContainer.
        if a.i(1) == 0xf {
            let ia = new_inet4(None, addr_of(&sock_name(f, false)?))?;
            a.r(2).set_ref(offset!(b"java/net/InetAddressContainer", b"addr", b"Ljava/net/InetAddress;"), ia);
            return Ok(0);
        }
        match socket_option(a.i(1)) {
            Some((level, name)) => Ok(get_option(f, level, name)?.v()),
            None => Ok((-1).v()),
        }
    }),
    (ps!("socketSendUrgentData(I)V"), |_, a| {
        send_urgent(open_fd(a.r(0))?, a.raw(1) as u8).map_err(socket_error)?;
        Ok(0)
    }),
    // ---- NetworkInterface
    (ni!("init()V"), NOOP),
    (ni!("getAll()[Ljava/net/NetworkInterface;"), |_, _| Ok(new_interfaces(&interfaces()?)?.v())),
    (ni!("getByName0(Ljava/lang/String;)Ljava/net/NetworkInterface;"), |_, a| {
        if a.r(0).is_null() {
            return Err(npe());
        }
        let name = utf8(a.r(0), false);
        find_interface(|i| i.name == name)
    }),
    (ni!("getByIndex0(I)Ljava/net/NetworkInterface;"), |_, a| find_interface(|i| i.index == a.i(0))),
    (ni!("getByInetAddress0(Ljava/net/InetAddress;)Ljava/net/NetworkInterface;"), |mut t, a| match inet_address(a.r(0)) {
        Ok(ip) => find_interface(|i| i.addrs.iter().any(|x| x.addr == ip)),
        Err(Throw) => {
            t.exception = Ref::NULL;
            Ok(0)
        }
    }),
    (ni!("isUp0(Ljava/lang/String;I)Z"), |_, a| {
        let want = (libc::IFF_UP | libc::IFF_RUNNING) as u32;
        Ok((named(a.r(0))?.flags & want == want).v())
    }),
    (ni!("isLoopback0(Ljava/lang/String;I)Z"), |_, a| Ok((named(a.r(0))?.flags & libc::IFF_LOOPBACK as u32 != 0).v())),
    (ni!("supportsMulticast0(Ljava/lang/String;I)Z"), |_, a| Ok((named(a.r(0))?.flags & libc::IFF_MULTICAST as u32 != 0).v())),
    (ni!("isP2P0(Ljava/lang/String;I)Z"), |_, a| Ok((named(a.r(0))?.flags & libc::IFF_POINTOPOINT as u32 != 0).v())),
    (ni!("getMacAddr0([BLjava/lang/String;I)[B"), |_, a| match named(a.r(1))?.mac {
        Some(m) if m != [0; 6] => Ok(new_byte_array(&m)?.v()),
        _ => Ok(0),
    }),
    (ni!("getMTU0(Ljava/lang/String;I)I"), |_, a| {
        let name = String::from_utf8_lossy(&named(a.r(0))?.name).into_owned();
        let mtu = std::fs::read_to_string(format!("/sys/class/net/{name}/mtu")).ok();
        Ok(mtu.and_then(|s| s.trim().parse::<i32>().ok()).unwrap_or(-1).v())
    }),
];

// ------------------------------------------------------------- helpers

// sun.nio.ch.IOStatus
const EOF: i64 = -1;
const UNAVAILABLE: i64 = -2;
const INTERRUPTED: i64 = -3;
const UNSUPPORTED_CASE: i64 = -6;

/// A system call's result, or errno. EINTR is for the caller to handle.
fn call_now(f: impl FnOnce() -> i64) -> Result<i64, i32> {
    let r = f();
    if r < 0 { Err(errno()) } else { Ok(r) }
}
/// The same for one that may block: other Java threads run meanwhile.
fn call(f: impl FnOnce() -> i64) -> Result<i64, i32> {
    threads::blocking(|| call_now(f))
}
fn fd_of(fdo: Ref) -> R<i32> {
    if fdo.is_null() { Ok(-1) } else { Ok(fdo.get(offset!(b"java/io/FileDescriptor", b"fd", b"I"))) }
}
fn set_fd(fdo: Ref, fd: i32) -> R<()> {
    fdo.set(offset!(b"java/io/FileDescriptor", b"fd", b"I"), fd);
    Ok(())
}
/// libnet's mapping of errno to java.net exceptions.
fn socket_error(e: i32) -> Throw {
    let class = match e {
        libc::ECONNREFUSED | libc::ETIMEDOUT => "java/net/ConnectException",
        libc::EHOSTUNREACH => "java/net/NoRouteToHostException",
        libc::EADDRINUSE | libc::EADDRNOTAVAIL => "java/net/BindException",
        _ => "java/net/SocketException",
    };
    throw(class, &describe(e))
}
/// libnio's convertReturnVal.
fn status(r: Result<i64, i32>, reading: bool) -> R<u64> {
    match r {
        Ok(0) if reading => Ok(EOF.v()),
        Ok(n) => Ok(n.v()),
        Err(libc::EAGAIN) => Ok(UNAVAILABLE.v()),
        Err(libc::EINTR) => Ok(INTERRUPTED.v()),
        Err(e) => Err(io_error(e)),
    }
}
fn transfer(a: Args, reading: bool, f: impl FnOnce(i32) -> isize) -> R<u64> {
    let fd = fd_of(a.r(0))?;
    status(call(|| f(fd) as i64), reading)
}
fn fstat(fdo: Ref) -> R<libc::stat> {
    let fd = fd_of(fdo)?;
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    call_now(|| unsafe { libc::fstat(fd, &mut st) as i64 }).map_err(io_error)?;
    Ok(st)
}
fn set_blocking(fd: i32, block: bool) -> Result<(), i32> {
    let old = call_now(|| unsafe { libc::fcntl(fd, libc::F_GETFL) as i64 })? as i32;
    let new = if block { old & !libc::O_NONBLOCK } else { old | libc::O_NONBLOCK };
    if new != old {
        call_now(|| unsafe { libc::fcntl(fd, libc::F_SETFL, new) as i64 })?;
    }
    Ok(())
}

fn flock(kind: c_int, pos: i64, size: i64) -> libc::flock {
    let mut l: libc::flock = unsafe { std::mem::zeroed() };
    l.l_type = kind as i16;
    l.l_whence = libc::SEEK_SET as i16;
    l.l_start = pos;
    l.l_len = if size == i64::MAX { 0 } else { size };
    l
}
/// lock0(fd, blocking, pos, size, shared): FileDispatcher.NO_LOCK (-1),
/// LOCKED (0) or INTERRUPTED (2).
fn lock(_: T, a: Args) -> R<u64> {
    let fd = fd_of(a.r(0))?;
    let l = flock(if a.z(4) { libc::F_RDLCK } else { libc::F_WRLCK }, a.l(2), a.l(3));
    let cmd = if a.z(1) { libc::F_SETLKW } else { libc::F_SETLK };
    match call(|| unsafe { libc::fcntl(fd, cmd, &l) as i64 }) {
        Ok(_) => Ok(0),
        Err(libc::EAGAIN | libc::EACCES) if !a.z(1) => Ok((-1).v()),
        Err(libc::EINTR) => Ok(2),
        Err(e) => Err(io_error(e)),
    }
}

/// Replace a descriptor about to be closed by a socket whose peer is gone,
/// so that threads blocked on it see the end of the stream.
fn pre_close(fd: i32) {
    use std::os::fd::IntoRawFd;
    static DEAD: std::sync::OnceLock<i32> = std::sync::OnceLock::new();
    let dead = *DEAD.get_or_init(|| std::os::unix::net::UnixStream::pair().map_or(-1, |(a, _)| a.into_raw_fd()));
    unsafe {
        libc::shutdown(fd, libc::SHUT_RDWR);
        libc::dup2(dead, fd);
    }
}

// ------------------------------------------------------------- sockets

const ADDR_LEN: libc::socklen_t = size_of::<sockaddr_in>() as _;

fn inet_address(ia: Ref) -> R<Ipv4Addr> {
    if ia.is_null() {
        return Err(npe());
    }
    let h = ia.get_ref(offset!(b"java/net/InetAddress", b"holder", b"Ljava/net/InetAddress$InetAddressHolder;"));
    if h.get::<i32>(offset!(b"java/net/InetAddress$InetAddressHolder", b"family", b"I")) != 1 {
        return Err(throw("java/net/SocketException", "Protocol family unavailable"));
    }
    Ok(h.get::<u32>(offset!(b"java/net/InetAddress$InetAddressHolder", b"address", b"I")).into())
}
fn new_inet4(host: Option<&[u8]>, ip: Ipv4Addr) -> R<Ref> {
    let k = boot_class(b"java/net/Inet4Address")?;
    init_class(k)?;
    let x = handle(new_object(k)?);
    let name = host.map_or(Ok(Ref::NULL), new_string)?;
    crate::vm::call(declared(k, b"<init>", b"(Ljava/lang/String;I)V")?, &[x.get().v(), name.v(), (u32::from(ip) as i32).v()])?;
    Ok(x.get())
}
fn sockaddr(ia: Ref, port: i32) -> R<sockaddr_in> {
    let ip = inet_address(ia)?;
    let mut sa: sockaddr_in = unsafe { std::mem::zeroed() };
    sa.sin_family = libc::AF_INET as _;
    sa.sin_port = (port as u16).to_be();
    sa.sin_addr.s_addr = u32::from(ip).to_be();
    Ok(sa)
}
fn addr_of(sa: &sockaddr_in) -> Ipv4Addr {
    u32::from_be(sa.sin_addr.s_addr).into()
}
fn port_of(sa: &sockaddr_in) -> i32 {
    u16::from_be(sa.sin_port) as i32
}
fn sock_name(fd: i32, peer: bool) -> R<sockaddr_in> {
    let mut sa: sockaddr_in = unsafe { std::mem::zeroed() };
    let mut len = ADDR_LEN;
    let p = &raw mut sa as *mut _;
    call_now(|| unsafe { if peer { libc::getpeername(fd, p, &mut len) } else { libc::getsockname(fd, p, &mut len) } } as i64).map_err(socket_error)?;
    Ok(sa)
}
fn new_socket(stream: bool, reuse: bool) -> R<i32> {
    let kind = if stream { libc::SOCK_STREAM } else { libc::SOCK_DGRAM };
    let fd = call_now(|| unsafe { libc::socket(libc::AF_INET, kind | libc::SOCK_CLOEXEC, 0) as i64 }).map_err(socket_error)? as i32;
    if reuse {
        set_option(fd, libc::SOL_SOCKET, libc::SO_REUSEADDR, 1)?;
    }
    Ok(fd)
}
fn bind(fd: i32, ia: Ref, port: i32) -> R<()> {
    let sa = sockaddr(ia, port)?;
    call_now(|| unsafe { libc::bind(fd, &raw const sa as *const _, ADDR_LEN) as i64 }).map(|_| ()).map_err(socket_error)
}
fn listen(fd: i32, backlog: i32) -> R<u64> {
    call_now(|| unsafe { libc::listen(fd, backlog.max(1)) as i64 }).map_err(socket_error)?;
    Ok(0)
}
fn connect(fd: i32, sa: &sockaddr_in) -> i64 {
    unsafe { libc::connect(fd, sa as *const _ as *const _, ADDR_LEN) as i64 }
}
fn accept(fd: i32) -> Result<(i32, sockaddr_in), i32> {
    let mut sa: sockaddr_in = unsafe { std::mem::zeroed() };
    loop {
        let mut len = ADDR_LEN;
        match call(|| unsafe { libc::accept4(fd, &raw mut sa as *mut _, &mut len, libc::SOCK_CLOEXEC) as i64 }) {
            Ok(f) => return Ok((f as i32, sa)),
            Err(libc::ECONNABORTED) => {}
            Err(e) => return Err(e),
        }
    }
}
fn send_urgent(fd: i32, b: u8) -> Result<i64, i32> {
    call(|| unsafe { libc::send(fd, &raw const b as *const _, 1, libc::MSG_OOB) as i64 })
}
fn poll(p: &mut [pollfd], ms: i64) -> Result<i64, i32> {
    call(|| unsafe { libc::poll(p.as_mut_ptr(), p.len() as _, ms.clamp(-1, i32::MAX as i64) as i32) as i64 })
}
/// Wait up to `ms` for `events`: false on timeout.
fn wait_fd(fd: i32, events: i16, ms: i32) -> R<bool> {
    loop {
        match poll(&mut [pollfd { fd, events, revents: 0 }], ms as i64) {
            Ok(n) => return Ok(n > 0),
            Err(libc::EINTR) => {}
            Err(e) => return Err(socket_error(e)),
        }
    }
}

/// SO_LINGER is -1 when off.
fn get_option(fd: i32, level: i32, name: i32) -> R<i32> {
    let mut v = [0i32; 2];
    let linger = level == libc::SOL_SOCKET && name == libc::SO_LINGER;
    let mut len = if linger { 8 } else { 4 };
    call_now(|| unsafe { libc::getsockopt(fd, level, name, v.as_mut_ptr() as *mut _, &mut len) as i64 }).map_err(socket_error)?;
    Ok(if !linger {
        v[0]
    } else if v[0] != 0 {
        v[1]
    } else {
        -1
    })
}
fn set_option(fd: i32, level: i32, name: i32, v: i32) -> R<u64> {
    let linger = level == libc::SOL_SOCKET && name == libc::SO_LINGER;
    let (v, len) = if linger { ([(v >= 0) as i32, v.max(0)], 8) } else { ([v, 0], 4) };
    call_now(|| unsafe { libc::setsockopt(fd, level, name, v.as_ptr() as *const _, len) as i64 }).map_err(socket_error)?;
    Ok(0)
}
fn set_tcp(a: Args, name: i32) -> R<u64> {
    set_option(fd_of(a.r(0))?, libc::IPPROTO_TCP, name, a.i(1))
}
fn get_tcp(a: Args, name: i32) -> R<u64> {
    Ok(get_option(fd_of(a.r(0))?, libc::IPPROTO_TCP, name)?.v())
}
fn no_flow() -> Throw {
    throw("java/lang/UnsupportedOperationException", "unsupported socket option")
}
/// java.net.SocketOptions ids to (level, name).
fn socket_option(id: i32) -> Option<(i32, i32)> {
    Some(match id {
        0x0001 => (libc::IPPROTO_TCP, libc::TCP_NODELAY),
        0x0003 => (libc::IPPROTO_IP, libc::IP_TOS),
        0x0004 => (libc::SOL_SOCKET, libc::SO_REUSEADDR),
        0x0008 => (libc::SOL_SOCKET, libc::SO_KEEPALIVE),
        0x0080 => (libc::SOL_SOCKET, libc::SO_LINGER),
        0x1001 => (libc::SOL_SOCKET, libc::SO_SNDBUF),
        0x1002 => (libc::SOL_SOCKET, libc::SO_RCVBUF),
        0x1003 => (libc::SOL_SOCKET, libc::SO_OOBINLINE),
        _ => return None,
    })
}

// ------------------------------------------------------------- selectors

/// 0 or errno.
fn epoll_ctl(epfd: i32, op: i32, fd: i32, events: i32) -> i32 {
    let mut ev = libc::epoll_event { events: events as u32, u64: fd as u32 as u64 };
    call_now(|| unsafe { libc::epoll_ctl(epfd, op, fd, &mut ev) as i64 }).err().unwrap_or(0)
}
fn epoll_wait(epfd: i32, events: i64, n: i32, ms: i64) -> R<u64> {
    let ms = ms.clamp(-1, i32::MAX as i64) as i32;
    match call(|| unsafe { libc::epoll_wait(epfd, events as *mut _, n, ms) as i64 }) {
        Err(libc::EINTR) => Ok(0),
        r => Ok(r.map_err(io_error)? as u64),
    }
}

// ------------------------------------------------------------- java.net.Socket

fn impl_fd(this: Ref) -> R<Ref> {
    Ok(this.get_ref(offset!(b"java/net/SocketImpl", b"fd", b"Ljava/io/FileDescriptor;")))
}
fn closed() -> Throw {
    throw("java/net/SocketException", "Socket closed")
}
fn open_fd(this: Ref) -> R<i32> {
    let fd = fd_of(impl_fd(this)?)?;
    if fd < 0 { Err(closed()) } else { Ok(fd) }
}
/// An error of a blocking call: "Socket closed" if another thread closed
/// it meanwhile.
fn socket_error_on(fdo: Ref, e: i32) -> Throw {
    match fd_of(fdo) {
        Ok(fd) if fd < 0 || e == libc::EBADF => closed(),
        _ => socket_error(e),
    }
}

/// socketConnect(this, address, port, timeout)
fn ps_connect(_: T, a: Args) -> R<u64> {
    let fd = open_fd(a.r(0))?;
    let sa = sockaddr(a.r(1), a.i(2))?;
    let timeout = a.i(3);
    if timeout > 0 {
        let _ = set_blocking(fd, false);
    }
    let mut r = call(|| connect(fd, &sa)).map(|_| ());
    // An interrupted connect goes on in the background too.
    if let Err(libc::EINPROGRESS | libc::EINTR) = r {
        r = if wait_fd(fd, libc::POLLOUT, if timeout > 0 { timeout } else { -1 })? {
            match get_option(fd, libc::SOL_SOCKET, libc::SO_ERROR)? {
                0 => Ok(()),
                e => Err(e),
            }
        } else {
            let _ = set_blocking(fd, true);
            return Err(throw("java/net/SocketTimeoutException", "connect timed out"));
        };
    }
    if timeout > 0 {
        let _ = set_blocking(fd, true);
    }
    let this = a.r(0);
    r.map_err(|e| socket_error_on(impl_fd(this).unwrap_or(Ref::NULL), e))?;
    this.set_ref(offset!(b"java/net/SocketImpl", b"address", b"Ljava/net/InetAddress;"), a.r(1));
    this.set(offset!(b"java/net/SocketImpl", b"port", b"I"), a.i(2));
    let local = offset!(b"java/net/SocketImpl", b"localport", b"I");
    if this.get::<i32>(local) == 0 {
        this.set(local, port_of(&sock_name(fd, false)?));
    }
    Ok(0)
}

fn ps_accept(_: T, a: Args) -> R<u64> {
    let fd = open_fd(a.r(0))?;
    let timeout: i32 = a.r(0).get(offset!(b"java/net/AbstractPlainSocketImpl", b"timeout", b"I"));
    if timeout > 0 && !wait_fd(fd, libc::POLLIN, timeout)? {
        return Err(throw("java/net/SocketTimeoutException", "Accept timed out"));
    }
    let (f, sa) = loop {
        match accept(fd) {
            Ok(x) => break x,
            Err(libc::EINTR) => {}
            // What accepting on the dead socket of `pre_close` gives.
            Err(libc::EINVAL | libc::EOPNOTSUPP) => return Err(closed()),
            Err(e) => return Err(socket_error_on(impl_fd(a.r(0))?, e)),
        }
    };
    let ia = new_inet4(None, addr_of(&sa))?;
    let s = a.r(1);
    set_fd(impl_fd(s)?, f)?;
    s.set_ref(offset!(b"java/net/SocketImpl", b"address", b"Ljava/net/InetAddress;"), ia);
    s.set(offset!(b"java/net/SocketImpl", b"port", b"I"), port_of(&sa));
    let local = offset!(b"java/net/SocketImpl", b"localport", b"I");
    s.set(local, a.r(0).get::<i32>(local));
    Ok(0)
}

/// socketRead0(this, fd, b, off, len, timeout)
fn socket_read(_: T, a: Args) -> R<u64> {
    let fd = fd_of(a.r(1))?;
    if fd < 0 {
        return Err(closed());
    }
    if a.i(5) > 0 && !wait_fd(fd, libc::POLLIN, a.i(5))? {
        return Err(throw("java/net/SocketTimeoutException", "Read timed out"));
    }
    let mut b = vec![0u8; (a.i(4).max(0) as usize).min(64 << 10)];
    loop {
        match call(|| unsafe { libc::read(fd, b.as_mut_ptr() as *mut _, b.len()) as i64 }) {
            Ok(0) => return Ok((-1).v()),
            Ok(n) => {
                let n = n as usize;
                a.r(2).data::<u8>()[a.i(3) as usize..][..n].copy_from_slice(&b[..n]);
                return Ok(n as u64);
            }
            Err(libc::EINTR) => {}
            Err(libc::ECONNRESET | libc::EPIPE) => return Err(throw("sun/net/ConnectionResetException", "Connection reset")),
            Err(e) => return Err(socket_error_on(a.r(1), e)),
        }
    }
}
/// socketWrite0(this, fd, b, off, len): copied out in chunks, so that the
/// write can block outside the VM.
fn socket_write(_: T, a: Args) -> R<u64> {
    let fd = fd_of(a.r(1))?;
    if fd < 0 {
        return Err(closed());
    }
    let (start, len) = (a.i(3) as usize, a.i(4) as usize);
    let mut off = 0;
    while off < len {
        let n = (len - off).min(64 << 10);
        let b = a.r(2).data::<u8>()[start + off..][..n].to_vec();
        match call(|| unsafe { libc::write(fd, b.as_ptr() as *const _, n) as i64 }) {
            Ok(n) => off += n as usize,
            Err(libc::EINTR) => {}
            Err(e) => return Err(socket_error_on(a.r(1), e)),
        }
    }
    Ok(0)
}

// ------------------------------------------------------------- names, interfaces

fn host_name() -> Vec<u8> {
    let mut b = [0u8; 256];
    unsafe { libc::gethostname(b.as_mut_ptr() as *mut _, b.len() - 1) };
    let n = CStr::from_bytes_until_nul(&b).unwrap_or_default().to_bytes();
    if n.is_empty() { b"localhost".to_vec() } else { n.to_vec() }
}

fn lookup_host(_: T, a: Args) -> R<u64> {
    if a.r(1).is_null() {
        return Err(npe());
    }
    let host = utf8(a.r(1), false);
    let name = String::from_utf8_lossy(&host).into_owned();
    let mut found: Vec<Ipv4Addr> = vec![];
    let addrs = threads::blocking(|| (name.as_str(), 0).to_socket_addrs());
    for s in addrs.into_iter().flatten() {
        if let IpAddr::V4(ip) = s.ip() {
            if !found.contains(&ip) {
                found.push(ip);
            }
        }
    }
    if found.is_empty() && (name.eq_ignore_ascii_case("localhost") || host == host_name()) {
        found.push(Ipv4Addr::LOCALHOST);
    }
    if found.is_empty() {
        return Err(throw("java/net/UnknownHostException", &format!("{name}: Name or service not known")));
    }
    let r = handle(new_array(boot_class(b"[Ljava/net/InetAddress;")?, found.len() as i32)?);
    for (i, &ip) in found.iter().enumerate() {
        let x = new_inet4(Some(&host), ip)?;
        r.get().set_elem(i, x);
    }
    Ok(r.get().v())
}

struct IfAddr {
    addr: Ipv4Addr,
    mask_len: i16,
    broadcast: Option<Ipv4Addr>,
}
struct Interface {
    name: Vec<u8>,
    index: i32,
    flags: u32,
    mac: Option<[u8; 6]>,
    addrs: Vec<IfAddr>,
}

/// Every interface, with its IPv4 addresses.
fn all_links() -> R<Vec<Interface>> {
    let mut list = std::ptr::null_mut();
    if unsafe { libc::getifaddrs(&mut list) } != 0 {
        return Err(socket_error(Error::last_os_error().raw_os_error().unwrap_or(0)));
    }
    let mut v: Vec<Interface> = vec![];
    let ip = |p: *const libc::sockaddr| addr_of(unsafe { &*(p as *const sockaddr_in) });
    let mut p = list;
    while !p.is_null() {
        let x = unsafe { &*p };
        p = x.ifa_next;
        let cname = unsafe { CStr::from_ptr(x.ifa_name) };
        // Aliases ("eth0:1") count as addresses of their interface.
        let name = cname.to_bytes().split(|&c| c == b':').next().unwrap();
        let i = v.iter().position(|i| i.name == name).unwrap_or_else(|| {
            let index = unsafe { libc::if_nametoindex(x.ifa_name) } as i32;
            v.push(Interface { name: name.to_vec(), index, flags: x.ifa_flags, mac: None, addrs: vec![] });
            v.len() - 1
        });
        if x.ifa_addr.is_null() {
            continue;
        }
        match unsafe { (*x.ifa_addr).sa_family } as i32 {
            libc::AF_INET => {
                let has = x.ifa_flags & libc::IFF_BROADCAST as u32 != 0 && !x.ifa_ifu.is_null();
                v[i].addrs.push(IfAddr {
                    addr: ip(x.ifa_addr),
                    mask_len: if x.ifa_netmask.is_null() { 0 } else { u32::from(ip(x.ifa_netmask)).count_ones() as i16 },
                    broadcast: has.then(|| ip(x.ifa_ifu)),
                });
            }
            libc::AF_PACKET => {
                let ll = unsafe { &*(x.ifa_addr as *const libc::sockaddr_ll) };
                v[i].mac = ll.sll_addr[..6].try_into().ok();
            }
            _ => {}
        }
    }
    unsafe { libc::freeifaddrs(list) };
    Ok(v)
}
/// Those with an address, which are what Java lists.
fn interfaces() -> R<Vec<Interface>> {
    Ok(all_links()?.into_iter().filter(|i| !i.addrs.is_empty()).collect())
}
fn named(name: Ref) -> R<Interface> {
    if name.is_null() {
        return Err(npe());
    }
    let name = utf8(name, false);
    all_links()?.into_iter().find(|i| i.name == name).ok_or_else(|| throw("java/net/SocketException", "No such device"))
}
fn find_interface(f: impl Fn(&Interface) -> bool) -> R<u64> {
    match interfaces()?.into_iter().find(f) {
        Some(i) => Ok(new_interfaces(&[i])?.elem(0).v()),
        None => Ok(0),
    }
}
fn new_interfaces(list: &[Interface]) -> R<Ref> {
    let k = boot_class(b"java/net/NetworkInterface")?;
    let bk = boot_class(b"java/net/InterfaceAddress")?;
    init_class(k)?;
    init_class(bk)?;
    let ctor = declared(k, b"<init>", b"(Ljava/lang/String;I[Ljava/net/InetAddress;)V")?;
    let out = handle(new_array(array_class_of(k), list.len() as i32)?);
    for (n, i) in list.iter().enumerate() {
        let addrs = handle(new_array(boot_class(b"[Ljava/net/InetAddress;")?, i.addrs.len() as i32)?);
        let binds = handle(new_array(array_class_of(bk), i.addrs.len() as i32)?);
        for (j, x) in i.addrs.iter().enumerate() {
            let b = new_object(bk)?;
            binds.get().set_elem(j, b);
            b.set(offset!(b"java/net/InterfaceAddress", b"maskLength", b"S"), x.mask_len);
            let ia = new_inet4(None, x.addr)?;
            addrs.get().set_elem(j, ia);
            binds.get().elem(j).set_ref(offset!(b"java/net/InterfaceAddress", b"address", b"Ljava/net/InetAddress;"), ia);
            if let Some(bc) = x.broadcast {
                let bc = new_inet4(None, bc)?;
                binds.get().elem(j).set_ref(offset!(b"java/net/InterfaceAddress", b"broadcast", b"Ljava/net/Inet4Address;"), bc);
            }
        }
        let name = handle(new_string(&i.name)?);
        let x = handle(new_object(k)?);
        crate::vm::call(ctor, &[x.get().v(), name.get().v(), i.index.v(), addrs.get().v()])?;
        let o = x.get();
        o.set_ref(offset!(b"java/net/NetworkInterface", b"displayName", b"Ljava/lang/String;"), name.get());
        o.set_ref(offset!(b"java/net/NetworkInterface", b"bindings", b"[Ljava/net/InterfaceAddress;"), binds.get());
        o.set_ref(offset!(b"java/net/NetworkInterface", b"childs", b"[Ljava/net/NetworkInterface;"), new_array(array_class_of(k), 0)?);
        out.get().set_elem(n, o);
    }
    Ok(out.get())
}
