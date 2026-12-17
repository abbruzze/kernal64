package ucesoft.cbm.expansion

import com.sun.net.httpserver.{HttpExchange, HttpServer}

import java.io.IOException
import java.net.{InetSocketAddress, NetworkInterface, ServerSocket}
import java.nio.charset.StandardCharsets.ISO_8859_1
import scala.collection.mutable.ArrayBuffer

/**
 * Tests the WiC64 userport protocol engine simulating the C64 side of the handshake:
 * every write/read on PB is a PC2 handshake, FLAG2 handshakes from the WiC64 are counted.
 */
class WiC64Suite extends munit.FunSuite {
  private class ManualTiming extends WiC64.Timing {
    var now = 0L
    private val queue = ArrayBuffer.empty[(Long, () => Unit)]
    override def currentCycles: Long = now
    override def clockHz: Double = 1000000.0
    override def schedule(delayCycles: Long)(action: => Unit): Unit = queue += ((now + delayCycles, () => action))
    def advance(cycles: Long): Unit = {
      val target = now + cycles
      var due = queue.indices.filter(queue(_)._1 <= target)
      while (due.nonEmpty) {
        val i = due.minBy(queue(_)._1)
        val (when, action) = queue.remove(i)
        now = math.max(now, when)
        action()
        due = queue.indices.filter(queue(_)._1 <= target)
      }
      now = target
    }
    def runAll(): Unit = while (queue.nonEmpty) {
      val i = queue.indices.minBy(queue(_)._1)
      val (when, action) = queue.remove(i)
      now = math.max(now, when)
      action()
    }
  }

  private var timing: ManualTiming = _
  private var flags = 0
  private val RECEIVING = 4
  private val SENDING = 0

  override def beforeEach(context: BeforeEach): Unit = {
    timing = new ManualTiming
    WiC64.timing = timing
    flags = 0
    WiC64.flag2Action = () => flags += 1
    WiC64.ipAddressProvider = () => "192.168.1.64"
    WiC64.setFirmware(WiC64.FIRMWARE_2)
    WiC64.resetWiC64()
    WiC64.enabled = true
    WiC64.setMode(SENDING)
  }

  override def afterEach(context: AfterEach): Unit = {
    WiC64.enabled = false
  }

  // ------------------------------- C64 side ---------------------------------
  private def bytes(s: String): Seq[Int] = s.getBytes(ISO_8859_1).map(_ & 0xFF).toSeq

  /** @return the number of FLAG2 handshakes received while sending */
  private def send(data: Seq[Int]): Int = {
    WiC64.setMode(RECEIVING)
    val before = flags
    data.foreach(WiC64.write)
    flags - before
  }

  /** switches to receiving, waits for the command to complete and reads header + payload */
  private def receive(headerSize: Int, size: Array[Int] => Int, extraBytes: Int = 0): (Array[Int], Array[Int]) = {
    WiC64.setMode(SENDING)
    timing.runAll()
    WiC64.read() // dummy read
    val h = Array.fill(headerSize)(WiC64.read())
    val d = Array.fill(size(h) + extraBytes)(WiC64.read())
    (h, d)
  }

  private def str(d: Array[Int]): String = new String(d.map(_.toByte), ISO_8859_1)

  private def standard(cmd: Int, payload: Seq[Int] = Nil): (Int, Array[Int]) = {
    send(Seq('R'.toInt, cmd, payload.length & 0xFF, (payload.length >> 8) & 0xFF) ++ payload)
    val (h, d) = receive(3, h => h(1) | h(2) << 8)
    (h(0), d)
  }

  private def legacy(cmd: Int, payload: Seq[Int] = Nil, extraBytes: Int = 0): Array[Int] = {
    val len = payload.length + 4
    send(Seq('W'.toInt, len & 0xFF, (len >> 8) & 0xFF, cmd) ++ payload)
    receive(2, h => h(0) << 8 | h(1), extraBytes)._2
  }

  private def extended(cmd: Int, payload: Seq[Int] = Nil): (Int, Array[Int]) = {
    val l = payload.length
    send(Seq('E'.toInt, cmd, l & 0xFF, (l >> 8) & 0xFF, (l >> 16) & 0xFF, (l >> 24) & 0xFF) ++ payload)
    val (h, d) = receive(5, h => h(1) | h(2) << 8 | h(3) << 16 | h(4) << 24)
    (h(0), d)
  }

  private def withHttpServer(handler: HttpExchange => Unit)(test: Int => Unit): Unit = {
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext("/", ex => try handler(ex) finally ex.close())
    server.start()
    try test(server.getAddress.getPort) finally server.stop(0)
  }

  private def reply(ex: HttpExchange, code: Int, body: Array[Byte]): Unit = {
    ex.sendResponseHeaders(code, if (body.isEmpty) -1 else body.length)
    if (body.nonEmpty) ex.getResponseBody.write(body)
  }

  // ------------------------------- Framing ----------------------------------
  test("standard protocol: version numbers") {
    val (status, data) = standard(0x26)
    assertEquals(status, WiC64.SUCCESS)
    assertEquals(data.toSeq, Seq(2, 1, 1, 0))
  }

  test("standard protocol: version string is zero terminated") {
    val (status, data) = standard(0x00)
    assertEquals(status, WiC64.SUCCESS)
    assertEquals(str(data), "2.1.1\u0000")
  }

  test("legacy protocol: echo, big endian size without status") {
    assertEquals(str(legacy(0xFE, bytes("HELLO"))), "HELLO")
  }

  test("extended protocol: 32 bit sizes for HTTP, other commands are refused without answer") {
    send(Seq('E'.toInt, 0xFE, 1, 0, 0, 0, 0x41))
    WiC64.setMode(SENDING)
    val before = flags
    timing.runAll()
    assertEquals(flags, before, "no response ready handshake expected")
    assertEquals(WiC64.read(), 0)
    assertEquals(flags, before)
  }

  test("handshakes: one FLAG per received byte, response ready, dummy read and every byte but the last") {
    val sent = send(Seq('R'.toInt, 0xFE, 3, 0, 1, 2, 3))
    assertEquals(sent, 7)
    WiC64.setMode(SENDING)
    val before = flags
    timing.runAll()
    assertEquals(flags - before, 1, "response ready")
    WiC64.read() // dummy
    assertEquals(flags - before, 2)
    val read = Array.fill(6)(WiC64.read())
    assertEquals(read.toSeq, Seq(0, 3, 0, 1, 2, 3))
    assertEquals(flags - before, 2 + 5, "no FLAG after the last byte")
  }

  test("undefined command and status message in PETSCII") {
    val (status, _) = standard(0x77)
    assertEquals(status, WiC64.CLIENT_ERROR)
    val (s2, msg) = standard(0x2A, Seq(1))
    assertEquals(s2, WiC64.SUCCESS)
    assertEquals(str(msg), "UNDEFINED COMMAND ID 0X77\u0000")
  }

  test("force error") {
    assertEquals(standard(0xFD)._1, WiC64.INTERNAL_ERROR)
  }

  test("deprecated commands answer with the reason") {
    assert(str(legacy(0x25)).startsWith("Command $25 has been deprecated"))
  }

  test("set server always answers, get server returns it") {
    val (s, d) = standard(0x08, bytes("http://example.org/"))
    assertEquals(s, WiC64.SUCCESS)
    assertEquals(d.length, 0)
    assertEquals(str(standard(0x12)._2), "http://example.org/\u0000")
  }

  test("timezone: index as low/high digit, offset returned as string") {
    standard(0x16, Seq(2, 0))
    assertEquals(str(standard(0x17)._2), "3600\u0000")
  }

  test("transfer timeout resets an incomplete request") {
    send(Seq('R'.toInt, 0xFE)) // incomplete header
    timing.advance(2000000)    // 2 seconds
    assertEquals(standard(0x26)._2.toSeq, Seq(2, 1, 1, 0))
  }

  test("aborted response: a new request drops the pending response") {
    send(Seq('R'.toInt, 0xFE, 2, 0, 9, 9))
    WiC64.setMode(SENDING)
    timing.runAll()
    WiC64.read() // dummy
    WiC64.read() // status only
    assertEquals(standard(0x26)._2.toSeq, Seq(2, 1, 1, 0))
  }

  // ------------------------------- Firmware 1.x -----------------------------
  test("firmware 1.x accepts only the legacy protocol") {
    WiC64.setFirmware(WiC64.FIRMWARE_1)
    assertEquals(send(Seq('R'.toInt, 0x00, 0, 0)), 0)
    assertEquals(str(legacy(0x00)), "WIC64FWV:K1.0.2")
  }

  test("firmware 1.x: save and read prefs") {
    WiC64.setFirmware(WiC64.FIRMWARE_1)
    assertEquals(str(legacy(0x1A, bytes("x\u0001name\u0001value\u0001OK"))), "OK")
    assertEquals(str(legacy(0x19, bytes("name"))), "value")
  }

  test("firmware 1.x: HTTP POST error returns !0") {
    WiC64.setFirmware(WiC64.FIRMWARE_1)
    withHttpServer(ex => reply(ex, 500, Array.emptyByteArray)) { port =>
      val payload = bytes(s"http://127.0.0.1:$port/up") ++ Seq(1, 0) ++ bytes("data")
      assertEquals(str(legacy(0x24, payload)), "!0")
    }
  }

  // ------------------------------- Firmware 4.x -----------------------------
  test("firmware 4.x: legacy version string is the one checked by start.prg") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(str(legacy(0x00)), "WIC64FWV:0040")
  }

  test("firmware 4.x: standard protocol reports 40.0.0") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    val (s, d) = standard(0x00)
    assertEquals(s, WiC64.SUCCESS)
    assertEquals(str(d), "40.0.0\u0000")
    assertEquals(standard(0x26)._2.toSeq, Seq(40, 0, 0, 0))
  }

  test("firmware 4.x: $26 sets the upload server with the legacy protocol") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(legacy(0x26, bytes("http://example.org/")).length, 0)
  }

  test("firmware 4.x: commands deprecated by 2.x work again") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(str(legacy(0x1A, bytes("x\u0001name\u0001value\u0001OK"))), "OK")
    assertEquals(str(legacy(0x19, bytes("name"))), "value")
    assertEquals(str(legacy(0x18)), "0")
    // same command with the standard protocol: status + unwrapped payload
    val (s, d) = standard(0x19, bytes("name"))
    assertEquals(s, WiC64.SUCCESS)
    assertEquals(str(d), "value")
  }

  test("firmware 4.x: remote control poll answers empty, peek data has no answer") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(legacy(0x50).length, 0)
    send(Seq('W'.toInt, 7, 0, 0x51, 0x00, 0x04, 0x20))
    WiC64.setMode(SENDING)
    val before = flags
    timing.runAll()
    assertEquals(flags, before, "no response ready handshake expected")
    // the next request works normally
    assertEquals(str(legacy(0x00)), "WIC64FWV:0040")
  }

  test("firmware 2.x: $50 is undefined") {
    assertEquals(standard(0x50)._1, WiC64.CLIENT_ERROR)
  }

  test("MAC address is always valid, even when the selected interface has none") {
    import scala.jdk.CollectionConverters._
    val macRegex = "([0-9A-F]{2}:){5}[0-9A-F]{2}\u0000"
    val loopback = NetworkInterface.getNetworkInterfaces.asScala.find(_.isLoopback)
    try {
      loopback.foreach { lo =>
        WiC64.setNetworkInterface(lo) // the loopback interface has no hardware address
        assert(str(standard(0x14)._2).matches(macRegex), "MAC with the selected interface without hardware address")
        assert(!str(standard(0x14)._2).contains("N/A"))
      }
      WiC64.setNetworkInterface(null)
      assert(str(standard(0x14)._2).matches(macRegex), "MAC without selected interface")
    }
    finally WiC64.setNetworkInterface(null)
  }

  test("firmware 4.x: $63 is the factory reset only with the legacy protocol") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    standard(0x08, bytes("http://example.org/"))
    // standard protocol: game list (not emulated), the settings are kept
    assertEquals(standard(0x63)._1, WiC64.CLIENT_ERROR)
    assertEquals(str(standard(0x12)._2), "http://example.org/\u0000")
    // legacy protocol: factory reset, no answer
    send(Seq('W'.toInt, 4, 0, 0x63))
    WiC64.setMode(SENDING)
    timing.runAll()
    assertEquals(str(standard(0x12)._2), "http://x.wic64.net/prg/\u0000")
  }

  test("firmware 4.x: network games are not emulated") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(standard(0x60)._1, WiC64.CLIENT_ERROR)
  }

  test("firmware 2.x still reports the legacy commands as deprecated") {
    assertEquals(str(legacy(0x00)), "2.1.1\u0000")
    assert(str(legacy(0x19, bytes("name"))).startsWith("Command $19 has been deprecated"))
  }

  // ------------------------------- Images (4.x) -----------------------------
  private def le32(d: Array[Int], at: Int): Long = (0 until 4).map(i => d(at + i).toLong << (i * 8)).sum
  private def imageReadPayload(offset: Long, length: Int): Seq[Int] =
    (0 until 4).map(i => ((offset >> (i * 8)) & 0xFF).toInt) ++ Seq(length & 0xFF, (length >> 8) & 0xFF)
  private val d64 = Array.tabulate[Byte](174848)(i => ((i * 7 + i / 256) & 0xFF).toByte)

  private def withD64Server(test: Int => Unit): Unit = withHttpServer { ex =>
    if (ex.getRequestURI.getPath == "/disk.d64") reply(ex, 200, d64) else reply(ex, 404, Array.emptyByteArray)
  }(test)

  test("firmware 4.x: image load answers size and CRC-32, image info returns the image URL") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(standard(0x72)._1, WiC64.SUCCESS)
    assertEquals(standard(0x72)._2.length, 0, "no image loaded: empty info, status 0")
    withD64Server { port =>
      val url = s"http://127.0.0.1:$port/disk.d64"
      val (s, d) = standard(0x70, bytes(url))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.length, 8)
      val crc = new java.util.zip.CRC32
      crc.update(d64)
      assertEquals(le32(d, 0), 174848L)
      assertEquals(le32(d, 4), crc.getValue)
      val (si, info) = standard(0x72)
      assertEquals(si, WiC64.SUCCESS)
      assertEquals(str(info), url)
    }
  }

  test("firmware 4.x: image read returns the data followed by the two checksums") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    withD64Server { port =>
      standard(0x70, bytes(s"http://127.0.0.1:$port/disk.d64"))
      val offset = 357L * 256 // track 18
      val length = 19 * 256
      val (s, d) = standard(0x71, imageReadPayload(offset, length))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.length, length + 2)
      val expected = d64.slice(offset.toInt, offset.toInt + length).map(_ & 0xFF)
      assertEquals(d.take(length).toSeq, expected.toSeq)
      var s1 = 0
      var s2 = 0
      expected.foreach { b => s1 = (s1 + b) & 0xFF; s2 = (s2 + s1) & 0xFF }
      assertEquals(d(length), s1)
      assertEquals(d(length + 1), s2)
    }
  }

  test("firmware 4.x: image read errors") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(standard(0x71, imageReadPayload(0, 256))._1, WiC64.CLIENT_ERROR) // no image loaded
    withD64Server { port =>
      standard(0x70, bytes(s"http://127.0.0.1:$port/disk.d64"))
      assertEquals(standard(0x71, Seq(0, 0, 0))._1, WiC64.CLIENT_ERROR)                        // payload too short
      assertEquals(standard(0x71, imageReadPayload(174848 - 255, 256))._1, WiC64.CLIENT_ERROR) // range outside
      assertEquals(standard(0x71, imageReadPayload(0, 0xFFFF))._1, WiC64.CLIENT_ERROR)         // too large for R
      val (s, d) = extended(0x71, imageReadPayload(0, 0xFFFF))                                 // ... but fine with E
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.length, 0xFFFF + 2)
    }
  }

  test("firmware 4.x: a failed image load drops the previous image") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    withD64Server { port =>
      standard(0x70, bytes(s"http://127.0.0.1:$port/disk.d64"))
      assertEquals(standard(0x70, bytes(s"http://127.0.0.1:$port/missing.d64"))._1, WiC64.SERVER_ERROR)
      assertEquals(standard(0x72)._2.length, 0)
      assertEquals(standard(0x71, imageReadPayload(0, 256))._1, WiC64.CLIENT_ERROR)
    }
  }

  test("firmware 2.x: image commands are undefined") {
    assertEquals(standard(0x72)._1, WiC64.CLIENT_ERROR)
    assertEquals(standard(0x73, bytes("http://example.org/"))._1, WiC64.CLIENT_ERROR)
  }

  // ------------------------------- Folders (4.x) ----------------------------
  /** parses the $73 answer: count + "<type><name>\0" entries */
  private def entries(d: Array[Int]): Seq[(Char, String)] = {
    val count = d(0) | d(1) << 8
    var i = 2
    (0 until count).map { _ =>
      val kind = d(i).toChar
      val end = d.indexOf(0, i + 1)
      val name = str(d.slice(i + 1, end))
      i = end + 1
      (kind, name)
    }
  }

  private def withFolderServer(test: Int => Unit): Unit = withHttpServer { ex =>
    ex.getRequestURI.getRawPath match {
      case "/c64/disks/" =>
        reply(ex, 200, "Games/\nmy%20disk.d64\nreadme.txt\ntool.PRG\n.hidden.d64\n".getBytes(ISO_8859_1))
      case "/c64/html/" =>
        reply(ex, 200, ("<html><a href=\"?C=N;O=D\">Name</a><a href=\"/c64/\">Parent Directory</a>" +
          "<a href=\"demo.d64\">demo.d64</a><a href='sub/'>sub/</a><a href=\"index.html\">x</a></html>").getBytes(ISO_8859_1))
      case "/c64/empty/" => reply(ex, 200, Array.emptyByteArray)
      case _ => reply(ex, 404, Array.emptyByteArray)
    }
  }(test)

  private def entryURL(index: Int): (Int, String) = {
    val (s, d) = standard(0x74, Seq(index & 0xFF, index >> 8))
    (s, str(d))
  }

  test("firmware 4.x: folder listing from d64dir.php lines") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    withFolderServer { port =>
      val folder = s"http://127.0.0.1:$port/c64/disks/"
      val (s, d) = standard(0x73, bytes(folder))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(entries(d), Seq(('/', "Games"), ('D', "my disk.d64"), ('P', "tool.PRG")))
      assertEquals(entryURL(0), (WiC64.SUCCESS, folder + "Games/"))
      assertEquals(entryURL(1), (WiC64.SUCCESS, folder + "my%20disk.d64"))
      assertEquals(entryURL(0xFFFE), (WiC64.SUCCESS, folder))
      assertEquals(entryURL(0xFFFF), (WiC64.SUCCESS, s"http://127.0.0.1:$port/c64/"))
      assertEquals(entryURL(3)._1, WiC64.CLIENT_ERROR) // no such entry
    }
  }

  test("firmware 4.x: folder given without slash or as d64dir.php") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    withFolderServer { port =>
      assertEquals(entries(standard(0x73, bytes(s"http://127.0.0.1:$port/c64/disks"))._2).length, 3)
      assertEquals(entryURL(0xFFFE)._2, s"http://127.0.0.1:$port/c64/disks/")
    }
  }

  test("firmware 4.x: folder listing from an HTML index") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    withFolderServer { port =>
      val (s, d) = standard(0x73, bytes(s"http://127.0.0.1:$port/c64/html/"))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(entries(d), Seq(('D', "demo.d64"), ('/', "sub")))
    }
  }

  test("firmware 4.x: empty folder, root folder and errors") {
    WiC64.setFirmware(WiC64.FIRMWARE_4)
    assertEquals(entryURL(0)._1, WiC64.CLIENT_ERROR)                    // no directory loaded
    assertEquals(standard(0x74, Seq(0))._1, WiC64.CLIENT_ERROR)         // index expected
    withFolderServer { port =>
      val (s, d) = standard(0x73, bytes(s"http://127.0.0.1:$port/c64/empty/"))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.toSeq, Seq(0, 0))
      assertEquals(standard(0x73, bytes(s"http://127.0.0.1:$port/missing/"))._1, WiC64.SERVER_ERROR)
      assertEquals(entryURL(0xFFFE)._1, WiC64.CLIENT_ERROR)             // the failed load drops the listing
    }
    withHttpServer(ex => reply(ex, 200, "a.d64\n".getBytes(ISO_8859_1))) { port =>
      standard(0x73, bytes(s"http://127.0.0.1:$port/"))
      assertEquals(entryURL(0xFFFF)._2, s"http://127.0.0.1:$port/")    // root: parent = itself
    }
  }

  // ------------------------------- HTTP -------------------------------------
  test("HTTP GET: standard protocol, status >= 400 is a server error") {
    withHttpServer { ex =>
      if (ex.getRequestURI.getPath == "/ok") {
        assertEquals(ex.getRequestHeaders.getFirst("User-Agent"), "WiC64/2.1.1 (ESP32)")
        reply(ex, 200, "content".getBytes(ISO_8859_1))
      }
      else reply(ex, 404, Array.emptyByteArray)
    } { port =>
      val (s, d) = standard(0x01, bytes(s"http://127.0.0.1:$port/ok"))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(str(d), "content")
      assertEquals(standard(0x01, bytes(s"http://127.0.0.1:$port/missing"))._1, WiC64.SERVER_ERROR)
      assertEquals(str(standard(0x2A, Seq(0))._2).length, "404 Not Found".length + 1)
    }
  }

  test("HTTP GET: legacy protocol lies about .prg size and reports errors as !0") {
    withHttpServer { ex =>
      if (ex.getRequestURI.getPath.endsWith(".prg")) {
        assertEquals(ex.getRequestHeaders.getFirst("User-Agent"), "ESP32HTTPClient")
        reply(ex, 200, Array[Byte](0x01, 0x08, 1, 2, 3))
      }
      else reply(ex, 500, Array.emptyByteArray)
    } { port =>
      val prg = legacy(0x01, bytes(s"http://127.0.0.1:$port/game.prg"), extraBytes = 2)
      assertEquals(prg.toSeq, Seq(0x01, 0x08, 1, 2, 3))
      assertEquals(str(legacy(0x01, bytes(s"http://127.0.0.1:$port/err"))), "!0")
    }
  }

  test("HTTP: security token headers are used for %mac") {
    withHttpServer { ex =>
      ex.getResponseHeaders.add("WiC64-Security-Token-Key", "tk")
      ex.getResponseHeaders.add("WiC64-Security-Token", "SECRET")
      reply(ex, 200, ex.getRequestURI.getQuery.getBytes(ISO_8859_1))
    } { port =>
      standard(0x01, bytes(s"http://127.0.0.1:$port/login?first"))
      val (_, d) = standard(0x01, bytes(s"http://127.0.0.1:$port/q?%mac"))
      assert(str(d).endsWith("SECRET"), str(d))
      assert(!str(d).contains(":"))
    }
  }

  test("HTTP POST: URL and multipart data") {
    withHttpServer { ex =>
      assertEquals(ex.getRequestMethod, "POST")
      assertEquals(ex.getRequestHeaders.getFirst("Content-Type"), "multipart/form-data;boundary=\"WiC64-Binary-Data\"")
      reply(ex, 200, ex.getRequestBody.readAllBytes())
    } { port =>
      assertEquals(standard(0x28, bytes(s"http://127.0.0.1:$port/post"))._1, WiC64.SUCCESS)
      val (s, d) = standard(0x2B, Seq(0x00, 0xFF, 0x41))
      assertEquals(s, WiC64.SUCCESS)
      val expected = "--WiC64-Binary-Data\nContent-Disposition: form-data; name=\"data\"\r\n\r\n\u0000\u00FFA\r\n--WiC64-Binary-Data--\r\n"
      assertEquals(str(d), expected)
    }
  }

  test("HTTP: responses >= 64K only with the extended protocol") {
    val big = Array.tabulate[Byte](70000)(i => (i & 0xFF).toByte)
    withHttpServer(ex => reply(ex, 200, big)) { port =>
      val (s, d) = extended(0x01, bytes(s"http://127.0.0.1:$port/big"))
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.length, 70000)
      assertEquals(d.map(_.toByte).toSeq, big.toSeq)
      val (s2, d2) = standard(0x01, bytes(s"http://127.0.0.1:$port/big"))
      assertEquals(s2, WiC64.SUCCESS)
      assertEquals(d2.length, 0xFFFF)
    }
  }

  test("HTTP: connection error is a network error") {
    val port = { val s = new ServerSocket(0) ; try s.getLocalPort finally s.close() }
    assertEquals(standard(0x01, bytes(s"http://127.0.0.1:$port/"))._1, WiC64.NETWORK_ERROR)
  }

  // ------------------------------- TCP --------------------------------------
  private def withEchoServer(test: Int => Unit): Unit = {
    val server = new ServerSocket(0)
    val t = new Thread(() => {
      try {
        val s = server.accept()
        val in = s.getInputStream
        val out = s.getOutputStream
        var b = in.read()
        while (b >= 0) { out.write(b) ; out.flush() ; b = in.read() }
        s.close()
      } catch { case _: IOException => }
    })
    t.setDaemon(true)
    t.start()
    try test(server.getLocalPort) finally server.close()
  }

  private def waitAvailable(n: Int): Unit = {
    var tries = 0
    var available = 0
    while (available < n && tries < 100) {
      val (_, d) = standard(0x30)
      available = d(0) | d(1) << 8
      if (available < n) Thread.sleep(20)
      tries += 1
    }
    assert(available >= n, s"available=$available")
  }

  test("TCP: raw connection open/write/available/read/close") {
    withEchoServer { port =>
      assertEquals(standard(0x21, bytes(s"127.0.0.1:$port"))._1, WiC64.SUCCESS)
      assertEquals(standard(0x23, Seq(0xFF, 0xFB, 0x01))._1, WiC64.SUCCESS) // telnet IAC bytes must pass untouched
      waitAvailable(3)
      val (s, d) = standard(0x22)
      assertEquals(s, WiC64.SUCCESS)
      assertEquals(d.toSeq, Seq(0xFF, 0xFB, 0x01))
      assertEquals(standard(0x2E)._1, WiC64.SUCCESS)
      assertEquals(standard(0x30)._1, WiC64.NETWORK_ERROR)
    }
  }

  test("TCP: data of an undelivered read is sent again") {
    withEchoServer { port =>
      standard(0x21, bytes(s"127.0.0.1:$port"))
      standard(0x23, bytes("abc"))
      waitAvailable(3)
      // read aborted after the header
      send(Seq('R'.toInt, 0x22, 0, 0))
      WiC64.setMode(SENDING)
      timing.runAll()
      WiC64.read()
      WiC64.read()
      val (_, d) = standard(0x22)
      assertEquals(str(d), "abc")
      val (_, empty) = standard(0x22)
      assertEquals(empty.length, 0)
    }
  }

  test("TCP: legacy messages") {
    assertEquals(str(legacy(0x23, bytes("x"))), "!E")
    val port = { val s = new ServerSocket(0) ; try s.getLocalPort finally s.close() }
    assertEquals(str(legacy(0x21, bytes(s"127.0.0.1:$port"))), "!E")
  }

  // ------------------------------- Connection -------------------------------
  test("connection: is connected succeeds when an IP address is assigned") {
    assertEquals(standard(0x2C, Seq(1))._1, WiC64.SUCCESS)
    assertEquals(str(standard(0x06)._2), "192.168.1.64\u0000")
  }

  test("connection: without IP address HTTP, TCP and is connected fail with CONNECTION_ERROR") {
    WiC64.ipAddressProvider = () => "0.0.0.0"
    assertEquals(standard(0x2C, Seq(1))._1, WiC64.CONNECTION_ERROR)
    assertEquals(standard(0x01, bytes("http://127.0.0.1/"))._1, WiC64.CONNECTION_ERROR)
    assertEquals(standard(0x28, bytes("http://127.0.0.1/"))._1, WiC64.CONNECTION_ERROR)
    assertEquals(standard(0x21, bytes("127.0.0.1:23"))._1, WiC64.CONNECTION_ERROR)
    assertEquals(str(standard(0x2A, Seq(0))._2).length, "No IP address assigned".length + 1)
    // legacy protocol: error message in the payload
    assertEquals(str(legacy(0x01, bytes("http://127.0.0.1/"))), "!0")
    // commands not requiring a connection still work
    assertEquals(standard(0x26)._1, WiC64.SUCCESS)
  }

  // ------------------------------- Misc -------------------------------------
  test("CIA2 port B: writing DDRB does not assert PC2 (no phantom request byte)") {
    val portB = new ucesoft.cbm.peripheral.cia.CIA2Connectors.PortBConnector(ucesoft.cbm.peripheral.rs232.BridgeRS232)
    WiC64.setMode(RECEIVING)
    portB.ddr = 0xFF
    Seq('W'.toInt, 5, 0, 0xFE, 'W'.toInt).foreach(portB.write) // echo "W": the latch keeps 'W'
    timing.advance(1000000) // the launcher waits 64 frames before receiving
    val before = flags
    portB.ddr = 0x00 // PA2 still high: on real hardware this is not a handshake
    assertEquals(flags, before)
    WiC64.setMode(SENDING)
    portB.read // dummy
    val response = Array.fill(3)(portB.read)
    assertEquals(response.toSeq, Seq(0, 1, 'W'.toInt))
  }

  test("IP address is a valid IPv4 address") {
    import scala.jdk.CollectionConverters._
    val ip = WiC64.getIPAddress()
    assert(ip.matches("""\d+\.\d+\.\d+\.\d+"""), ip)
    val hasIPv4 = java.net.NetworkInterface.getNetworkInterfaces.asScala.exists(ni => ni.isUp && !ni.isLoopback && ni.getInetAddresses.asScala.exists(_.isInstanceOf[java.net.Inet4Address]))
    if (hasIPv4) assertNotEquals(ip, "0.0.0.0")
  }

  test("encoded URL") {
    val data = "http://x/?d=<$".getBytes(ISO_8859_1) ++ Array[Byte](2, 0, 0x00, 0xAB.toByte)
    assertEquals(WiC64.encodeURL(data), "http://x/?d=00ab")
  }

  test("reboot: handshake before and after reboot, no response") {
    send(Seq('R'.toInt, 0x29, 0, 0))
    WiC64.setMode(SENDING)
    val before = flags
    timing.runAll()
    assertEquals(flags - before, 2)
    assertEquals(WiC64.read(), 0)
  }
}
