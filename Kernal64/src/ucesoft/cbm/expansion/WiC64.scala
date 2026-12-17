package ucesoft.cbm.expansion

import ucesoft.cbm.{CBMComponent, CBMComponentType, Clock, ClockEvent}

import java.io._
import java.net._
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.text.SimpleDateFormat
import java.util.{Properties, TimeZone}
import java.util.concurrent.{CountDownLatch, LinkedBlockingDeque}

/**
 * WiC64 emulation.
 *
 * Two firmware flavours are supported:
 *  - 1.x (legacy): the original KiWi firmware. Only the legacy protocol ('W') is accepted.
 *  - 2.x (current): the WiC64-Team firmware (https://github.com/WiC64-Team/wic64-firmware).
 *    Legacy ('W'), standard ('R') and extended ('E') protocols are accepted.
 *  - 4.x: the KiWi rewrite (https://www.wic64.de). Same protocols as 2.x, but the commands deprecated by 2.x are
 *    available again and $00 answers with the "WIC64FWV:0040" string expected by start.prg.
 *    The network game commands ($60-$6F) are not emulated.
 *
 * Userport handshake (unchanged between firmware versions):
 *  - PA2 high = C64 sends (WiC64 receives), PA2 low = C64 receives
 *  - every access to PB (PC2) is a handshake from the C64
 *  - FLAG2 is the handshake from the WiC64 to the C64
 */
object WiC64 extends CBMComponent with Runnable {
  override val componentID: String = "WiC64"
  override val componentType: CBMComponentType.Type = CBMComponentType.USER_PORT

  trait WiC64Listener {
    def onCMD(cmdDescr:String): Unit
    def turnGreenLed(on:Boolean): Unit
    def log(info:String): Unit
    def newFirmwareAvaiilable(newVer:Int,oldVer:Int): Unit
  }

  /** Emulated time source: abstracted so that the protocol engine can be tested without a running system clock */
  private[cbm] trait Timing {
    def currentCycles: Long
    def clockHz: Double
    def schedule(delayCycles: Long)(action: => Unit): Unit
  }

  private object SystemClockTiming extends Timing {
    private def clk = Clock.systemClock
    override def currentCycles: Long = if (clk != null) clk.currentCycles else 0L
    override def clockHz: Double = if (clk != null) clk.getClockHz else 985248.0
    override def schedule(delayCycles: Long)(action: => Unit): Unit = clk.schedule(new ClockEvent("WiC64", clk.currentCycles + delayCycles, _ => action))
  }

  private[cbm] var timing: Timing = SystemClockTiming

  var flag2Action : () => Unit = _

  @volatile private var _enabled = false

  // ======================== Firmware ========================================
  final val FIRMWARE_1 = 1
  final val FIRMWARE_2 = 2
  final val FIRMWARE_4 = 4
  @volatile private var firmware = FIRMWARE_2

  private final val FIRMWARE_1_VERSION = "WIC64FWV:K1.0.2"
  private final val FIRMWARE_2_VERSION = Array(2, 1, 1, 0) // major, minor, patch, devel
  private final val FIRMWARE_2_VERSION_STRING = FIRMWARE_2_VERSION.take(3).mkString(".")
  // 4.0 (KiWi rewrite, https://www.wic64.de/entwickler.html): command $00 answers "WIC64FWV:0040" with the legacy protocol
  // (this is what start.prg and the WiC64 library 4.0 check) and "40.0.0" with the standard and extended ones.
  private final val FIRMWARE_4_LEGACY_VERSION = "WIC64FWV:0040"
  private final val FIRMWARE_4_VERSION = Array(40, 0, 0, 0)
  private final val FIRMWARE_4_VERSION_STRING = FIRMWARE_4_VERSION.take(3).mkString(".")

  final val SSID = "KERNALSID"
  private final val RSSI = "-30"
  private final val DEFAULT_SERVER_1 = "http://www.wic64.de/prg/"
  private final val DEFAULT_SERVER_2 = "http://x.wic64.net/prg/"

  // ======================== Status codes (2.x) ==============================
  final val SUCCESS = 0
  final val INTERNAL_ERROR = 1
  final val CLIENT_ERROR = 2
  final val CONNECTION_ERROR = 3
  final val NETWORK_ERROR = 4
  final val SERVER_ERROR = 5

  // ======================== Protocols =======================================
  private[cbm] sealed abstract class Protocol(val id:Int, val name:String, val requestHeaderSize:Int, val isLegacy:Boolean = false) {
    /** @return (command id, payload size) */
    def parseHeader(h:Array[Int]): (Int,Long)
    def responseHeader(status:Int, size:Long): Array[Byte]
  }
  private[cbm] object LegacyProtocol extends Protocol('W',"legacy",3,isLegacy = true) {
    // the legacy size includes the 4 header bytes ('W' + size lo/hi + command)
    override def parseHeader(h: Array[Int]): (Int, Long) = (h(2), math.max(0, (h(0) | h(1) << 8) - 4).toLong)
    override def responseHeader(status: Int, size: Long): Array[Byte] = Array(((size >> 8) & 0xFF).toByte, (size & 0xFF).toByte) // big endian, no status
  }
  private[cbm] object StandardProtocol extends Protocol('R',"standard",3) {
    override def parseHeader(h: Array[Int]): (Int, Long) = (h(0), (h(1) | h(2) << 8).toLong)
    override def responseHeader(status: Int, size: Long): Array[Byte] = Array(status.toByte, (size & 0xFF).toByte, ((size >> 8) & 0xFF).toByte)
  }
  private[cbm] object ExtendedProtocol extends Protocol('E',"extended",5) {
    override def parseHeader(h: Array[Int]): (Int, Long) = (h(0), h(1).toLong | h(2).toLong << 8 | h(3).toLong << 16 | h(4).toLong << 24)
    override def responseHeader(status: Int, size: Long): Array[Byte] = Array(status.toByte, (size & 0xFF).toByte, ((size >> 8) & 0xFF).toByte, ((size >> 16) & 0xFF).toByte, ((size >> 24) & 0xFF).toByte)
  }

  private def protocolFor(id:Int): Option[Protocol] = {
    if (firmware == FIRMWARE_1) { if (id == LegacyProtocol.id) Some(LegacyProtocol) else None }
    else id match {
      case LegacyProtocol.id => Some(LegacyProtocol)
      case StandardProtocol.id => Some(StandardProtocol)
      case ExtendedProtocol.id => Some(ExtendedProtocol)
      case _ => None
    }
  }

  // ======================== Commands ========================================
  private final val CMD_GET_VERSION_STRING = 0x00
  private final val CMD_HTTP_GET = 0x01
  private final val CMD_CONNECT_WITH_SSID_STRING = 0x02
  private final val CMD_GET_IP = 0x06
  private final val CMD_SET_SERVER = 0x08
  private final val CMD_SCAN_WIFI_NETWORKS = 0x0C
  private final val CMD_CONNECT_WITH_SSID_INDEX = 0x0D
  private final val CMD_HTTP_GET_ENCODED = 0x0F
  private final val CMD_GET_SSID = 0x10
  private final val CMD_GET_RSSI = 0x11
  private final val CMD_GET_SERVER = 0x12
  private final val CMD_GET_MAC = 0x14
  private final val CMD_GET_LOCAL_TIME = 0x15
  private final val CMD_SET_TIMEZONE = 0x16
  private final val CMD_GET_TIMEZONE = 0x17
  private final val CMD_TCP_OPEN = 0x21
  private final val CMD_TCP_READ = 0x22
  private final val CMD_TCP_WRITE = 0x23
  private final val CMD_GET_VERSION_NUMBERS = 0x26
  private final val CMD_UPDATE_FIRMWARE = 0x27
  private final val CMD_HTTP_POST_URL = 0x28
  private final val CMD_REBOOT = 0x29
  private final val CMD_GET_STATUS_MESSAGE = 0x2A
  private final val CMD_HTTP_POST_DATA = 0x2B
  private final val CMD_IS_CONNECTED = 0x2C
  private final val CMD_SET_TRANSFER_TIMEOUT = 0x2D
  private final val CMD_TCP_CLOSE = 0x2E
  private final val CMD_IS_CONFIGURED = 0x2F
  private final val CMD_TCP_AVAILABLE = 0x30
  private final val CMD_IS_HARDWARE = 0x31
  private final val CMD_SET_REMOTE_TIMEOUT = 0x32
  // 4.x only, not documented: remote control of the C64 from the web interface (reverse engineered from start.prg).
  // $50 is polled by the C64 while it waits for input; the answer is empty when there is nothing to do, otherwise
  // <type> <addr lo> <addr hi> <len lo> <len hi> <data>, type: 1 = poke, 2 = peek, 3 = type keys, 4 = jsr.
  // The answer to a peek is sent by the C64 with $51: <addr lo> <addr hi> <data>, without waiting for a response.
  private final val CMD_REMOTE_POLL = 0x50
  private final val CMD_REMOTE_PEEK_DATA = 0x51
  // 4.x only, not documented: image commands (names from the 4.0 firmware, format reverse engineered from d64writer.prg).
  // $70 image load: payload = URL; the whole file is downloaded into the WiC64, answer = size (32 bit LE) + CRC-32 (32 bit LE)
  // $71 image read: payload = offset (32 bit LE) + length (16 bit LE); answer = data + s1 + s2,
  //                 where s1 = sum of the bytes mod 256 and s2 = sum of the running s1 values mod 256
  // $72 image info: used by the C64 to check that the image commands exist; answer = URL of the current image
  //                 (copied by d64writer.prg into its URL buffer), empty when there is none
  // $73 d64 directory: payload = URL of a web folder (one entry per line, or an HTML index with href= links);
  //                 answer = count (16 bit LE) + entries "<type> <name> $00", type 'D' = d64, 'P' = prg, '/' = folder
  // $74 d64 directory entry: payload = index (16 bit LE); answer = URL of the entry,
  //                 $FFFE = URL of the folder, $FFFF = URL of the parent folder (the folder itself at the root)
  private final val CMD_IMAGE_LOAD = 0x70
  private final val CMD_IMAGE_READ = 0x71
  private final val CMD_IMAGE_INFO = 0x72
  private final val CMD_DIRECTORY = 0x73
  private final val CMD_DIRECTORY_ENTRY = 0x74
  private final val FIRMWARE_4_ONLY_COMMANDS = Set(CMD_REMOTE_POLL,CMD_REMOTE_PEEK_DATA,CMD_IMAGE_LOAD,CMD_IMAGE_READ,CMD_IMAGE_INFO,
                                                   CMD_DIRECTORY,CMD_DIRECTORY_ENTRY)
  private final val CMD_FORCE_TIMEOUT = 0xFC
  private final val CMD_FORCE_ERROR = 0xFD
  private final val CMD_ECHO = 0xFE

  private final val DEPRECATED_COMMANDS = Set(0x03,0x04,0x05,0x07,0x09,0x0A,0x0B,0x0E,0x13,0x18,0x19,0x1A,0x1E,0x1F,0x20,0x24,0x25,0x63)
  // commands deprecated by 2.x that are available again on 4.x: they are served by the 1.x implementation.
  // $25 (streaming) is not included: on 4.x it uses a 4 byte length that is not documented.
  private final val REVIVED_COMMANDS_4 = DEPRECATED_COMMANDS - 0x25
  // 4.x: $63 is the factory reset only with the legacy protocol; with the standard/extended protocols it is
  // "game list" (the firmware names it "game list (original: factory reset)"), not emulated
  private final val CMD_FACTORY_RESET_OR_GAME_LIST = 0x63
  // commands that fail with CONNECTION_ERROR when the WiFi has no IP address (Http and Tcp commands of the firmware)
  private final val REQUIRES_CONNECTION = Set(CMD_HTTP_GET,CMD_HTTP_GET_ENCODED,CMD_HTTP_POST_URL,CMD_HTTP_POST_DATA,
                                               CMD_TCP_OPEN,CMD_TCP_AVAILABLE,CMD_TCP_READ,CMD_TCP_WRITE,CMD_TCP_CLOSE,CMD_IMAGE_LOAD,CMD_DIRECTORY)

  private final val CMD_DESCR_1 = Map(
    0x0 -> "get FW version",
    0x01 -> "loading http",
    0x02 -> "config wifi",
    0x03 -> "FW update 1",
    0x04 -> "FW update 2",
    0x05 -> "FW update 3",
    0x06 -> "get ip",
    0x07 -> "get stats",
    0x08 -> "set server",
    0x09 -> "REM",
    0x0A -> "get upd",
    0x0B -> "send udp",
    0x0C -> "scanning wlan",
    0x0D -> "config wifi id",
    0x0E -> "change udp port",
    0x0F -> "loading httpchat",
    0x10 -> "get ssid",
    0x11 -> "get rssi",
    0x12 -> "get server",
    0x13 -> "get external ip",
    0x14 -> "get mac",
    0x15 -> "get time and date",
    0x16 -> "set timezone",
    0x17 -> "get timezone",
    0x18 -> "check update",
    0x19 -> "read prefs",
    0x1A -> "save prefs",
    0x1E -> "get tcp",
    0x1F -> "send tcp",
    0x20 -> "set tcp port",
    0x21 -> "connect tcp1",
    0x22 -> "get tcp1",
    0x23 -> "send tcp1",
    0x24 -> "http post",
    0x25 -> "streaming",
    0x63 -> "factory reset"
  )
  private final val CMD_DESCR_2 = Map(
    CMD_GET_VERSION_STRING -> "get version",
    CMD_HTTP_GET -> "http get",
    CMD_CONNECT_WITH_SSID_STRING -> "connect ssid",
    CMD_GET_IP -> "get ip",
    CMD_SET_SERVER -> "set server",
    CMD_SCAN_WIFI_NETWORKS -> "scan wifi",
    CMD_CONNECT_WITH_SSID_INDEX -> "connect ssid idx",
    CMD_HTTP_GET_ENCODED -> "http get encoded",
    CMD_GET_SSID -> "get ssid",
    CMD_GET_RSSI -> "get rssi",
    CMD_GET_SERVER -> "get server",
    CMD_GET_MAC -> "get mac",
    CMD_GET_LOCAL_TIME -> "get local time",
    CMD_SET_TIMEZONE -> "set timezone",
    CMD_GET_TIMEZONE -> "get timezone",
    CMD_TCP_OPEN -> "tcp open",
    CMD_TCP_READ -> "tcp read",
    CMD_TCP_WRITE -> "tcp write",
    CMD_GET_VERSION_NUMBERS -> "get version num",
    CMD_UPDATE_FIRMWARE -> "update firmware",
    CMD_HTTP_POST_URL -> "http post url",
    CMD_REBOOT -> "reboot",
    CMD_GET_STATUS_MESSAGE -> "get status msg",
    CMD_HTTP_POST_DATA -> "http post data",
    CMD_IS_CONNECTED -> "is connected",
    CMD_SET_TRANSFER_TIMEOUT -> "set xfer timeout",
    CMD_TCP_CLOSE -> "tcp close",
    CMD_IS_CONFIGURED -> "is configured",
    CMD_TCP_AVAILABLE -> "tcp available",
    CMD_IS_HARDWARE -> "is hardware",
    CMD_SET_REMOTE_TIMEOUT -> "set remote tmout",
    CMD_REMOTE_POLL -> "remote job",
    CMD_REMOTE_PEEK_DATA -> "remote result",
    CMD_IMAGE_LOAD -> "image load",
    CMD_IMAGE_READ -> "image read",
    CMD_IMAGE_INFO -> "image info",
    CMD_DIRECTORY -> "d64 directory",
    CMD_DIRECTORY_ENTRY -> "d64 directory entry",
    CMD_FORCE_TIMEOUT -> "force timeout",
    CMD_FORCE_ERROR -> "force error",
    CMD_ECHO -> "echo"
  )

  private def describe(cmd:Int,p:Protocol): String = {
    if (firmware == FIRMWARE_1) CMD_DESCR_1.getOrElse(cmd,"???")
    else if (firmware == FIRMWARE_4 && cmd == CMD_FACTORY_RESET_OR_GAME_LIST && !p.isLegacy) "game list"
    else if (firmware == FIRMWARE_4 && REVIVED_COMMANDS_4.contains(cmd)) CMD_DESCR_1.getOrElse(cmd,"???")
    else if (firmware != FIRMWARE_4 && DEPRECATED_COMMANDS.contains(cmd)) "deprecated"
    else if (firmware != FIRMWARE_4 && FIRMWARE_4_ONLY_COMMANDS.contains(cmd)) "undefined"
    else CMD_DESCR_2.getOrElse(cmd,"undefined")
  }

  // ======================== Timings =========================================
  private final val RESPONSE_DELAY = 1000L // cycles between the end of a command and the "response ready" handshake
  private final val CMD_CLOCKS_WAIT = 985L // ~1ms between the end of a request and the execution of the command
  private final val DEFAULT_TRANSFER_TIMEOUT_MS = 1000
  private final val DEFAULT_REMOTE_TIMEOUT_MS = 5000
  private final val MAX_URL_LENGTH = 0x2000
  private final val MAX_STATIC_SIZE = 0xFFFF
  private final val MAX_EXTENDED_SIZE = 16 * 1024 * 1024 // emulator limit for extended (>64K) transfers
  private final val TCP_MAX_READ_CHUNK_SIZE = 8192

  @inline private def msToCycles(ms:Long): Long = (ms * timing.clockHz / 1000.0).toLong

  // ======================== Userport state ==================================
  private final val RECEIVING_MODE = 4
  private final val SENDING_MODE = 0

  private final val RX_PROTOCOL = 0
  private final val RX_HEADER = 1
  private final val RX_PAYLOAD = 2
  private final val RX_BUSY = 3    // request received, command is being executed
  private final val RX_IGNORE = 4  // request refused by firmware: no handshakes, no response

  private var mode = SENDING_MODE
  private var rxState = RX_PROTOCOL
  private var protocol : Protocol = LegacyProtocol
  private val header = Array.ofDim[Int](5)
  private var headerIndex = 0
  private var recCmd = 0
  private var payload : Array[Byte] = Array.emptyByteArray
  private var payloadIndex = 0
  private var lastActivityCycle = 0L

  private var transferTimeoutMs = DEFAULT_TRANSFER_TIMEOUT_MS
  private var remoteTimeoutMs = DEFAULT_REMOTE_TIMEOUT_MS
  private var customTransferTimeoutMs = 0
  private var customRemoteTimeoutMs = 0

  // ======================== Response sources ================================
  private abstract class TxSource {
    def hasNext: Boolean
    def next(): Int
    def rewind(): Boolean // true if the source could be restarted from the beginning
    def close(): Unit = {}
  }
  private class ArraySource(data:Array[Byte]) extends TxSource {
    private var index = 0
    override def hasNext: Boolean = index < data.length
    override def next(): Int = { val b = data(index) & 0xFF ; index += 1 ; b }
    override def rewind(): Boolean = { index = 0 ; true }
  }
  /** Used by 1.x streaming command (0x25): bytes are read from the stream on demand */
  private class StreamSource(in:InputStream, private var remaining:Long) extends TxSource {
    private var lookahead = readNext()
    private def readNext(): Int = {
      if (remaining == 0) -1
      else try {
        val b = in.read()
        if (b >= 0 && remaining > 0) remaining -= 1
        b
      } catch { case _:IOException => -1 }
    }
    override def hasNext: Boolean = lookahead >= 0
    override def next(): Int = { val b = lookahead ; lookahead = readNext() ; if (b < 0) 0 else b }
    override def rewind(): Boolean = false
    override def close(): Unit = try in.close() catch { case _:IOException => }
  }

  private final class Reply(val source:TxSource, val flagDelay:Long, val onDelivered:Option[() => Unit] = None)

  private var tx : Reply = _
  private var txStarted = false // dummy read performed

  // ======================== Network =========================================
  private var networkif : NetworkInterface = _
  private var MAC_ADDRESS = getMacAddress()

  private final val TOKEN_NAME = "sectokenname"
  private val prefMap = new Properties()
  private var server = DEFAULT_SERVER_2
  private var postURL = ""
  private var lastStatusMessage = ""
  private var passphraseLength = 8
  private var gmtOffsetSeconds = defaultGMTOffset()

  private var tcp : TcpConnection = _
  private var tcpUnconfirmed : Array[Byte] = _

  // 4.x image loaded with $70 (kept in RAM instead of the WiC64 flash)
  private final val MAX_IMAGE_SIZE = MAX_EXTENDED_SIZE
  private var image : Array[Byte] = _
  private var imageCRC = 0L
  private var imageURL = ""

  // 4.x folder listing loaded with $73: (type, name shown on the C64, URL encoded name)
  private final case class DirEntry4(kind:Char, name:String, encoded:String)
  private var directory : IndexedSeq[DirEntry4] = _
  private var directoryURL = ""

  private val dateFormatter1 = new SimpleDateFormat("HH:mm:ss dd/MM/yyyy")

  private final val TIMEZONES = Array(
    0, 0, 3600, 7200, 7200, 10800, 12600, 14400, 18000, 19800, 21600, 25200, 28800, 32400, 34200, 36000,
    39600, 43200, -39600, -36000, -32400, -28800, -25200, -25200, -21600, -18000, -18000, -14400, -12600, -10800, -10800, -3600
  )

  // UDP (1.x only)
  private var udpPort = 8080
  private var udp : DatagramSocket = _
  private var udpThread : Thread = _
  @volatile private var udpThreadRunning = false
  private var udpThreadShutdown = new CountDownLatch(1)
  private case class UDPPacket(from:Array[Byte],data:Array[Byte])
  private val udpReceivedQueue = new LinkedBlockingDeque[UDPPacket](10)

  private var listener : WiC64Listener = _
  private var totalCmdIssued = 0

  private var logEnabled = false

  // ======================== Public API ======================================
  override def getProperties: Properties = {
    val properties = super.getProperties
    properties.setProperty("Enabled",_enabled.toString)
    properties.setProperty("Firmware",if (firmware == FIRMWARE_1) "1.x" else if (firmware == FIRMWARE_4) FIRMWARE_4_VERSION_STRING else FIRMWARE_2_VERSION_STRING)
    properties.setProperty("Command counts:",totalCmdIssued.toString)
    properties.setProperty("Local IP",getIPAddress())
    properties.setProperty("MAC",getMacAddress())
    properties.setProperty("Mode",mode.toString)
    properties.setProperty("Protocol",protocol.name)
    properties.setProperty("Read state",rxState.toString)
    properties.setProperty("Response pending",(tx != null).toString)
    properties
  }

  def enabled : Boolean = _enabled
  def enabled_=(on:Boolean): Unit = {
    _enabled = on
    if (!on) closeTcp()
  }

  def getFirmware: Int = firmware
  def setFirmware(fw:Int): Unit = {
    if (fw != FIRMWARE_1 && fw != FIRMWARE_2 && fw != FIRMWARE_4) throw new IllegalArgumentException(s"Invalid WiC64 firmware: $fw")
    if (fw != firmware) {
      firmware = fw
      resetWiC64()
    }
  }

  def setLogEnabled(enabled:Boolean): Unit = logEnabled = enabled

  def getTotalCmdIssued: Int = totalCmdIssued

  def setListener(l:WiC64Listener): Unit = listener = l

  def setNetworkInterface(ni:NetworkInterface): Unit = {
    networkif = ni
    MAC_ADDRESS = getMacAddress()
  }

  def reset(): Unit = {}

  /** Factory reset */
  def resetWiC64(): Unit = {
    closeTcp()
    closeTx(delivered = false)

    totalCmdIssued = 0
    prefMap.clear()
    server = if (firmware == FIRMWARE_1) DEFAULT_SERVER_1 else DEFAULT_SERVER_2
    postURL = ""
    lastStatusMessage = ""
    gmtOffsetSeconds = defaultGMTOffset()
    transferTimeoutMs = DEFAULT_TRANSFER_TIMEOUT_MS
    remoteTimeoutMs = DEFAULT_REMOTE_TIMEOUT_MS
    customTransferTimeoutMs = 0
    customRemoteTimeoutMs = 0
    rxState = RX_PROTOCOL
    txStarted = false
    image = null
    imageCRC = 0
    imageURL = ""
    directory = null
    directoryURL = ""

    udpPort = 8080
    stopUDP()

    if (listener != null) listener.onCMD("factory reset")
    log("Resetting ...")
  }

  def setMode(mode:Int): Unit = {
    if (mode != this.mode) {
      this.mode = mode
      if (mode == RECEIVING_MODE) {
        // the C64 starts a new request: a pending response is dropped
        closeTx(delivered = false)
        if (rxState != RX_BUSY) rxState = RX_PROTOCOL
      }
      else {
        // a new dummy read is expected: the response restarts from the beginning (streams continue from the current position)
        txStarted = false
        if (tx != null) tx.source.rewind()
      }
      if (listener != null) listener.turnGreenLed(mode == RECEIVING_MODE)
    }
  }

  /** C64 writes on PB (PC2 handshake) */
  def write(byte:Int): Unit = {
    if (mode != RECEIVING_MODE) return

    val now = timing.currentCycles
    if ((rxState == RX_HEADER || rxState == RX_PAYLOAD || rxState == RX_IGNORE) && now - lastActivityCycle > msToCycles(transferTimeoutMs)) {
      log(s"Transfer timeout while receiving request (state=$rxState): aborting")
      rxState = RX_PROTOCOL
    }
    lastActivityCycle = now

    rxState match {
      case RX_PROTOCOL =>
        protocolFor(byte & 0xFF) match {
          case Some(p) =>
            protocol = p
            headerIndex = 0
            rxState = RX_HEADER
            flag()
          case None =>
            log(s"Unsupported protocol id ${(byte & 0xFF).toHexString}: ignored")
        }
      case RX_HEADER =>
        header(headerIndex) = byte & 0xFF
        headerIndex += 1
        flag()
        if (headerIndex == protocol.requestHeaderSize) onRequestHeaderReceived()
      case RX_PAYLOAD =>
        payload(payloadIndex) = byte.toByte
        payloadIndex += 1
        flag()
        if (payloadIndex == payload.length) onRequestReceived()
      case _ => // RX_BUSY, RX_IGNORE
    }
  }

  /** C64 reads from PB (PC2 handshake) */
  def read(): Int = {
    if (mode != SENDING_MODE) return 0
    val reply = tx
    if (reply == null) return 0

    val now = timing.currentCycles
    if (firmware != FIRMWARE_1 && txStarted && now - lastActivityCycle > msToCycles(transferTimeoutMs)) {
      log("Transfer timeout while sending response: aborting")
      closeTx(delivered = false)
      return 0
    }
    lastActivityCycle = now

    if (!txStarted) { // dummy read: the C64 is ready to receive
      txStarted = true
      flag()
      return 0
    }
    val source = reply.source
    if (!source.hasNext) {
      closeTx(delivered = true)
      return 0
    }
    val b = source.next()
    if (source.hasNext) flag() else closeTx(delivered = true)
    b
  }

  // ======================== Request handling ================================
  @inline private def flag(): Unit = if (flag2Action != null) flag2Action()

  private def onRequestHeaderReceived(): Unit = {
    val (cmd,size) = protocol.parseHeader(header)
    recCmd = cmd

    // custom timeouts are valid only for the request that follows the command that set them
    if (customTransferTimeoutMs > 0) { transferTimeoutMs = customTransferTimeoutMs ; customTransferTimeoutMs = 0 } else transferTimeoutMs = DEFAULT_TRANSFER_TIMEOUT_MS
    if (customRemoteTimeoutMs > 0) { remoteTimeoutMs = customRemoteTimeoutMs ; customRemoteTimeoutMs = 0 } else remoteTimeoutMs = DEFAULT_REMOTE_TIMEOUT_MS

    if (firmware != FIRMWARE_1 && !supportsProtocol(protocol,cmd)) {
      log(s"Command ${cmd.toHexString} not supported by ${protocol.name} protocol: request ignored")
      rxState = RX_IGNORE
      return
    }
    if (size >= 0x10000 && !(protocol == ExtendedProtocol && cmd == CMD_HTTP_POST_DATA)) {
      log(s"Command ${cmd.toHexString} does not support payloads >= 64K: request ignored")
      rxState = RX_IGNORE
      return
    }
    if (size > MAX_EXTENDED_SIZE) {
      log(s"Payload too large ($size bytes): request ignored")
      rxState = RX_IGNORE
      return
    }
    payload = Array.ofDim[Byte](size.toInt)
    payloadIndex = 0
    if (size == 0) onRequestReceived() else rxState = RX_PAYLOAD
  }

  private def supportsProtocol(p:Protocol,cmd:Int): Boolean = p match {
    case ExtendedProtocol => cmd == CMD_HTTP_GET || cmd == CMD_HTTP_GET_ENCODED || cmd == CMD_HTTP_POST_URL || cmd == CMD_HTTP_POST_DATA ||
                             (firmware == FIRMWARE_4 && (cmd == CMD_IMAGE_LOAD || cmd == CMD_IMAGE_READ || cmd == CMD_IMAGE_INFO || cmd == CMD_DIRECTORY || cmd == CMD_DIRECTORY_ENTRY))
    case StandardProtocol => true
    case LegacyProtocol => cmd != CMD_IS_CONFIGURED
  }

  private def onRequestReceived(): Unit = {
    rxState = RX_BUSY
    val p = protocol
    val cmd = recCmd
    val data = payload
    timing.schedule(CMD_CLOCKS_WAIT) { executeCmd(p,cmd,data) }
  }

  private def executeCmd(p:Protocol,cmd:Int,data:Array[Byte]): Unit = {
    totalCmdIssued += 1
    closeTx(delivered = false)
    log(s"CMD=[${cmd.toHexString} ${describe(cmd,p)}] protocol=${p.name}: ${if (data.length == 0) "EMPTY" else ""}")
    if (data.length > 0) dump(data)

    val reply = try {
      if (firmware == FIRMWARE_1) executeCmd1(cmd,data) else executeCmd2(p,cmd,data)
    }
    catch {
      case t:Throwable =>
        log(s"Unexpected error while executing command ${cmd.toHexString}: $t")
        if (firmware == FIRMWARE_1) Some(text1("!0"))
        else Some(new Context(p).error(INTERNAL_ERROR,"Internal error","!0").reply())
    }
    rxState = RX_PROTOCOL
    reply.foreach(deliver)

    if (listener != null) listener.onCMD(describe(cmd,p))
  }

  private def deliver(reply:Reply): Unit = {
    tx = reply
    txStarted = false
    lastActivityCycle = timing.currentCycles
    if (reply.flagDelay == 0) flag()
    else timing.schedule(reply.flagDelay) { if (tx eq reply) flag() }
  }

  private def closeTx(delivered:Boolean): Unit = {
    val reply = tx
    if (reply != null) {
      tx = null
      reply.source.close()
      if (delivered) reply.onDelivered.foreach(_())
    }
  }

  // ======================== Firmware 2.x ====================================
  /** Mimics the firmware Command: status code, legacy messages and response data */
  private class Context(val protocol:Protocol) {
    var status: Int = SUCCESS
    var data: Array[Byte] = Array.emptyByteArray
    var sizeToReport: Long = -1
    var delay: Long = RESPONSE_DELAY
    var onDelivered: Option[() => Unit] = None
    def legacy: Boolean = protocol.isLegacy

    private def setStatus(code:Int,message:String,legacyMessage:String): this.type = {
      if (legacy) data = legacyMessage.getBytes(ISO_8859_1) // without trailing zero
      else {
        status = code
        lastStatusMessage = message
      }
      this
    }
    def success(message:String,legacyMessage:String = null): this.type = setStatus(SUCCESS,message,if (legacyMessage == null) message else legacyMessage)
    def error(code:Int,message:String,legacyMessage:String = null): this.type = setStatus(code,message,if (legacyMessage == null) message else legacyMessage)
    /** string with trailing zero */
    def copyString(s:String): this.type = { data = (s + "\u0000").getBytes(ISO_8859_1) ; this }
    def set(d:Array[Byte]): this.type = { data = d ; this }

    def reply(): Reply = {
      val size = data.length.toLong
      val reported = if (sizeToReport >= 0) sizeToReport else size
      val headerBytes = protocol.responseHeader(status,reported)
      val all = Array.ofDim[Byte](headerBytes.length + data.length)
      System.arraycopy(headerBytes,0,all,0,headerBytes.length)
      System.arraycopy(data,0,all,headerBytes.length,data.length)
      new Reply(new ArraySource(all),delay,onDelivered)
    }
  }

  private def executeCmd2(p:Protocol,cmd:Int,data:Array[Byte]): Option[Reply] = {
    val ctx = new Context(p)
    if (firmware == FIRMWARE_4 && REVIVED_COMMANDS_4.contains(cmd) && (cmd != CMD_FACTORY_RESET_OR_GAME_LIST || ctx.legacy)) return executeRevivedCmd4(ctx,cmd,data)
    if (DEPRECATED_COMMANDS.contains(cmd) && firmware != FIRMWARE_4) {
      val reason = deprecationReason(cmd)
      log(reason)
      return Some(ctx.copyString(reason).reply())
    }
    // like the firmware, HTTP and TCP commands require a connection with an IP address
    if (REQUIRES_CONNECTION.contains(cmd) && (firmware == FIRMWARE_4 || !FIRMWARE_4_ONLY_COMMANDS.contains(cmd)) && !networkReady) {
      log("Network not available: no IP address assigned")
      return Some(ctx.error(CONNECTION_ERROR,"No IP address assigned","!0").reply())
    }
    cmd match {
      case CMD_GET_VERSION_STRING =>
        if (firmware == FIRMWARE_4) {
          if (ctx.legacy) ctx.set(FIRMWARE_4_LEGACY_VERSION.getBytes(ISO_8859_1)) // no trailing zero
          else ctx.copyString(FIRMWARE_4_VERSION_STRING)
        }
        else ctx.copyString(FIRMWARE_2_VERSION_STRING)
      case CMD_GET_VERSION_NUMBERS =>
        if (firmware == FIRMWARE_4) {
          // on 4.x the legacy protocol uses $26 to set the upload server
          if (ctx.legacy) log(s"UPLOAD SERVER = ${cstr(data)}")
          else ctx.set(FIRMWARE_4_VERSION.map(_.toByte))
        }
        else ctx.set(FIRMWARE_2_VERSION.map(_.toByte))
      case CMD_SCAN_WIFI_NETWORKS =>
        val sep = if (ctx.legacy) "\u0001" else "\u0000"
        val scan = s"0$sep$SSID$sep$RSSI$sep"
        val bytes = scan.getBytes(ISO_8859_1)
        ctx.set(if (ctx.legacy) bytes else bytes :+ 0xFF.toByte)
      case CMD_CONNECT_WITH_SSID_STRING | CMD_CONNECT_WITH_SSID_INDEX =>
        val fields = new String(data,ISO_8859_1).split("\u0001",-1)
        log(s"CONFIG WIFI: ssid/index=${fields.headOption.getOrElse("")}")
        if (fields.length > 1) passphraseLength = math.min(63,fields(1).takeWhile(_ != 0).length)
        ctx.success("wifi config changed")
        ctx.delay = msToCycles(3000) // the firmware waits 3 seconds before answering
      case CMD_IS_CONFIGURED =>
        ctx.set(Array(passphraseLength.toByte))
      case CMD_IS_CONNECTED =>
        // the emulated WiFi is always configured: it is connected when the host has an IPv4 address
        if (!networkReady) ctx.error(CONNECTION_ERROR,"No IP address assigned")
      case CMD_GET_MAC =>
        ctx.copyString(MAC_ADDRESS.toUpperCase)
      case CMD_GET_SSID =>
        ctx.copyString(SSID)
      case CMD_GET_RSSI =>
        ctx.copyString(RSSI)
      case CMD_GET_IP =>
        ctx.copyString(ipAddressProvider())
      case CMD_HTTP_GET | CMD_HTTP_GET_ENCODED =>
        var url = cstr(data)
        if (cmd == CMD_HTTP_GET_ENCODED && url.contains("<$")) url = encodeURL(data)
        httpRequest2(ctx,"GET",expandURL(sanitizeURL(url)),None)
      case CMD_HTTP_POST_URL =>
        postURL = expandURL(sanitizeURL(new String(data,ISO_8859_1)))
        log(s"POST URL = $postURL")
      case CMD_HTTP_POST_DATA =>
        httpRequest2(ctx,"POST",postURL,Some(data))
      case CMD_TCP_OPEN =>
        if (data.length == 0) ctx.error(CLIENT_ERROR,"No URL specified","!0")
        else {
          val fields = cstr(data).split(":",-1)
          val host = fields(0)
          val port = if (fields.length > 1) parseIntOrZero(fields(1)) else 0
          if (openTcp(host,port)) ctx.success("Success","0")
          else ctx.error(NETWORK_ERROR,"Could not open connection","!E")
        }
      case CMD_TCP_CLOSE =>
        closeTcp()
        ctx.success("Success","0")
      case CMD_TCP_AVAILABLE =>
        if (tcpConnected) {
          val available = math.min(0xFFFF,tcpAvailable)
          ctx.set(Array((available & 0xFF).toByte,((available >> 8) & 0xFF).toByte))
        }
        else ctx.error(NETWORK_ERROR,"TCP connection closed","!E")
      case CMD_TCP_READ =>
        if (tcpConnected) {
          if (tcpUnconfirmed != null) {
            log(s"Sending the ${tcpUnconfirmed.length} bytes of the last read again")
            ctx.set(tcpUnconfirmed)
          }
          else if (tcp.available > 0) {
            val read = tcp.read(TCP_MAX_READ_CHUNK_SIZE)
            tcpUnconfirmed = read
            ctx.set(read)
          }
          // the data is kept until the C64 has received it
          ctx.onDelivered = Some(() => tcpUnconfirmed = null)
        }
        else ctx.error(NETWORK_ERROR,"TCP connection closed","!E")
      case CMD_TCP_WRITE =>
        val written = if (tcp != null) tcp.write(data) else 0
        if (tcpConnected) {
          if (written == data.length) ctx.success("Success","0")
          else ctx.error(NETWORK_ERROR,"Failed to write TCP data","!E")
        }
        else ctx.error(NETWORK_ERROR,"TCP connection closed","!E")
      case CMD_GET_SERVER =>
        ctx.copyString(server)
      case CMD_SET_SERVER =>
        server = new String(data,ISO_8859_1).takeWhile(_ != 0)
        log(s"SERVER = $server")
      case CMD_GET_TIMEZONE =>
        ctx.copyString(gmtOffsetSeconds.toString)
      case CMD_SET_TIMEZONE =>
        if (data.length < 2) ctx.error(CLIENT_ERROR,"Timezone not specified")
        else {
          // little endian "ascii coded" decimal: low digit, high digit
          val index = (data(1) & 0xFF) * 10 + (data(0) & 0xFF)
          if (index < TIMEZONES.length) {
            gmtOffsetSeconds = TIMEZONES(index)
            log(s"TIME ZONE index $index => GMT offset $gmtOffsetSeconds seconds")
          }
          else ctx.error(CLIENT_ERROR,s"Invalid timezone index $index")
        }
      case CMD_GET_LOCAL_TIME =>
        val df = new SimpleDateFormat("HH:mm:ss dd-MM-yyyy")
        df.setTimeZone(new java.util.SimpleTimeZone(gmtOffsetSeconds * 1000,"WiC64"))
        ctx.copyString(df.format(new java.util.Date))
      case CMD_UPDATE_FIRMWARE =>
        log(s"Firmware update requested: ${cstr(data)} (ignored)")
        ctx.success("OK")
      case CMD_REBOOT =>
        reboot()
        return None
      case CMD_GET_STATUS_MESSAGE =>
        var message = lastStatusMessage
        if (data.length > 0 && data(0) != 0) message = message.toLowerCase
        ctx.copyString(ascii2petscii(message))
      case CMD_SET_TRANSFER_TIMEOUT | CMD_SET_REMOTE_TIMEOUT =>
        if (data.length < 1) ctx.error(CLIENT_ERROR,"Timeout value not specified")
        else {
          val seconds = data(0) & 0xFF
          if (seconds == 0) ctx.error(CLIENT_ERROR,"Timeout must be >= 1 second")
          else if (cmd == CMD_SET_TRANSFER_TIMEOUT) customTransferTimeoutMs = seconds * 1000
          else customRemoteTimeoutMs = seconds * 1000
        }
      case CMD_IS_HARDWARE =>
        // like VICE, the emulated device answers as real hardware
      case CMD_ECHO =>
        ctx.set(data)
      case CMD_FORCE_TIMEOUT =>
        val seconds = if (data.length > 0) data(0) & 0xFF else 1
        ctx.delay = msToCycles(seconds * 1000L)
      case CMD_FORCE_ERROR =>
        ctx.error(INTERNAL_ERROR,"Test error")
      case CMD_REMOTE_POLL if firmware == FIRMWARE_4 =>
        // remote control is not emulated: empty answer = nothing to do
      case CMD_REMOTE_PEEK_DATA if firmware == FIRMWARE_4 =>
        log(s"Remote peek data[${data.length}] (ignored)")
        return None // the C64 does not read an answer
      case CMD_IMAGE_LOAD if firmware == FIRMWARE_4 =>
        imageLoad(ctx,expandURL(sanitizeURL(cstr(data))))
      case CMD_IMAGE_READ if firmware == FIRMWARE_4 =>
        imageRead(ctx,data)
      case CMD_IMAGE_INFO if firmware == FIRMWARE_4 =>
        // always successful: the C64 uses it to check that the image commands exist
        if (image != null) ctx.set(imageURL.getBytes(ISO_8859_1))
      case CMD_DIRECTORY if firmware == FIRMWARE_4 =>
        loadDirectory(ctx,expandURL(sanitizeURL(cstr(data))))
      case CMD_DIRECTORY_ENTRY if firmware == FIRMWARE_4 =>
        directoryEntry(ctx,data)
      case _ =>
        ctx.error(CLIENT_ERROR,f"Undefined command id 0x$cmd%02x")
    }
    Some(ctx.reply())
  }

  /**
   * 4.x: the commands deprecated by 2.x are available again with the legacy behaviour. They are served by the
   * 1.x implementation: its reply (2 bytes big endian size + data) is unwrapped and sent with the protocol in use.
   */
  private def executeRevivedCmd4(ctx:Context,cmd:Int,data:Array[Byte]): Option[Reply] = {
    executeCmd1(cmd,data) match {
      case None =>
        if (ctx.legacy || cmd == 0x63) None else Some(ctx.reply())
      case Some(r) =>
        val all = Iterator.continually(r.source).takeWhile(_.hasNext).map(_.next().toByte).toArray
        r.source.close()
        val payload = if (all.length >= 2) all.drop(2) else all
        ctx.set(payload)
        if (all.length >= 2) {
          val reported = ((all(0) & 0xFF) << 8) | (all(1) & 0xFF)
          if (reported != payload.length) ctx.sizeToReport = reported
        }
        ctx.delay = r.flagDelay
        Some(ctx.reply())
    }
  }

  // ======================== Folders (4.x) ===================================
  /** URL of the folder used as base for the entries: "http://h/a/" stays, "http://h/a/d64dir.php" -> "http://h/a/", "http://h/a" -> "http://h/a/" */
  private def folderBase(url:String): String = {
    val noQuery = url.takeWhile(c => c != '?' && c != '#')
    if (noQuery.endsWith("/")) noQuery
    else {
      val slash = noQuery.lastIndexOf('/')
      val last = noQuery.substring(slash + 1)
      if (last.contains('.') && slash > noQuery.indexOf("//") + 1) noQuery.substring(0,slash + 1) else noQuery + "/"
    }
  }

  /** decodes %xx (UTF-8) keeping '+' as it is, like rawurlencode */
  private def decodeName(s:String): String =
    try URLDecoder.decode(s.replace("+","%2B"),"UTF-8") catch { case _:IllegalArgumentException => s }

  private def toDirEntry(raw:String): Option[DirEntry4] = {
    val e = raw.trim
    if (e.isEmpty || e.startsWith("?") || e.startsWith("#") || e.startsWith("/") || e.startsWith(".") || e.contains("://")) None
    else {
      val isDir = e.endsWith("/")
      val encoded = if (isDir) e.dropRight(1) else e
      if (encoded.isEmpty || encoded.contains('/')) None
      else {
        val name = decodeName(encoded)
        val lower = name.toLowerCase
        if (isDir) Some(DirEntry4('/',name,encoded + "/"))
        else if (lower.endsWith(".d64")) Some(DirEntry4('D',name,encoded))
        else if (lower.endsWith(".prg")) Some(DirEntry4('P',name,encoded))
        else None
      }
    }
  }

  private final val HREF = """(?i)href\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]+))""".r

  private def parseDirectory(body:String): IndexedSeq[DirEntry4] = {
    val raws =
      if (body.toLowerCase.contains("href=")) HREF.findAllMatchIn(body).map(m => Option(m.group(1)).orElse(Option(m.group(2))).getOrElse(m.group(3))).toIndexedSeq
      else body.split("[\r\n]+").toIndexedSeq
    raws.flatMap(toDirEntry).distinctBy(_.encoded)
  }

  private def loadDirectory(ctx:Context,url:String): Unit = {
    directory = null
    directoryURL = ""
    if (url.isEmpty) {
      ctx.error(CLIENT_ERROR,"No URL specified","!0")
      return
    }
    val base = folderBase(url)
    // a folder given without the trailing slash is requested with it ("http://h/a" -> "http://h/a/")
    val target = if (base == url + "/") base else url
    log(s"Directory load: $target (base $base)")
    http("GET",target,s"WiC64/$FIRMWARE_4_VERSION_STRING (ESP32)",remoteTimeoutMs,None,allowLarge = false) match {
      case Left(HttpError(code,message)) =>
        log(s"Directory load error: $message")
        ctx.error(code,message,"!0")
      case Right(response) =>
        val entries = parseDirectory(new String(response.body,ISO_8859_1))
        val out = new ByteArrayOutputStream
        out.write(entries.length & 0xFF)
        out.write((entries.length >> 8) & 0xFF)
        for (e <- entries) {
          out.write(e.kind.toInt)
          out.write(e.name.getBytes(ISO_8859_1))
          out.write(0)
        }
        if (out.size > MAX_STATIC_SIZE && ctx.protocol != ExtendedProtocol) {
          ctx.error(CLIENT_ERROR,"Response too large, use extended protocol","!0")
          return
        }
        directory = entries
        directoryURL = base
        log(s"Directory loaded: ${entries.length} entries")
        ctx.set(out.toByteArray)
    }
  }

  private def parentFolder(base:String): String = {
    val schemeEnd = base.indexOf("//")
    val pathStart = if (schemeEnd >= 0) base.indexOf('/',schemeEnd + 2) else -1
    if (pathStart < 0 || pathStart == base.length - 1) base // root of the host
    else {
      val trimmed = base.dropRight(1)
      trimmed.substring(0,trimmed.lastIndexOf('/') + 1)
    }
  }

  private def directoryEntry(ctx:Context,data:Array[Byte]): Unit = {
    if (data.length < 2) {
      ctx.error(CLIENT_ERROR,"Index expected","!0")
      return
    }
    if (directory == null) {
      ctx.error(CLIENT_ERROR,"No directory loaded","!0")
      return
    }
    val index = (data(0) & 0xFF) | (data(1) & 0xFF) << 8
    val url = index match {
      case 0xFFFE => directoryURL
      case 0xFFFF => parentFolder(directoryURL)
      case i if i < directory.length => directoryURL + directory(i).encoded
      case _ =>
        ctx.error(CLIENT_ERROR,"No such entry","!0")
        return
    }
    ctx.set(url.getBytes(ISO_8859_1))
  }

  // ======================== Images (4.x) ====================================
  /** size (32 bit LE) + CRC-32 (32 bit LE) of the current image */
  private def imageInfo: Array[Byte] = {
    val size = image.length.toLong
    Array.tabulate[Byte](8)(i => if (i < 4) ((size >> (i * 8)) & 0xFF).toByte else ((imageCRC >> ((i - 4) * 8)) & 0xFF).toByte)
  }

  private def imageLoad(ctx:Context,url:String): Unit = {
    // like the real firmware the previous image is lost: a failed download never leaves a partial image
    image = null
    imageCRC = 0
    imageURL = ""
    if (url.isEmpty) {
      ctx.error(CLIENT_ERROR,"No URL specified","!0")
      return
    }
    log(s"Image load: $url")
    downloadImage(url) match {
      case Left(HttpError(code,message)) =>
        log(s"Image load error: $message")
        ctx.error(code,message,"!0")
      case Right(content) =>
        val crc = new java.util.zip.CRC32
        crc.update(content)
        image = content
        imageCRC = crc.getValue
        imageURL = url
        log(f"Image loaded: ${content.length} bytes, CRC-32 $imageCRC%08x")
        ctx.set(imageInfo)
    }
  }

  private def downloadImage(url:String): Either[HttpError,Array[Byte]] = {
    openConnection("GET",url,s"WiC64/$FIRMWARE_4_VERSION_STRING (ESP32)",remoteTimeoutMs,None).flatMap { connection =>
      try {
        val code = connection.getResponseCode
        val contentLength = connection.getContentLengthLong
        if (code >= 400) Left(HttpError(SERVER_ERROR,httpStatusToString(code)))
        else if (contentLength > MAX_IMAGE_SIZE) Left(HttpError(CLIENT_ERROR,"Image too large"))
        else {
          val in = connection.getInputStream
          val content = try in.readNBytes(MAX_IMAGE_SIZE + 1) finally in.close()
          if (content.length > MAX_IMAGE_SIZE) Left(HttpError(CLIENT_ERROR,"Image too large"))
          else if (contentLength >= 0 && content.length < contentLength) Left(HttpError(NETWORK_ERROR,s"Download incomplete (${content.length} of $contentLength bytes)"))
          else if (content.isEmpty) Left(HttpError(CLIENT_ERROR,"Empty file"))
          else Right(content)
        }
      }
      catch {
        case e:IOException =>
          log(s"Read error: $e")
          Left(HttpError(NETWORK_ERROR,"Failed to read HTTP response"))
      }
      finally connection.disconnect()
    }
  }

  private def imageRead(ctx:Context,data:Array[Byte]): Unit = {
    if (data.length < 6) {
      ctx.error(CLIENT_ERROR,"Offset and length expected","!0")
      return
    }
    if (image == null) {
      ctx.error(CLIENT_ERROR,"No image loaded","!0")
      return
    }
    val offset = (0 until 4).map(i => (data(i) & 0xFFL) << (i * 8)).sum
    val length = (data(4) & 0xFF) | (data(5) & 0xFF) << 8
    if (offset + length > image.length) {
      ctx.error(CLIENT_ERROR,"Range outside the image","!0")
      return
    }
    if (length + 2 > 0xFFFF && ctx.protocol != ExtendedProtocol) {
      ctx.error(CLIENT_ERROR,"Response too large, use extended protocol","!0")
      return
    }
    val out = Array.ofDim[Byte](length + 2)
    System.arraycopy(image,offset.toInt,out,0,length)
    var s1 = 0
    var s2 = 0
    for (i <- 0 until length) {
      s1 = (s1 + (out(i) & 0xFF)) & 0xFF
      s2 = (s2 + s1) & 0xFF
    }
    out(length) = s1.toByte
    out(length + 1) = s2.toByte
    ctx.set(out)
  }

  private def reboot(): Unit = {
    log("Rebooting ...")
    closeTcp()
    postURL = ""
    customTransferTimeoutMs = 0
    customRemoteTimeoutMs = 0
    flag() // handshake before reboot
    timing.schedule(msToCycles(2000)) { flag() } // handshake after reboot
  }

  private def deprecationReason(cmd:Int): String = {
    val prefix = f"Command $$$cmd%02x has been deprecated since firmware version 2.0.0:\r\n"
    val reason = cmd match {
      case 0x03 | 0x04 | 0x05 | 0x18 => "Firmware updates are now handled by the new update command $27."
      case 0x07 => "Firmware is now versioned semantically, use command $00 to get a version string or command $26 to get the version as individual bytes."
      case 0x09 => "We see no reason to log to the esp console from the c64."
      case 0x0A | 0x0B | 0x0E | 0x1E | 0x1F => "The UPD commands have always been marked as \"work in progress\" and have never been used by any programs."
      case 0x13 => "The command for getting the external IP has never worked correctly."
      case 0x19 | 0x1A => "The commands for getting or setting ESP preferences from the c64 have been removed because they are inherently unsafe."
      case 0x20 => "This command has never had any effect in the legacy firmware."
      case 0x24 => "The previous implementation of HTTP POST was broken. Please use the new commands $28 and $2b instead."
      case 0x25 => "Support for payloads larger than 64kb has been added with the extended command protocol."
      case 0x63 => "The factory reset command has been deprecated."
      case _ => "Deprecated for unknown reasons"
    }
    prefix + reason
  }

  private def httpRequest2(ctx:Context,method:String,url:String,body:Option[Array[Byte]]): Unit = {
    if (url.isEmpty) {
      ctx.error(CLIENT_ERROR,"URL not specified","!0")
      return
    }
    if (url.length > MAX_URL_LENGTH) {
      ctx.error(CLIENT_ERROR,"URL too long (max 2000 bytes)","!0")
      return
    }
    val userAgent = if (ctx.legacy) "ESP32HTTPClient" else s"WiC64/$FIRMWARE_2_VERSION_STRING (ESP32)"
    val postBody = body.map { d =>
      val head = "--WiC64-Binary-Data\nContent-Disposition: form-data; name=\"data\"\r\n\r\n".getBytes(ISO_8859_1)
      val foot = "\r\n--WiC64-Binary-Data--\r\n".getBytes(ISO_8859_1)
      ("multipart/form-data;boundary=\"WiC64-Binary-Data\"",head ++ d ++ foot)
    }
    val allowLarge = ctx.protocol == ExtendedProtocol
    http(method,url,userAgent,remoteTimeoutMs,postBody,allowLarge) match {
      case Left(HttpError(code,message)) =>
        log(s"HTTP error: $message")
        ctx.error(code,message,"!0")
      case Right(response) =>
        log(s"HTTP ${response.code} response[${response.body.length}]:")
        dump(response.body)
        ctx.set(response.body)
        if (ctx.legacy) {
          // legacy only: lie about the size of program files (load address is not counted)
          if (url.endsWith(".prg") && response.body.length > 2) ctx.sizeToReport = response.body.length - 2
          // legacy only: 201 from wic64.net servers carries the "prefanswer" in its 4th field
          if (response.code == 201 && (url.startsWith("http://x.wic64.net") || url.startsWith("http://t.wic64.net"))) {
            val fields = new String(response.body,ISO_8859_1).split("\u0001",-1)
            ctx.set((if (fields.length > 3) fields(3) else "").getBytes(ISO_8859_1))
            ctx.sizeToReport = -1
          }
        }
    }
  }

  // ======================== Firmware 1.x ====================================
  private def text1(s:String): Reply = data1(s.getBytes(ISO_8859_1),0)
  private def data1(d:Array[Byte],delay:Long = RESPONSE_DELAY,adjustForPRG:Int = 0): Reply = {
    val header = LegacyProtocol.responseHeader(0,d.length - adjustForPRG)
    new Reply(new ArraySource(header ++ d),delay)
  }

  private def executeCmd1(cmd:Int,data:Array[Byte]): Option[Reply] = {
    val buffer = new String(data,ISO_8859_1)
    cmd match {
      case 0 => // GET FIRMWARE VERSION
        Some(text1(FIRMWARE_1_VERSION))
      case 1 => // LOAD HTTP / HTTPS
        Some(httpGet1(expandURL(buffer)))
      case 2 => // CONFIG WIFI
        log(s"CONFIG WIFI: $buffer")
        Some(text1("Wlan config not changed"))
      case 3|4|5 => // FIRMWARE UPDATE STANDARD/DEVELOPER/ESP32 DEVELOPER
        Some(text1("OK"))
      case 6 => // GET IP ADDRESS OF WIC64
        Some(text1(getIPAddress()))
      case 7 => // GET FIRMWARE VERSION STATUS
        Some(text1(s"${ucesoft.cbm.Version.BUILD_DATE} ${ucesoft.cbm.Version.VERSION}"))
      case 8 => // SET DEFAULT SERVER
        server = buffer
        prefMap.setProperty("server",server)
        log(s"SERVER = $server")
        None
      case 9 => // REM COMMAND FOR DEVELOPER CONSOLE
        log(s"WiC64 Serial: $buffer")
        None
      case 0xA => // GET UDP PACKAGE
        Some(receiveUDP())
      case 0xB => // SEND UDP PACKAGE
        if (data.length > 4) {
          val ip = data.take(4)
          val udpData = data.drop(4)
          log(s"UDP SEND to ${ip.map(_ & 0xFF).mkString(".")} data:")
          dump(udpData)
          sendUDP(ip,udpPort,udpData)
        }
        None
      case 0xC => // WLAN SCAN SSID
        Some(text1(s"0\u0001$SSID\u0001255\u0001"))
      case 0xD => // CONFIG WLAN SCAN SSID
        log(s"CONFIG WIFI (SCAN): $buffer")
        Some(text1("Wlan config not changed"))
      case 0xE => // CHANGE UDP PORT
        if (data.length == 2) {
          udpPort = (data(0) & 0xFF) | (data(1) & 0xFF) << 8
          try {
            checkUDP()
            log(s"UDP PORT set to $udpPort")
          }
          catch {
            case e:Exception =>
              log(s"Error while creating UDP: $e")
              udp = null
          }
        }
        None
      case 0xF => // HTTP STRING CONVERSION FOR HTTP CHAT
        Some(httpGet1(expandURL(encodeURL(data))))
      case 0x10 => // GET ACTUAL CONNECTED SSID
        Some(text1(SSID))
      case 0x11 => // GET ACTUAL WIFI SIGNAL RSSI
        Some(text1("255"))
      case 0x12 => // GET DEFAULT SERVER
        Some(text1(server))
      case 0x13 => // GET EXTERNAL IP OF WIC64 INTERNET CONNECTION
        Some(httpGet1("http://sk.sx-64.de/wic64/ip.php"))
      case 0x14 => // GET MAC ADDRESS OF WIC64
        Some(text1(MAC_ADDRESS))
      case 0x15 => // GET TIME AND DATE FROM NTP SERVER
        Some(text1(dateFormatter1.format(new java.util.Date)))
      case 0x16 => // SET TIMEZONE OF NTP SERVER
        log(s"TIME ZONE: ${data.map(_ & 0xFF).mkString(",")}")
        Some(text1("Time zone set"))
      case 0x17 => // GET TIMEZONE OF NTP SERVER
        Some(data1(Array(2,0)))
      case 0x18 => // CHECK IF DEVELOPER/STANDARD FIRMWARE UPDATE IS AVAILABLE
        Some(data1(Array('0'.toByte)))
      case 0x19 => // READ PREFS STRING FROM EEPROM
        val value = prefMap.getProperty(buffer,"")
        log(s"READING PREF $buffer = '$value'")
        Some(text1(value))
      case 0x1A => // SAVE PREFS STRING TO EEPROM
        buffer.split("\u0001",-1) match {
          case Array(_,name,value,retVal,_*) =>
            log(s"WRITING PREF $name = '$value'")
            prefMap.setProperty(name,value)
            Some(text1(retVal))
          case _ =>
            log(s"WRITING PREF ERROR: $buffer")
            Some(text1("!E"))
        }
      case 0x21 => // CONNECT TO SERVER:PORT VIA TCP
        val (h,p) = buffer.takeWhile(_ != 0).split(":",-1) match {
          case Array(h,p,_*) => (h,parseIntOrZero(p))
          case Array(h) => (h,23)
        }
        Some(text1(if (openTcp(h,p)) "0" else "!E"))
      case 0x22 => // GET DATA FROM TCP CONNECTION
        if (tcp != null) Some(data1(tcp.read(MAX_STATIC_SIZE)))
        else {
          log("TCP read: connection not opened")
          Some(data1(Array.emptyByteArray))
        }
      case 0x23 => // SEND DATA TO TCP CONNECTION
        val ok = tcp != null && tcp.write(data) == data.length
        if (!ok) log("TCP write error")
        Some(text1(if (ok) "0" else "!E"))
      case 0x24 => // HTTP POST
        val sep = data.indices.find(i => i < data.length - 1 && data(i) == 1 && data(i + 1) == 0)
        sep match {
          case None =>
            Some(text1("!0"))
          case Some(i) =>
            val url = new String(data,0,i,ISO_8859_1)
            val postContent = data.drop(i + 1)
            val (fn,target) = url.indexOf('?') match {
              case -1 => (None,url)
              case mark => (Some(url.substring(mark + 1)),url.substring(0,mark))
            }
            Some(httpPost1(target,fn,postContent))
        }
      case 0x25 => // STREAMING
        Some(httpStream1(expandURL(buffer)))
      case 99 =>
        resetWiC64()
        None
      case _ =>
        log(s"Command ${cmd.toHexString} not implemented")
        None
    }
  }

  private def legacyHttpResponse1(url:String,response:HttpResponse): Reply = {
    var content = response.body
    if (response.code == 201) {
      // search var name and value
      new String(content,ISO_8859_1).split("\u0001",-1) match {
        case Array(_,name,value,rtCode,_*) =>
          prefMap.setProperty(name,value)
          log(s"PREF $name = $value")
          content = rtCode.getBytes(ISO_8859_1)
        case _ =>
          content = "0".getBytes(ISO_8859_1)
      }
    }
    val adjust = if (url.endsWith(".prg") && content.length > 2) 2 else 0
    if (adjust > 0) log("Adjusting PRG size ...")
    data1(content,RESPONSE_DELAY,adjust)
  }

  private def httpGet1(url:String): Reply = {
    http("GET",url,"ESP32HTTPClient",DEFAULT_REMOTE_TIMEOUT_MS,None,allowLarge = false) match {
      case Right(r) if r.code == 200 || r.code == 201 =>
        log(s"HTTP GET response[${r.body.length}]:")
        dump(r.body)
        legacyHttpResponse1(url,r)
      case Right(r) =>
        log(s"Returning error code for http result code: ${r.code}")
        text1("!0")
      case Left(e) =>
        log(s"Http get error: ${e.message}")
        text1("!0")
    }
  }

  private def httpPost1(target:String,fileName:Option[String],postContent:Array[Byte]): Reply = {
    val body = fileName match {
      case Some(fn) =>
        val head = s"----jamaica\r\nContent-Disposition: form-data; name=\"imageFile\"; filename=\"$fn\"\r\nContent-Type: application/octet-stream\r\n\r\n".getBytes(ISO_8859_1)
        val foot = "\r\n----jamaica\r\n".getBytes(ISO_8859_1)
        ("multipart/form-data; boundary=--jamaica",head ++ postContent ++ foot)
      case None =>
        ("application/x-www-form-urlencoded",postContent)
    }
    http("POST",target,"ESP32HTTPClient",DEFAULT_REMOTE_TIMEOUT_MS,Some(body),allowLarge = false) match {
      case Right(r) if r.code == 200 || r.code == 201 =>
        log(s"HTTP POST response[${r.body.length}]:")
        dump(r.body)
        legacyHttpResponse1(target,r)
      case Right(r) =>
        log(s"Returning error code for http result code: ${r.code}")
        text1("!0")
      case Left(e) =>
        log(s"Http post error: ${e.message}")
        text1("!0")
    }
  }

  private def httpStream1(url:String): Reply = {
    openHttpStream(url,"ESP32HTTPClient",DEFAULT_REMOTE_TIMEOUT_MS) match {
      case Right((in,length)) =>
        log(s"HTTP Streaming Content length: $length")
        // no size header: the stream ends when the content length is reached or the connection is closed
        new Reply(new StreamSource(new BufferedInputStream(in),length),RESPONSE_DELAY)
      case Left(e) =>
        log(s"Http streaming error: ${e.message}")
        text1("!0")
    }
  }

  // ======================== HTTP ============================================
  private case class HttpError(code:Int,message:String)
  private case class HttpResponse(code:Int,body:Array[Byte])

  private def handleSecurityHeaders(connection:HttpURLConnection): Unit = {
    val key = connection.getHeaderField("WiC64-Security-Token-Key")
    if (key != null) {
      prefMap.setProperty(TOKEN_NAME,key)
      log(s"TOKEN KEY = $key")
    }
    val value = connection.getHeaderField("WiC64-Security-Token")
    if (value != null) {
      val tokenKey = prefMap.getProperty(TOKEN_NAME,"")
      if (tokenKey.nonEmpty) {
        prefMap.setProperty(tokenKey,value)
        log(s"TOKEN = $value")
      }
    }
  }

  private def securityToken: String = {
    val key = prefMap.getProperty(TOKEN_NAME,"")
    if (key.isEmpty) "" else prefMap.getProperty(key,"")
  }

  /**
   * Opens the connection following redirects (up to 10), even between http and https.
   * The deprecated URL constructors are used on purpose: the C64 software may send URLs that are not RFC 3986 compliant.
   */
  @scala.annotation.nowarn("cat=deprecation")
  private def openConnection(method:String,target:String,userAgent:String,timeoutMs:Int,body:Option[(String,Array[Byte])]): Either[HttpError,HttpURLConnection] = {
    var url = target
    var currentMethod = method
    var redirects = 0
    while (redirects <= 10) {
      val u = try new URI(url).toURL catch {
        case _:Exception =>
          try new URL(url) catch { case _:MalformedURLException => return Left(HttpError(CLIENT_ERROR,"Malformed URL")) }
      }
      if (u.getProtocol != "http" && u.getProtocol != "https") return Left(HttpError(CLIENT_ERROR,"Malformed URL"))
      log(s"Opening connection[$currentMethod]: $url")
      val connection = try {
        val c = u.openConnection().asInstanceOf[HttpURLConnection]
        c.setInstanceFollowRedirects(false)
        c.setConnectTimeout(timeoutMs)
        c.setReadTimeout(timeoutMs)
        c.setRequestMethod(currentMethod)
        c.setRequestProperty("User-Agent",userAgent)
        if (currentMethod == "POST") body.foreach { case (contentType,content) =>
          c.setRequestProperty("Content-Type",contentType)
          c.setDoOutput(true)
          c.setFixedLengthStreamingMode(content.length)
          val out = c.getOutputStream
          out.write(content)
          out.close()
        }
        c.getResponseCode
        c
      }
      catch {
        case e:IOException =>
          log(s"Connection error: $e")
          return Left(HttpError(NETWORK_ERROR,"Failed to open connection"))
      }
      handleSecurityHeaders(connection)
      val code = connection.getResponseCode
      log(s"HTTP code=$code")
      code match {
        case 301 | 302 | 303 | 307 | 308 =>
          val location = connection.getHeaderField("Location")
          connection.disconnect()
          if (location == null) return Left(HttpError(NETWORK_ERROR,"Failed to follow redirect"))
          url = new URL(u,location).toString
          if (code == 303) currentMethod = "GET"
          log(s"Redirect: $url")
          redirects += 1
        case _ =>
          return Right(connection)
      }
    }
    Left(HttpError(NETWORK_ERROR,"Failed to follow redirect"))
  }

  private def http(method:String,url:String,userAgent:String,timeoutMs:Int,body:Option[(String,Array[Byte])],allowLarge:Boolean): Either[HttpError,HttpResponse] = {
    openConnection(method,url,userAgent,timeoutMs,body).flatMap { connection =>
      try {
        val code = connection.getResponseCode
        if (code >= 400) Left(HttpError(SERVER_ERROR,httpStatusToString(code)))
        else {
          val contentLength = connection.getContentLengthLong
          // responses >= 64K are supported only by the extended protocol and when the content length is known
          val limit = if (allowLarge && contentLength >= 0x10000) math.min(contentLength,MAX_EXTENDED_SIZE.toLong).toInt else MAX_STATIC_SIZE
          val in = connection.getInputStream
          val content = try in.readNBytes(limit) finally in.close()
          if (contentLength > limit) log(s"HTTP response truncated to $limit bytes (content length is $contentLength)")
          Right(HttpResponse(code,content))
        }
      }
      catch {
        case e:IOException =>
          log(s"Read error: $e")
          Left(HttpError(NETWORK_ERROR,"Failed to read HTTP response"))
      }
      finally connection.disconnect()
    }
  }

  private def openHttpStream(url:String,userAgent:String,timeoutMs:Int): Either[HttpError,(InputStream,Long)] = {
    openConnection("GET",url,userAgent,timeoutMs,None).flatMap { connection =>
      try {
        val code = connection.getResponseCode
        if (code != 200 && code != 201) {
          connection.disconnect()
          Left(HttpError(SERVER_ERROR,httpStatusToString(code)))
        }
        else Right((connection.getInputStream,connection.getContentLengthLong))
      }
      catch {
        case e:IOException =>
          connection.disconnect()
          Left(HttpError(NETWORK_ERROR,s"Failed to read HTTP response: $e"))
      }
    }
  }

  private def httpStatusToString(code:Int): String = {
    val descr = code match {
      case 400 => "Bad Request"
      case 401 => "Unauthorized"
      case 402 => "Payment Required"
      case 403 => "Forbidden"
      case 404 => "Not Found"
      case 405 => "Method Not Allowed"
      case 406 => "Not Acceptable"
      case 407 => "Proxy Authentication Required"
      case 408 => "Request Timeout"
      case 409 => "Conflict"
      case 410 => "Gone"
      case 411 => "Length Required"
      case 412 => "Precondition Failed"
      case 413 => "Content Too Large"
      case 414 => "URI Too Long"
      case 415 => "Unsupported Media Type"
      case 416 => "Range Not Satisfiable"
      case 417 => "Expectation Failed"
      case 418 => "I'm a teapot"
      case 421 => "Misdirected Request"
      case 422 => "Unprocessable Content"
      case 423 => "Locked"
      case 424 => "Failed Dependency"
      case 425 => "Too Early"
      case 426 => "Upgrade Required"
      case 428 => "Precondition Required"
      case 429 => "Too Many Requests"
      case 431 => "Request Header Fields Too Large"
      case 451 => "Unavailable For Legal Reasons"
      case 500 => "Internal Server Error"
      case 501 => "Not Implemented"
      case 502 => "Bad Gateway"
      case 503 => "Service Unavailable"
      case 504 => "Gateway Timeout"
      case 505 => "HTTP Version Not Supported"
      case 506 => "Variant Also Negotiates"
      case 507 => "Insufficient Storage"
      case 508 => "Loop Detected"
      case 510 => "Not Extended"
      case 511 => "Network Authentication Required"
      case _ => null
    }
    if (descr == null) s"Invalid HTTP status $code" else s"$code $descr"
  }

  // ======================== URL handling ====================================
  /** bytes up to the first zero */
  private def cstr(data:Array[Byte]): String = {
    val end = data.indexOf(0.toByte)
    new String(data,0,if (end == -1) data.length else end,ISO_8859_1)
  }

  private def sanitizeURL(url:String): String = url.takeWhile(_ != 0).trim

  /**
   * Encodes the bytes following the "<$" marker using two lowercase hex digits per byte.
   * The marker is followed by a 16-bit little endian length and by the bytes to encode.
   */
  private[cbm] def encodeURL(data:Array[Byte]): String = {
    val sb = new StringBuilder
    var i = 0
    while (i < data.length) {
      if (data(i) == '<' && i + 3 < data.length && data(i + 1) == '$') {
        val len = (data(i + 2) & 0xFF) | (data(i + 3) & 0xFF) << 8
        var j = 0
        while (j < len && i + 4 + j < data.length) {
          sb.append(f"${data(i + 4 + j) & 0xFF}%02x")
          j += 1
        }
        i += 4 + len
      }
      else {
        if (data(i) != 0) sb += (data(i) & 0xFF).toChar
        i += 1
      }
    }
    sb.toString()
  }

  private def expandURL(urlString:String): String = {
    var url = urlString.takeWhile(_ != 0)
    if (url.nonEmpty) {
      if (url.contains("%ser")) url = url.replace("%ser",server)
      if (url.charAt(0) == '!') url = server + url.substring(1)
      if (url.contains("%mac")) {
        val mac = if (firmware == FIRMWARE_1) MAC_ADDRESS else MAC_ADDRESS.toUpperCase
        url = url.replace("%mac",mac.replace(":","") + securityToken)
      }
    }

    val wic64URLSrc = System.getProperty("wic64.url.src")
    val wic64URLDst = System.getProperty("wic64.url.dst")
    if (wic64URLSrc != null && wic64URLDst != null && url.startsWith(wic64URLSrc)) {
      val prevURL = url
      url = wic64URLDst + url.substring(wic64URLSrc.length)
      log(s"Applying URL translation: wic64.url.src=$wic64URLSrc, wic64.url.dst=$wic64URLDst, URL=$prevURL translated URL=$url")
    }
    url
  }

  private def ascii2petscii(s:String): String = s.map { c =>
    if (c >= 0x5B && c <= 0x7E) (c ^ 0x20).toChar
    else if (c >= 'A' && c <= 'Z') (c | 0x80).toChar
    else c
  }

  private def parseIntOrZero(s:String): Int = try s.trim.takeWhile(_.isDigit).toInt catch { case _:NumberFormatException => 0 }

  private def defaultGMTOffset(): Int = TimeZone.getDefault.getOffset(System.currentTimeMillis()) / 1000

  // ======================== TCP =============================================
  /**
   * Raw TCP connection (no telnet negotiation). Incoming data is buffered by a reader thread so
   * that the emulator thread is never blocked.
   */
  private class TcpConnection(host:String,port:Int,timeoutMs:Int) {
    private final val MAX_BUFFER = 1024 * 1024
    private val socket = new Socket()
    socket.connect(new InetSocketAddress(host,port),timeoutMs)
    socket.setTcpNoDelay(true)
    private val in = socket.getInputStream
    private val out = socket.getOutputStream
    private val lock = new Object
    private var buffer = Array.ofDim[Byte](8192)
    private var size = 0
    @volatile private var eof = false

    private val reader = new Thread(() => {
      val tmp = Array.ofDim[Byte](4096)
      try {
        while (!eof) {
          lock.synchronized { while (size >= MAX_BUFFER && !eof) lock.wait(100) }
          val n = in.read(tmp)
          if (n < 0) eof = true
          else lock.synchronized {
            if (size + n > buffer.length) buffer = java.util.Arrays.copyOf(buffer,math.max(buffer.length * 2,size + n))
            System.arraycopy(tmp,0,buffer,size,n)
            size += n
          }
        }
      }
      catch {
        case _:IOException | _:InterruptedException => eof = true
      }
    },s"WiC64TCP-$host:$port")
    reader.setDaemon(true)
    reader.start()

    def available: Int = lock.synchronized(size)
    def connected: Boolean = !socket.isClosed && (available > 0 || !eof)
    def read(max:Int): Array[Byte] = lock.synchronized {
      val n = math.min(max,size)
      val result = java.util.Arrays.copyOf(buffer,n)
      System.arraycopy(buffer,n,buffer,0,size - n)
      size -= n
      lock.notifyAll()
      result
    }
    def write(data:Array[Byte]): Int = {
      try {
        out.write(data)
        out.flush()
        data.length
      }
      catch {
        case e:IOException =>
          log(s"TCP write error: $e")
          eof = true
          0
      }
    }
    def close(): Unit = {
      eof = true
      try socket.close() catch { case _:IOException => }
    }
  }

  private def openTcp(host:String,port:Int): Boolean = {
    closeTcp()
    if (host.isEmpty || port <= 0 || port > 0xFFFF) {
      log(s"TCP: invalid host/port '$host:$port'")
      return false
    }
    try {
      tcp = new TcpConnection(host,port,5000)
      log(s"TCP: opened connection to $host:$port")
      true
    }
    catch {
      case e:Exception =>
        log(s"TCP: failed to open connection to $host:$port: $e")
        tcp = null
        false
    }
  }

  private def closeTcp(): Unit = {
    if (tcp != null) {
      tcp.close()
      tcp = null
    }
    tcpUnconfirmed = null
  }

  private def tcpConnected: Boolean = tcpUnconfirmed != null || (tcp != null && tcp.connected)
  private def tcpAvailable: Int = (if (tcpUnconfirmed != null) tcpUnconfirmed.length else 0) + (if (tcp != null) tcp.available else 0)

  // ======================== Misc ============================================
  @inline private def log(s:String): Unit = {
    if (logEnabled && listener != null) listener.log(s)
  }

  private def dump(toDump:Array[Byte]): Unit = {
    if (!logEnabled || listener == null) return
    val max = math.min(toDump.length,1024)
    log("-" * (16 * 4 + 5))
    var offset = 0
    while (offset < max) {
      val row = toDump.slice(offset,math.min(offset + 16,max)).map(_ & 0xFF)
      val hex = row.map(b => f"$b%02x").mkString(" ")
      val ascii = row.map(b => if (b >= 32 && b < 127) b.toChar else '.').mkString
      log(f"$offset%04x ${hex.padTo(48,' ')}$ascii")
      offset += 16
    }
    if (toDump.length > max) log(s"... (${toDump.length - max} more bytes)")
    log("-" * (16 * 4 + 5))
  }

  /**
   * MAC address of the emulated WiC64, as "aa:bb:cc:dd:ee:ff". A real WiC64 always has one and the wic64.net servers
   * rely on it: the "%mac" placeholder is the 12 hex digits of the MAC followed by the 12 characters of the security
   * token and the server splits the two parts by position. A missing MAC ("N/A") breaks that split and the server
   * no longer recognizes the logged user. So this never fails: the MAC of the selected interface is used if it has
   * one, otherwise the MAC of the interface of the default route, of any other interface that is up, of any
   * interface at all and, as last resort, a stable address generated from the user and host names.
   */
  private def getMacAddress(): String = {
    import scala.jdk.CollectionConverters._
    def validMac(a:Array[Byte]): Boolean = a != null && a.length == 6 && a.exists(_ != 0)
    def macOf(ni:NetworkInterface): Option[Array[Byte]] = try Option(ni.getHardwareAddress).filter(validMac) catch { case _:SocketException => None }
    def safe(f: => Boolean): Boolean = try f catch { case _:SocketException => false }
    val interfaces = try NetworkInterface.getNetworkInterfaces.asScala.toList.filterNot(ni => safe(ni.isLoopback)) catch { case _:SocketException => Nil }

    def ofDefaultRoute = defaultIPv4Address().flatMap { ip =>
      interfaces.find(ni => ni.getInetAddresses.asScala.exists(_.getHostAddress == ip)).flatMap(macOf)
    }
    def ofAnyUp = interfaces.filter(ni => safe(ni.isUp)).iterator.flatMap(macOf(_)).nextOption()
    def ofAny = interfaces.iterator.flatMap(macOf(_)).nextOption()
    def generated: Array[Byte] = {
      val host = try InetAddress.getLocalHost.getHostName catch { case _:Exception => "localhost" }
      val h = java.security.MessageDigest.getInstance("SHA-256").digest(s"${System.getProperty("user.name")}@$host".getBytes("UTF-8"))
      // locally administered, unicast
      Array(((h(0) & 0xFE) | 0x02).toByte,h(1),h(2),h(3),h(4),h(5))
    }

    val addr = Option(networkif).flatMap(macOf).orElse(ofDefaultRoute).orElse(ofAnyUp).orElse(ofAny).getOrElse(generated)
    addr.map(a => f"${a & 0xFF}%02x").mkString(":")
  }

  /** source of the IP address used to decide whether the emulated WiFi is connected (replaceable by tests) */
  private[cbm] var ipAddressProvider: () => String = () => getIPAddress()
  private def networkReady: Boolean = ipAddressProvider() != "0.0.0.0"

  def getIPAddress(): String = {
    import scala.jdk.CollectionConverters._
    // the WiC64 reports an IPv4 address: if the selected interface has none (e.g. it is down) the default route address is used
    val fromInterface = try {
      Option(networkif).flatMap(_.getInetAddresses.asScala.collectFirst { case a:Inet4Address => a.getHostAddress })
    } catch { case _:Exception => None }
    fromInterface.orElse(defaultIPv4Address()).getOrElse("0.0.0.0")
  }

  /** IPv4 address of the interface used for the default route, or of the first interface that is up */
  private def defaultIPv4Address(): Option[String] = {
    import scala.jdk.CollectionConverters._
    val fromRoute = try {
      val socket = new DatagramSocket()
      try {
        socket.connect(InetAddress.getByName("192.0.2.1"),9) // TEST-NET-1: no packet is sent, only the route is resolved
        socket.getLocalAddress match {
          case a:Inet4Address if !a.isAnyLocalAddress => Some(a.getHostAddress)
          case _ => None
        }
      } finally socket.close()
    } catch { case _:Exception => None }
    fromRoute.orElse {
      try {
        NetworkInterface.getNetworkInterfaces.asScala.filter(ni => ni.isUp && !ni.isLoopback).flatMap(_.getInetAddresses.asScala).collectFirst { case a:Inet4Address => a.getHostAddress }
      } catch { case _:Exception => None }
    }
  }

  // ======================== UDP (1.x) =======================================
  private def checkUDP(): DatagramSocket = {
    if (udp == null || udp.getLocalPort != udpPort) {
      stopUDP()
      udp = new DatagramSocket(udpPort)
      udpThreadShutdown = new CountDownLatch(1)
      udpThreadRunning = true
      udpThread = new Thread(this,"WiC64UDP")
      udpThread.setDaemon(true)
      udpThread.start()
    }
    udp
  }

  private def stopUDP(): Unit = {
    if (udpThread != null) {
      udpThreadRunning = false
      if (udp != null) udp.close()
      udpThreadShutdown.await()
    }
    else if (udp != null) udp.close()
    udp = null
  }

  private def sendUDP(ip: Array[Byte], port: Int, data:Array[Byte]): Unit = {
    try {
      val packet = new DatagramPacket(data,data.length,InetAddress.getByAddress(ip),port)
      checkUDP()
      udp.send(packet)
    }
    catch {
      case e:Exception =>
        log(s"UDP: can't send packet to ${ip.map(_ & 0xFF).mkString(".")}:$udpPort : $e")
    }
  }

  private def receiveUDP(): Reply = {
    val head = udpReceivedQueue.poll()
    if (head != null) {
      log(s"UDP received from ${head.from.map(_ & 0xFF).mkString(".")}:")
      dump(head.data)
      data1(head.from.take(4) ++ head.data)
    }
    else data1(Array.emptyByteArray)
  }

  override def run(): Unit = {
    log("UDP Thread started")
    val buffer = Array.ofDim[Byte](1024)
    val packet = new DatagramPacket(buffer,0,buffer.length)
    while (udpThreadRunning) {
      try {
        udp.receive(packet)
        val data = java.util.Arrays.copyOf(packet.getData,packet.getLength)
        if (!udpReceivedQueue.offer(UDPPacket(packet.getAddress.getAddress, data))) {
          log(s"UDP queue overflow: ${udpReceivedQueue.size()}")
        }
      }
      catch {
        case t:IOException =>
          udpThreadRunning = false
          log(s"UDP receiving stopped: $t")
      }
    }
    udpThread = null
    udpThreadShutdown.countDown()
    log("UDP Thread stopped")
  }

  override def init(): Unit = {}

  override protected def saveState(out: ObjectOutputStream): Unit = {}

  override protected def loadState(in: ObjectInputStream): Unit = {}

  override protected def allowsStateRestoring: Boolean = true
}
