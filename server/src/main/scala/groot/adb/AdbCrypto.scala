package groot.adb

import cats.effect.IO
import groot.core.kv.KvService
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.charset.StandardCharsets.US_ASCII
import java.security.{KeyFactory, KeyPairGenerator, MessageDigest, Signature}
import java.security.interfaces.{RSAPrivateCrtKey, RSAPublicKey}
import java.security.spec.{PKCS8EncodedKeySpec, RSAPublicKeySpec}
import java.util.Base64
import scala.util.control.NonFatal

final case class AdbKeyMaterial(
    privateKey: RSAPrivateCrtKey,
    publicKey: RSAPublicKey,
    androidPublicKeyLine: String,
    fingerprintSha256: String
):
  /** Sign a 20-byte ADB AUTH_TOKEN using RSA PKCS#1 v1.5 with SHA-1 DigestInfo prefix. */
  def signToken(token: Array[Byte]): Array[Byte] =
    val sig = Signature.getInstance("NONEwithRSA")
    sig.initSign(privateKey)
    sig.update(AdbCrypto.Sha1DigestInfoPrefix)
    sig.update(token)
    sig.sign()

  /** Null-terminated Android RSAPublicKey payload for ADB AUTH_RSAPUBLICKEY (arg0 = 3). */
  def publicKeyPayload: Array[Byte] =
    val raw = androidPublicKeyLine.trim.getBytes(US_ASCII)
    val out = new Array[Byte](raw.length + 1)
    System.arraycopy(raw, 0, out, 0, raw.length)
    out(raw.length) = 0.toByte
    out

object AdbCrypto:
  val KeyEntry = "adb:key"

  // ASN.1 DER DigestInfo header for SHA-1 (15 bytes): 30 21 30 09 06 05 2b 0e 03 02 1a 05 00 04 14
  val Sha1DigestInfoPrefix: Array[Byte] = Array(
    0x30, 0x21, 0x30, 0x09, 0x06, 0x05, 0x2b, 0x0e,
    0x03, 0x02, 0x1a, 0x05, 0x00, 0x04, 0x14
  ).map(_.toByte)

  private val ModulusBits = 2048
  private val ModulusBytes = ModulusBits / 8 // 256
  private val ModulusWords = ModulusBits / 32 // 64
  private val AndroidPubKeyStructBytes = 4 + 4 + ModulusBytes + ModulusBytes + 4 // 524

  def loadOrCreate(kv: KvService): IO[AdbKeyMaterial] =
    kv.get(KeyEntry).flatMap {
      case Some(pem) => IO(loadFromPem(pem))
      case None =>
        for
          (pem, material) <- IO.blocking(generateKeyPair())
          _ <- kv.set(KeyEntry, pem)
        yield material
    }

  def loadFromPem(pem: String): AdbKeyMaterial =
    try
      val priv = decodePkcs8Pem(pem)
      val kf = KeyFactory.getInstance("RSA")
      val pub = kf.generatePublic(new RSAPublicKeySpec(priv.getModulus, priv.getPublicExponent)).asInstanceOf[RSAPublicKey]
      AdbKeyMaterial(
        privateKey = priv,
        publicKey = pub,
        androidPublicKeyLine = encodeAndroidPublicKeyLine(pub, "groot@localhost"),
        fingerprintSha256 = sha256Hex(pub.getEncoded)
      )
    catch
      case e: AdbFailure => throw e
      case NonFatal(e) =>
        throw AdbFailure("invalid_adb_key", s"Failed to load ADB RSA private key: ${e.getMessage}")

  def generateKeyPair(): (String, AdbKeyMaterial) =
    val kpg = KeyPairGenerator.getInstance("RSA")
    kpg.initialize(ModulusBits)
    val kp = kpg.generateKeyPair()
    val priv = kp.getPrivate.asInstanceOf[RSAPrivateCrtKey]
    val pub = kp.getPublic.asInstanceOf[RSAPublicKey]
    val pem = encodePkcs8Pem(priv.getEncoded)
    val material = AdbKeyMaterial(
      privateKey = priv,
      publicKey = pub,
      androidPublicKeyLine = encodeAndroidPublicKeyLine(pub, "groot@localhost"),
      fingerprintSha256 = sha256Hex(pub.getEncoded)
    )
    (pem, material)

  def decodePkcs8Pem(pem: String): RSAPrivateCrtKey =
    val body = pem
      .linesIterator
      .map(_.trim)
      .filter(line => line.nonEmpty && !line.startsWith("-----"))
      .mkString
    if body.isEmpty then throw AdbFailure("invalid_adb_key", "PEM private key body is empty")
    val der = Base64.getDecoder.decode(body)
    val kf = KeyFactory.getInstance("RSA")
    kf.generatePrivate(new PKCS8EncodedKeySpec(der)) match
      case crt: RSAPrivateCrtKey => crt
      case other =>
        throw AdbFailure("invalid_adb_key", s"Unsupported RSA key representation: ${other.getClass.getSimpleName}")

  def encodePkcs8Pem(der: Array[Byte]): String =
    val b64 = Base64.getMimeEncoder(64, "\n".getBytes(US_ASCII)).encodeToString(der)
    s"-----BEGIN PRIVATE KEY-----\n$b64\n-----END PRIVATE KEY-----\n"

  /** Encode an RSA-2048 public key into AOSP `libcrypto_utils` 524-byte `RSAPublicKey` binary struct + Base64 + comment. */
  def encodeAndroidPublicKeyStruct(pub: RSAPublicKey): Array[Byte] =
    val n = BigInt(1, pub.getModulus.toByteArray)
    if n.bitLength != ModulusBits then
      throw AdbFailure("invalid_adb_key", s"ADB requires a $ModulusBits-bit RSA key, got ${n.bitLength} bits")
    val e = pub.getPublicExponent.intValue()
    val r32 = BigInt(1) << 32
    val n0 = n.mod(r32)
    val n0inv = (r32 - n0.modInverse(r32)).mod(r32).longValue

    val r = BigInt(1) << ModulusBits
    val rr = r.modPow(BigInt(2), n)

    val buf = ByteBuffer.allocate(AndroidPubKeyStructBytes).order(ByteOrder.LITTLE_ENDIAN)
    buf.putInt(ModulusWords)
    buf.putInt(n0inv.toInt)
    buf.put(toLittleEndianUnsigned(n, ModulusBytes))
    buf.put(toLittleEndianUnsigned(rr, ModulusBytes))
    buf.putInt(e)
    buf.array()

  def encodeAndroidPublicKeyLine(pub: RSAPublicKey, comment: String = "groot@localhost"): String =
    val struct = encodeAndroidPublicKeyStruct(pub)
    s"${Base64.getEncoder.encodeToString(struct)} $comment"

  private def toLittleEndianUnsigned(value: BigInt, length: Int): Array[Byte] =
    val beRaw = value.bigInteger.toByteArray
    val beTrimmed =
      if beRaw.length > length && beRaw(0) == 0.toByte then beRaw.drop(1)
      else beRaw
    if beTrimmed.length > length then
      throw AdbFailure("invalid_adb_key", s"Unsigned integer exceeds $length bytes (${beTrimmed.length})")
    val le = new Array[Byte](length)
    var i = 0
    while i < beTrimmed.length do
      le(i) = beTrimmed(beTrimmed.length - 1 - i)
      i += 1
    le

  private def sha256Hex(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"${b & 0xff}%02x").mkString
