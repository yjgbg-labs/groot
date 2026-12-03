package groot.okx

import framework.model.JsonModel
import framework.validation.*
import io.circe.{Codec, Json}
import java.net.URI
import java.util.Locale

object OkxContracts:
  def isWsUrl(s: String): Boolean =
    Contracts.nonBlank(s) && {
      try
        val u = URI.create(s.trim)
        val sc = Option(u.getScheme).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
        (sc == "ws" || sc == "wss") && Option(u.getHost).exists(_.nonEmpty)
      catch case _: Throwable => false
    }

  def isTradePolicy(s: String): Boolean =
    s != null && Set("live", "simulated-only", "readonly").contains(s.trim.toLowerCase(Locale.ROOT))

final case class OkxConfig(
    @httpUrl apiBase: String =
      sys.env.get("OKX_API_BASE").map(_.trim).filter(_.nonEmpty).getOrElse("https://www.okx.com"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsPublicUrl: String =
      sys.env.get("OKX_WS_PUBLIC_URL").map(_.trim).filter(_.nonEmpty).getOrElse("wss://ws.okx.com:8443/ws/v5/public"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsPrivateUrl: String =
      sys.env.get("OKX_WS_PRIVATE_URL").map(_.trim).filter(_.nonEmpty).getOrElse("wss://ws.okx.com:8443/ws/v5/private"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsBusinessUrl: String =
      sys.env.get("OKX_WS_BUSINESS_URL").map(_.trim).filter(_.nonEmpty).getOrElse("wss://ws.okx.com:8443/ws/v5/business"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsSimulatedPublicUrl: String =
      sys.env.get("OKX_WS_SIMULATED_PUBLIC_URL").map(_.trim).filter(_.nonEmpty)
        .getOrElse("wss://wspap.okx.com:8443/ws/v5/public?brokerId=9999"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsSimulatedPrivateUrl: String =
      sys.env.get("OKX_WS_SIMULATED_PRIVATE_URL").map(_.trim).filter(_.nonEmpty)
        .getOrElse("wss://wspap.okx.com:8443/ws/v5/private?brokerId=9999"),
    @contract[String](OkxContracts.isWsUrl, "must be an absolute ws(s) URL")
    wsSimulatedBusinessUrl: String =
      sys.env.get("OKX_WS_SIMULATED_BUSINESS_URL").map(_.trim).filter(_.nonEmpty)
        .getOrElse("wss://wspap.okx.com:8443/ws/v5/business?brokerId=9999"),
    @contract[String](
      s => s != null && (s.trim.isEmpty || Contracts.isHttpUrl(s)),
      "must be empty or an absolute http(s) proxy URL"
    )
    proxyUrl: String = sys.env.getOrElse("OKX_PROXY_URL", "").trim,
    @duration timeout: String = "30s",
    @range(1024L, 67108864L) maxJsonBytes: Int = 4 * 1024 * 1024,
    @range(0L, 120000L) maxRateLimitWaitMs: Int = 15000,
    @contract[String](OkxContracts.isTradePolicy, "must be one of: live, simulated-only, readonly")
    tradePolicy: String = sys.env.get("OKX_TRADE_POLICY").map(_.trim).filter(_.nonEmpty).getOrElse("live"),
    allowWithdrawal: Boolean = true
) derives JsonModel, Validator

final case class OkxFailure(code: String, message: String) extends RuntimeException(message)

final case class OkxCredentials(
    apiKey: String,
    secretKey: String,
    passphrase: String,
    simulated: Boolean = false
)

final case class StoredOkxProfile(
    name: String,
    apiKey: String,
    secretKey: String,
    passphrase: String,
    simulated: Boolean = false,
    uid: Option[String] = None,
    mainUid: Option[String] = None,
    acctLv: Option[String] = None,
    acctMode: Option[String] = None,
    posMode: Option[String] = None,
    perm: Option[String] = None,
    label: Option[String] = None,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel:
  def credentials: OkxCredentials = OkxCredentials(apiKey, secretKey, passphrase, simulated)

final case class StoredOkxState(
    profiles: Vector[StoredOkxProfile] = Vector.empty,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class ProfileSummary(
    name: String,
    simulated: Boolean,
    maskedApiKey: String,
    uid: Option[String] = None,
    mainUid: Option[String] = None,
    acctLv: Option[String] = None,
    acctMode: Option[String] = None,
    posMode: Option[String] = None,
    perm: Option[String] = None,
    label: Option[String] = None,
    updatedAt: Option[String] = None
) derives JsonModel

final case class WhoamiResult(
    profile: String,
    simulated: Boolean,
    apiBase: String,
    tradePolicy: String,
    allowWithdrawal: Boolean,
    maskedApiKey: String,
    uid: String,
    mainUid: Option[String] = None,
    acctLv: String,
    acctMode: String,
    posMode: String,
    perm: String,
    kycLv: Option[String] = None,
    ip: Option[String] = None,
    label: Option[String] = None
) derives JsonModel

final case class LogoutResult(
    loggedOut: Boolean,
    removedProfile: String,
    remainingProfiles: Vector[String] = Vector.empty
) derives JsonModel

final case class OkxApiRequest(
    path: String,
    method: String = "GET",
    query: Map[String, String] = Map.empty,
    headers: Map[String, String] = Map.empty,
    body: Option[Json] = None,
    auth: Boolean = true,
    profile: Option[String] = None,
    simulated: Option[Boolean] = None,
    unwrapData: Boolean = true
) derives JsonModel

final case class OkxApiResponse(
    status: Int,
    code: String,
    msg: String,
    data: Json
) derives JsonModel

// --- Market Models ---

final case class Ticker(
    instType: String,
    instId: String,
    last: String,
    lastSz: String,
    askPx: String,
    askSz: String,
    bidPx: String,
    bidSz: String,
    open24h: String,
    high24h: String,
    low24h: String,
    volCcy24h: String,
    vol24h: String,
    change24hPct: Option[Double] = None,
    ts: String
) derives JsonModel

final case class Candle(
    ts: String,
    isoTime: String,
    open: String,
    high: String,
    low: String,
    close: String,
    vol: String,
    volCcy: String,
    volCcyQuote: String,
    confirm: Boolean
) derives JsonModel

final case class OrderBookLevel(
    px: String,
    sz: String,
    orders: String,
    liquidatedOrders: Option[String] = None
) derives JsonModel

final case class OrderBook(
    instId: String,
    bestBid: Option[String] = None,
    bestAsk: Option[String] = None,
    spread: Option[String] = None,
    asks: Vector[OrderBookLevel],
    bids: Vector[OrderBookLevel],
    ts: String
) derives JsonModel

final case class PublicTrade(
    instId: String,
    tradeId: String,
    px: String,
    sz: String,
    side: String,
    ts: String
) derives JsonModel

// --- Public Derivatives & Instrument Models ---

final case class InstrumentSpec(
    instId: String,
    instType: String,
    uly: Option[String] = None,
    instFamily: Option[String] = None,
    baseCcy: Option[String] = None,
    quoteCcy: Option[String] = None,
    settleCcy: Option[String] = None,
    ctVal: Option[String] = None,
    ctValCcy: Option[String] = None,
    ctMult: Option[String] = None,
    ctType: Option[String] = None,
    minSz: String,
    lotSz: String,
    tickSz: String,
    maxLmtSz: Option[String] = None,
    maxMktSz: Option[String] = None,
    lever: Option[String] = None,
    state: String
) derives JsonModel

final case class FundingRateHistoryItem(
    instId: String,
    fundingRate: String,
    realizedRate: Option[String] = None,
    fundingTime: String
) derives JsonModel

final case class FundingRateInfo(
    instId: String,
    instType: String,
    fundingRate: String,
    nextFundingRate: Option[String] = None,
    fundingTime: String,
    nextFundingTime: Option[String] = None,
    minFundingRate: Option[String] = None,
    maxFundingRate: Option[String] = None,
    settState: Option[String] = None,
    history: Vector[FundingRateHistoryItem] = Vector.empty
) derives JsonModel

final case class OpenInterestItem(
    instId: String,
    instType: String,
    oi: String,
    oiCcy: String,
    oiUsd: Option[String] = None,
    ts: String
) derives JsonModel

final case class LiquidationRecord(
    instId: String,
    instType: String,
    uly: Option[String] = None,
    instFamily: Option[String] = None,
    side: String,
    posSide: String,
    bkPx: String,
    sz: String,
    bkLoss: String,
    ccy: Option[String] = None,
    ts: String
) derives JsonModel

// --- Account Models ---

final case class AssetEquity(
    ccy: String,
    eq: String,
    eqUsd: String,
    cashBal: String,
    availBal: String,
    availEq: String,
    frozenBal: String,
    ordFrozen: String,
    upl: String
) derives JsonModel

final case class AccountBalance(
    totalEqUsd: String,
    isoEq: Option[String] = None,
    adjEq: Option[String] = None,
    availEq: Option[String] = None,
    ordFroz: Option[String] = None,
    imr: Option[String] = None,
    mmr: Option[String] = None,
    mgnRatio: Option[String] = None,
    notionalUsd: Option[String] = None,
    uTime: String,
    details: Vector[AssetEquity]
) derives JsonModel

final case class PositionInfo(
    instType: String,
    instId: String,
    posId: String,
    mgnMode: String,
    posSide: String,
    pos: String,
    availPos: String,
    avgPx: String,
    markPx: String,
    liqPx: Option[String] = None,
    lever: String,
    margin: Option[String] = None,
    imr: Option[String] = None,
    mmr: Option[String] = None,
    mgnRatio: Option[String] = None,
    upl: String,
    uplRatio: String,
    notionalUsd: Option[String] = None,
    cTime: String,
    uTime: String
) derives JsonModel

final case class AccountBill(
    billId: String,
    instType: Option[String] = None,
    instId: Option[String] = None,
    ccy: String,
    mgnMode: Option[String] = None,
    billType: String,
    subType: String,
    balChg: String,
    bal: String,
    sz: Option[String] = None,
    px: Option[String] = None,
    fee: Option[String] = None,
    pnl: Option[String] = None,
    ts: String
) derives JsonModel

final case class SetLeverageRequest(
    profile: String,
    lever: String,
    mgnMode: String,
    instId: Option[String] = None,
    ccy: Option[String] = None,
    posSide: Option[String] = None
) derives JsonModel

final case class LeverageSetting(
    instId: Option[String] = None,
    ccy: Option[String] = None,
    mgnMode: String,
    posSide: Option[String] = None,
    lever: String
) derives JsonModel

// --- Trade Models ---

final case class PlaceOrderRequest(
    profile: String,
    instId: String,
    side: String,
    ordType: String = "market",
    tdMode: Option[String] = None,
    sz: Option[String] = None,
    baseSz: Option[String] = None,
    px: Option[String] = None,
    ccy: Option[String] = None,
    posSide: Option[String] = None,
    reduceOnly: Option[Boolean] = None,
    tgtCcy: Option[String] = None,
    clOrdId: Option[String] = None,
    tag: Option[String] = None,
    tpTriggerPx: Option[String] = None,
    tpOrdPx: Option[String] = None,
    slTriggerPx: Option[String] = None,
    slOrdPx: Option[String] = None
) derives JsonModel

final case class OrderAck(
    ordId: String,
    clOrdId: Option[String] = None,
    instId: String,
    resolvedSz: Option[String] = None,
    sCode: String,
    sMsg: String,
    ts: Option[String] = None
) derives JsonModel

final case class CancelOrderRequest(
    profile: String,
    instId: String,
    ordId: Option[String] = None,
    clOrdId: Option[String] = None
) derives JsonModel

final case class AmendOrderRequest(
    profile: String,
    instId: String,
    ordId: Option[String] = None,
    clOrdId: Option[String] = None,
    newSz: Option[String] = None,
    newPx: Option[String] = None,
    cxlOnFail: Option[Boolean] = None,
    reqId: Option[String] = None
) derives JsonModel

final case class OrderDetail(
    instType: String,
    instId: String,
    ordId: String,
    clOrdId: Option[String] = None,
    tdMode: String,
    side: String,
    posSide: Option[String] = None,
    ordType: String,
    sz: String,
    px: Option[String] = None,
    accFillSz: String,
    avgPx: Option[String] = None,
    state: String,
    lever: Option[String] = None,
    fee: Option[String] = None,
    feeCcy: Option[String] = None,
    pnl: Option[String] = None,
    reduceOnly: Boolean = false,
    cTime: String,
    uTime: String
) derives JsonModel

final case class PlaceAlgoOrderRequest(
    profile: String,
    instId: String,
    tdMode: String,
    side: String,
    ordType: String = "conditional",
    sz: Option[String] = None,
    closeFraction: Option[String] = None,
    posSide: Option[String] = None,
    ccy: Option[String] = None,
    reduceOnly: Option[Boolean] = None,
    algoClOrdId: Option[String] = None,
    tpTriggerPx: Option[String] = None,
    tpOrdPx: Option[String] = None,
    slTriggerPx: Option[String] = None,
    slOrdPx: Option[String] = None,
    triggerPx: Option[String] = None,
    orderPx: Option[String] = None,
    callbackRatio: Option[String] = None,
    callbackSpread: Option[String] = None,
    activePx: Option[String] = None
) derives JsonModel

final case class AlgoOrderAck(
    algoId: String,
    algoClOrdId: Option[String] = None,
    sCode: String,
    sMsg: String
) derives JsonModel

final case class CancelAlgoItem(
    instId: String,
    algoId: String
) derives JsonModel

final case class CancelAlgoRequest(
    profile: String,
    orders: Vector[CancelAlgoItem]
) derives JsonModel

final case class AlgoOrderDetail(
    algoId: String,
    algoClOrdId: Option[String] = None,
    instType: String,
    instId: String,
    tdMode: String,
    side: String,
    posSide: Option[String] = None,
    ordType: String,
    sz: String,
    state: String,
    tpTriggerPx: Option[String] = None,
    tpOrdPx: Option[String] = None,
    slTriggerPx: Option[String] = None,
    slOrdPx: Option[String] = None,
    triggerPx: Option[String] = None,
    orderPx: Option[String] = None,
    actualSz: Option[String] = None,
    actualPx: Option[String] = None,
    cTime: String,
    uTime: Option[String] = None
) derives JsonModel

// --- Asset / Funding / Deposit / Withdrawal Models ---

final case class FundingBalance(
    ccy: String,
    bal: String,
    availBal: String,
    frozenBal: String
) derives JsonModel

final case class CurrencyChainInfo(
    ccy: String,
    name: String,
    chain: String,
    canDep: Boolean,
    canWd: Boolean,
    canInternal: Boolean,
    minDep: Option[String] = None,
    minWd: Option[String] = None,
    maxWd: Option[String] = None,
    wdTickSz: Option[String] = None,
    minFee: Option[String] = None,
    maxFee: Option[String] = None,
    mainNet: Boolean = false
) derives JsonModel

final case class DepositAddressInfo(
    ccy: String,
    chain: String,
    addr: String,
    tag: Option[String] = None,
    memo: Option[String] = None,
    pmtId: Option[String] = None,
    selected: Boolean = false,
    to: Option[String] = None
) derives JsonModel

final case class TransferRequest(
    profile: String,
    ccy: String,
    amt: String,
    from: String = "funding",
    to: String = "trading",
    transferType: String = "0",
    subAcct: Option[String] = None,
    instId: Option[String] = None,
    toInstId: Option[String] = None,
    clientId: Option[String] = None
) derives JsonModel

final case class TransferResult(
    transId: String,
    ccy: String,
    amt: String,
    from: String,
    to: String,
    clientId: Option[String] = None
) derives JsonModel

final case class WithdrawRequest(
    profile: String,
    ccy: String,
    amt: String,
    toAddr: String,
    dest: String = "on_chain",
    chain: Option[String] = None,
    fee: Option[String] = None,
    areaCode: Option[String] = None,
    toAddrType: Option[String] = None,
    clientId: Option[String] = None,
    rcvrInfo: Option[Json] = None
) derives JsonModel

final case class WithdrawAck(
    wdId: String,
    ccy: String,
    amt: String,
    chain: Option[String] = None,
    clientId: Option[String] = None
) derives JsonModel

final case class CancelWithdrawResult(
    wdId: String
) derives JsonModel

final case class DepositRecord(
    depId: String,
    ccy: String,
    chain: String,
    amt: String,
    from: Option[String] = None,
    to: Option[String] = None,
    txId: Option[String] = None,
    state: String,
    actualDepBlkConfirm: Option[String] = None,
    ts: String
) derives JsonModel

final case class WithdrawalRecord(
    wdId: String,
    clientId: Option[String] = None,
    ccy: String,
    chain: String,
    amt: String,
    fee: Option[String] = None,
    feeCcy: Option[String] = None,
    from: Option[String] = None,
    to: String,
    txId: Option[String] = None,
    state: String,
    ts: String
) derives JsonModel

// --- Realtime Stream / Watch Models ---

final case class OkxStreamEvent(
    channel: String,
    instId: Option[String] = None,
    instType: Option[String] = None,
    action: Option[String] = None,
    ts: Long,
    data: Json
) derives JsonModel

final case class WatchResult(
    channel: String,
    scope: String,
    simulated: Boolean,
    count: Int,
    events: Vector[OkxStreamEvent]
) derives JsonModel
