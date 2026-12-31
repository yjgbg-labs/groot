package groot.okx

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.{CommandsScope, PlainText, SSE}
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import java.net.http.HttpClient

object OkxModule extends GrootModule[(KvService, HttpClient), OkxService], Configured["okx", OkxConfig]:
  override def service(in: (KvService, HttpClient)): ConfigRegistry ?=> Resource[IO, OkxService] =
    val (kv, http) = in
    OkxService.resource(kv, config = currentConfig, httpClient = Some(http))

  override def routes(service: OkxService): CommandsScope ?=> Unit = commands("okx") {
    description("Access OKX v5 spot/derivatives market data, public metrics, unified accounts, trading, transfers and live public streams via OAuth Device Flow or V5 API Key profiles")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid OKX parameter, missing explicit profile, sizing error or rejected business request") }
    val unauth = response.json[ErrorBody](401) { description("OKX profile not found, OAuth token invalid/expired, or invalid V5 API Key/signature/passphrase") }
    val forbidden = response.json[ErrorBody](403) { description("OKX authorization denied, insufficient scope/permission, regional restriction, or blocked by local tradePolicy") }
    val missing = response.json[ErrorBody](404) { description("OKX instrument, order or resource not found") }
    val conflict = response.json[ErrorBody](409) { description("OKX duplicate clOrdId/clientId or state conflict") }
    val large = response.json[ErrorBody](413) { description("OKX response or WebSocket frame exceeds maxJsonBytes") }
    val rateLimited = response.json[ErrorBody](429) { description("OKX API rate limit exceeded") }
    val upstream = response.json[ErrorBody](502) { description("OKX REST, OAuth or WebSocket upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("OKX request or device code authorization timed out") }

    recover { case e: OkxFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_okx"         => invalid(b)
        case "okx_unauthenticated" => unauth(b)
        case "okx_forbidden"       => forbidden(b)
        case "okx_not_found"       => missing(b)
        case "okx_conflict"        => conflict(b)
        case "okx_limit"           => large(b)
        case "okx_rate_limited"    => rateLimited(b)
        case "okx_timeout"         => timedOut(b)
        case _                     => upstream(b)
    }

    command[SSE[PlainText]]("login") {
      exposeOn(cli)
      description("Log in to OKX via interactive browser OAuth Device Flow (default) or V5 API Key (--apiKey, --secretKey, --passphrase) under an explicit profile in KV (okx:state)")
      val profile = param[String]("profile", "Explicit profile name to save (e.g. main, scalper, demo)") { minLength(1); maxLength(64) }
      val apiKey = param[Option[String]]("apiKey", "Optional OKX V5 API Key; when provided, --secretKey and --passphrase are also required (omit for browser OAuth Device Flow)") { logSkip() }
      val secretKey = param[Option[String]]("secretKey", "Optional OKX V5 Secret Key (required when --apiKey is provided)") { logSkip() }
      val passphrase = param[Option[String]]("passphrase", "Optional OKX V5 API Passphrase (required when --apiKey is provided)") { logSkip() }
      val simulated = param[Boolean]("simulated", "Enable OKX demo/simulated trading mode (x-simulated-trading: 1)") { default(false) }
      val label = param[Option[String]]("label", "Optional human-readable note for this profile")
      handle {
        service.login(
          profileName = profile.value,
          simulated = simulated.value,
          label = label.value,
          apiKey = apiKey.value,
          secretKey = secretKey.value,
          passphrase = passphrase.value
        )
      }
    }

    command[WhoamiResult]("loginKey") {
      exposeOn(cli)
      description("Verify and persist an OKX V5 API Key profile via JSON body (e.g. --body - from stdin) into KV (okx:state)")
      val input = body[LoginKeyRequest]("Explicit profile name, V5 apiKey, secretKey, passphrase, optional simulated flag and label") { logSkip() }
      handle { service.loginKey(input.value) }
    }

    command[LogoutResult]("logout") {
      exposeOn(cli)
      description("Remove an explicitly named OKX profile from KV (okx:state)")
      val profile = param[String]("profile", "Explicit profile name to remove") { minLength(1); maxLength(64) }
      handle { service.logout(profile.value) }
    }

    command[WhoamiResult]("whoami") {
      description("Inspect a named OKX profile (oauth or api_key), account mode, permissions and local tradePolicy")
      val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
      handle { service.whoami(profile.value) }
    }

    command[OkxApiResponse]("api") {
      description("Send a raw OKX v5 REST request signed with the explicit profile's OAuth token or V5 API Key when auth=true")
      val input = body[OkxApiRequest]("HTTP method, /api/v5/* path, query, headers, JSON body, auth flag and explicit profile (required when auth=true)") { logSkip() }
      handle { service.api(input.value) }
    }

    command[SSE[OkxStreamEvent]]("stream") {
      exposeOn(cli)
      description("Stream real-time public OKX v5 WebSocket events (tickers, books5, trades, candle1m, funding-rate, liquidation-orders) as SSE")
      val channel = param[String]("channel", "Public OKX WS channel (e.g. tickers, books5, trades, candle1m, funding-rate, liquidation-orders)") { minLength(1) }
      val instId = param[Option[String]]("instId", "Optional instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)")
      val instType = param[Option[String]]("instType", "Optional instrument type (SPOT, MARGIN, SWAP, FUTURES, OPTION)")
      val instFamily = param[Option[String]]("instFamily", "Optional instrument family (e.g. BTC-USDT)")
      val scope = param[Option[String]]("scope", "Public WS endpoint scope: auto (default), public or business")
      val simulated = param[Boolean]("simulated", "Connect to simulated/demo public WebSocket endpoint") { default(false) }
      val maxEvents = param[Option[Int]]("maxEvents", "Optional maximum number of events before closing")
      val duration = param[Option[String]]("duration", "Optional stream duration before closing (e.g. 10s, 5m)")
      handle {
        service.stream(
          channel = channel.value,
          instId = instId.value,
          instType = instType.value,
          instFamily = instFamily.value,
          scope = scope.value,
          simulated = simulated.value,
          maxEvents = maxEvents.value,
          duration = duration.value
        )
      }
    }

    command[WatchResult]("watch") {
      description("Collect a bounded batch of live public OKX v5 WebSocket events and return structured JSON")
      val channel = param[String]("channel", "Public OKX WS channel (e.g. tickers, books5, trades, candle1m, funding-rate, liquidation-orders)") { minLength(1) }
      val instId = param[Option[String]]("instId", "Optional instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)")
      val instType = param[Option[String]]("instType", "Optional instrument type (SPOT, MARGIN, SWAP, FUTURES, OPTION)")
      val instFamily = param[Option[String]]("instFamily", "Optional instrument family (e.g. BTC-USDT)")
      val scope = param[Option[String]]("scope", "Public WS endpoint scope: auto (default), public or business")
      val simulated = param[Boolean]("simulated", "Connect to simulated/demo public WebSocket endpoint") { default(false) }
      val maxEvents = param[Int]("maxEvents", "Maximum events to collect before returning") { default(5); minimum(1); maximum(200) }
      val duration = param[String]("duration", "Maximum wait window (up to 60s, e.g. 5s, 15s)") { default("5s"); minLength(2) }
      handle {
        service.watch(
          channel = channel.value,
          instId = instId.value,
          instType = instType.value,
          instFamily = instFamily.value,
          scope = scope.value,
          simulated = simulated.value,
          maxEvents = maxEvents.value,
          duration = duration.value
        )
      }
    }

    commands("profile") {
      description("Inspect saved OKX profiles (oauth and api_key; every authenticated operation requires specifying profile explicitly)")
      command[Vector[ProfileSummary]]("list") {
        description("List saved OKX profiles with authType, UID, account mode, masked API key or OAuth scopes/expiry and simulation flags")
        handle { service.profileList }
      }
    }

    commands("market") {
      description("Read public OKX spot and derivatives tickers, candlesticks, order books and recent trades without authentication")
      command[Ticker]("ticker") {
        description("Read the latest 24h ticker snapshot for a single instrument (e.g. BTC-USDT or BTC-USDT-SWAP)")
        val instId = param[String]("instId", "Instrument ID (e.g. BTC-USDT, ETH-USDT-SWAP)") { minLength(3) }
        handle { service.marketTicker(instId.value) }
      }
      command[Vector[Ticker]]("tickers") {
        description("List and rank tickers by instrument type with optional quote currency filter and sorting")
        val instType = param[String]("instType", "Instrument type: SPOT, SWAP, FUTURES or OPTION") { default("SPOT") }
        val uly = param[Option[String]]("uly", "Optional underlying filter (e.g. BTC-USDT)")
        val instFamily = param[Option[String]]("instFamily", "Optional instrument family filter")
        val quoteCcy = param[Option[String]]("quoteCcy", "Optional quote currency filter (e.g. USDT, USDC)")
        val sortBy = param[String]("sortBy", "Sort key: volCcy24h, change24hPct, change24hAsc or last") { default("volCcy24h") }
        val limit = param[Int]("limit", "Maximum tickers to return") { default(50); minimum(1); maximum(500) }
        handle { service.marketTickers(instType.value, uly.value, instFamily.value, quoteCcy.value, sortBy.value, limit.value) }
      }
      command[Vector[Candle]]("candles") {
        description("Read OHLCV candlesticks (1m, 5m, 15m, 1H, 4H, 1D, etc.) for an instrument")
        val instId = param[String]("instId", "Instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)") { minLength(3) }
        val bar = param[String]("bar", "Bar interval (e.g. 1m, 3m, 5m, 15m, 30m, 1H, 2H, 4H, 6H, 12H, 1D, 1W)") { default("1H") }
        val limit = param[Int]("limit", "Number of candles (up to 300, or 100 when history=true)") { default(100); minimum(1); maximum(300) }
        val after = param[Option[String]]("after", "Pagination: return records earlier than this Unix ms timestamp")
        val before = param[Option[String]]("before", "Pagination: return records newer than this Unix ms timestamp")
        val history = param[Boolean]("history", "Query historical archive endpoint (/api/v5/market/history-candles)") { default(false) }
        handle { service.marketCandles(instId.value, bar.value, limit.value, after.value, before.value, history.value) }
      }
      command[OrderBook]("orderbook") {
        description("Read L2 order book depth with computed best bid/ask and spread")
        val instId = param[String]("instId", "Instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)") { minLength(3) }
        val sz = param[Int]("sz", "Depth levels per side (1-400)") { default(20); minimum(1); maximum(400) }
        handle { service.marketOrderbook(instId.value, sz.value) }
      }
      command[Vector[PublicTrade]]("trades") {
        description("Read recent public trades for an instrument")
        val instId = param[String]("instId", "Instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)") { minLength(3) }
        val limit = param[Int]("limit", "Number of trades (1-500)") { default(50); minimum(1); maximum(500) }
        handle { service.marketTrades(instId.value, limit.value) }
      }
    }

    commands("public") {
      description("Read public OKX instrument specifications, perpetual funding rates, open interest and liquidation orders")
      command[Vector[InstrumentSpec]]("instruments") {
        description("Query trading instrument specifications including contract value (ctVal), minSz, lotSz and tickSz")
        val instType = param[String]("instType", "Instrument type: SPOT, MARGIN, SWAP, FUTURES or OPTION") { default("SPOT") }
        val instId = param[Option[String]]("instId", "Optional exact instrument ID (e.g. BTC-USDT-SWAP)")
        val uly = param[Option[String]]("uly", "Optional underlying filter")
        val instFamily = param[Option[String]]("instFamily", "Optional instrument family filter")
        val limit = param[Int]("limit", "Maximum specs to return") { default(100); minimum(1); maximum(1000) }
        handle { service.publicInstruments(instType.value, instId.value, uly.value, instFamily.value, limit.value) }
      }
      command[FundingRateInfo]("fundingRate") {
        description("Read current and predicted perpetual swap funding rate with optional settled history")
        val instId = param[String]("instId", "Swap instrument ID (e.g. BTC-USDT-SWAP; '-SWAP' appended if omitted)") { minLength(3) }
        val historyLimit = param[Int]("historyLimit", "Optional number of historical settled rates to include (0-100)") { default(0); minimum(0); maximum(100) }
        handle { service.publicFundingRate(instId.value, historyLimit.value) }
      }
      command[Vector[OpenInterestItem]]("openInterest") {
        description("Read open interest across SWAP, FUTURES or OPTION contracts")
        val instType = param[String]("instType", "Derivative type: SWAP, FUTURES or OPTION") { default("SWAP") }
        val instId = param[Option[String]]("instId", "Optional exact instrument ID")
        val uly = param[Option[String]]("uly", "Optional underlying (e.g. BTC-USDT)")
        val instFamily = param[Option[String]]("instFamily", "Optional instrument family (e.g. BTC-USDT)")
        val limit = param[Int]("limit", "Maximum items to return") { default(100); minimum(1); maximum(500) }
        handle { service.publicOpenInterest(instType.value, instId.value, uly.value, instFamily.value, limit.value) }
      }
      command[Vector[LiquidationRecord]]("liquidations") {
        description("Read recent public forced liquidation orders for derivatives or margin")
        val instType = param[String]("instType", "Instrument type: SWAP, FUTURES, OPTION or MARGIN") { default("SWAP") }
        val instFamily = param[Option[String]]("instFamily", "Instrument family (defaults to BTC-USDT for derivatives when omitted)")
        val uly = param[Option[String]]("uly", "Optional underlying")
        val ccy = param[Option[String]]("ccy", "Currency for MARGIN liquidations (defaults to BTC)")
        val state = param[String]("state", "Order state: filled or unfilled") { default("filled") }
        val limit = param[Int]("limit", "Maximum liquidation records to return") { default(50); minimum(1); maximum(200) }
        handle { service.publicLiquidations(instType.value, instFamily.value, uly.value, ccy.value, state.value, limit.value) }
      }
    }

    commands("account") {
      description("Inspect unified trading account equity, derivative positions, bills and leverage settings")
      command[AccountBalance]("balance") {
        description("Read unified trading account total USD equity, margin ratio and per-currency breakdown")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional comma-separated currency filter (e.g. BTC,ETH,USDT)")
        val nonZeroOnly = param[Boolean]("nonZeroOnly", "Omit zero-balance currencies") { default(true) }
        handle { service.accountBalance(profile.value, ccy.value, nonZeroOnly.value) }
      }
      command[Vector[PositionInfo]]("positions") {
        description("List open derivative/margin positions with mark price, liquidation price and unrealized PnL")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional filter: MARGIN, SWAP, FUTURES or OPTION")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val posId = param[Option[String]]("posId", "Optional position ID filter")
        handle { service.accountPositions(profile.value, instType.value, instId.value, posId.value) }
      }
      command[Vector[AccountBill]]("bills") {
        description("Read recent unified account ledger bills (trades, funding fees, transfers, liquidations)")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional instrument type filter")
        val ccy = param[Option[String]]("ccy", "Optional currency filter")
        val mgnMode = param[Option[String]]("mgnMode", "Optional margin mode filter: isolated or cross")
        val billType = param[Option[String]]("billType", "Optional OKX bill type code (e.g. 1=transfer, 2=trade, 8=funding)")
        val limit = param[Int]("limit", "Maximum bills to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.accountBills(profile.value, instType.value, ccy.value, mgnMode.value, billType.value, limit.value) }
      }
      command[Vector[LeverageSetting]]("setLeverage") {
        description("Set cross or isolated leverage for an instrument or currency")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val lever = param[String]("lever", "Target leverage (e.g. 3, 5, 10)") { minLength(1) }
        val mgnMode = param[String]("mgnMode", "Margin mode: cross or isolated") { minLength(1) }
        val instId = param[Option[String]]("instId", "Instrument ID (for isolated or cross per-instrument leverage)")
        val ccy = param[Option[String]]("ccy", "Currency (for cross margin leverage)")
        val posSide = param[Option[String]]("posSide", "Optional position side: long, short or net")
        handle {
          service.accountSetLeverage(
            SetLeverageRequest(profile.value, lever.value, mgnMode.value, instId.value, ccy.value, posSide.value)
          )
        }
      }
    }

    commands("trade") {
      description("Place, amend, cancel and inspect spot, margin, futures, swap and algorithmic orders")
      command[OrderAck]("order") {
        description("Place a spot or derivative order; supports contract sz or automatic ctVal conversion via baseSz plus attached TP/SL")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)") { minLength(3) }
        val side = param[String]("side", "Order side: buy or sell") { minLength(3) }
        val ordType = param[String]("ordType", "Order type: market, limit, post_only, fok, ioc") { default("market"); minLength(1) }
        val tdMode = param[Option[String]]("tdMode", "Trade mode: cash (default for SPOT), cross or isolated")
        val sz = param[Option[String]]("sz", "Order size in contracts/units (mutually exclusive with baseSz)")
        val baseSz = param[Option[String]]("baseSz", "Base asset size auto-converted via ctVal for SWAP/FUTURES")
        val px = param[Option[String]]("px", "Order price (required for limit orders)")
        val ccy = param[Option[String]]("ccy", "Optional margin currency")
        val posSide = param[Option[String]]("posSide", "Optional position side: net, long or short")
        val reduceOnly = param[Option[Boolean]]("reduceOnly", "Only reduce an existing position")
        val tgtCcy = param[Option[String]]("tgtCcy", "Optional target currency for SPOT market orders: base_ccy or quote_ccy")
        val clOrdId = param[Option[String]]("clOrdId", "Optional client order ID (1..32 alphanumeric chars)")
        val orderTag = param[Option[String]]("tag", "Optional order tag")
        val tpTriggerPx = param[Option[String]]("tpTriggerPx", "Optional attached take-profit trigger price")
        val tpOrdPx = param[Option[String]]("tpOrdPx", "Optional attached take-profit order price (-1 for market)")
        val slTriggerPx = param[Option[String]]("slTriggerPx", "Optional attached stop-loss trigger price")
        val slOrdPx = param[Option[String]]("slOrdPx", "Optional attached stop-loss order price (-1 for market)")
        handle {
          service.tradeOrder(
            PlaceOrderRequest(
              profile = profile.value,
              instId = instId.value,
              side = side.value,
              ordType = ordType.value,
              tdMode = tdMode.value,
              sz = sz.value,
              baseSz = baseSz.value,
              px = px.value,
              ccy = ccy.value,
              posSide = posSide.value,
              reduceOnly = reduceOnly.value,
              tgtCcy = tgtCcy.value,
              clOrdId = clOrdId.value,
              tag = orderTag.value,
              tpTriggerPx = tpTriggerPx.value,
              tpOrdPx = tpOrdPx.value,
              slTriggerPx = slTriggerPx.value,
              slOrdPx = slOrdPx.value
            )
          )
        }
      }
      command[OrderAck]("cancel") {
        description("Cancel an open order by ordId or clOrdId")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID") { minLength(3) }
        val ordId = param[Option[String]]("ordId", "OKX order ID")
        val clOrdId = param[Option[String]]("clOrdId", "Client-supplied order ID")
        handle { service.tradeCancel(CancelOrderRequest(profile.value, instId.value, ordId.value, clOrdId.value)) }
      }
      command[OrderAck]("amend") {
        description("Amend newSz and/or newPx of an open order by ordId or clOrdId")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID") { minLength(3) }
        val ordId = param[Option[String]]("ordId", "OKX order ID")
        val clOrdId = param[Option[String]]("clOrdId", "Client-supplied order ID")
        val newSz = param[Option[String]]("newSz", "Updated order size")
        val newPx = param[Option[String]]("newPx", "Updated order price")
        val cxlOnFail = param[Option[Boolean]]("cxlOnFail", "Cancel order automatically if amendment fails")
        val reqId = param[Option[String]]("reqId", "Optional amendment request ID")
        handle {
          service.tradeAmend(
            AmendOrderRequest(profile.value, instId.value, ordId.value, clOrdId.value, newSz.value, newPx.value, cxlOnFail.value, reqId.value)
          )
        }
      }
      command[OrderDetail]("get") {
        description("Inspect a single order by instId and ordId or clOrdId")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID") { minLength(3) }
        val ordId = param[Option[String]]("ordId", "OKX order ID")
        val clOrdId = param[Option[String]]("clOrdId", "Client-supplied order ID")
        handle { service.tradeGet(profile.value, instId.value, ordId.value, clOrdId.value) }
      }
      command[Vector[OrderDetail]]("openOrders") {
        description("List currently open (pending/partially filled) orders")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional filter: SPOT, MARGIN, SWAP, FUTURES or OPTION")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val ordType = param[Option[String]]("ordType", "Optional order type filter")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeOpenOrders(profile.value, instType.value, instId.value, ordType.value, limit.value) }
      }
      command[Vector[OrderDetail]]("history") {
        description("List recent completed/canceled historical orders (last 7 days)")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instType = param[String]("instType", "Instrument type: SPOT, MARGIN, SWAP, FUTURES or OPTION") { default("SPOT") }
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val ordType = param[Option[String]]("ordType", "Optional order type filter")
        val state = param[Option[String]]("state", "Optional state filter: filled or canceled")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeHistory(profile.value, instType.value, instId.value, ordType.value, state.value, limit.value) }
      }
      command[AlgoOrderAck]("algoOrder") {
        description("Place a conditional TP/SL, OCO, trigger, trailing-stop or TWAP algorithmic order")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID") { minLength(3) }
        val tdMode = param[String]("tdMode", "Trade mode: cash, cross or isolated") { minLength(1) }
        val side = param[String]("side", "Order side: buy or sell") { minLength(3) }
        val ordType = param[String]("ordType", "Algo order type: conditional, oco, trigger, move_order_stop or twap") { default("conditional"); minLength(1) }
        val sz = param[Option[String]]("sz", "Order size")
        val closeFraction = param[Option[String]]("closeFraction", "Optional position close fraction (e.g. 1 for 100%)")
        val posSide = param[Option[String]]("posSide", "Optional position side: net, long or short")
        val ccy = param[Option[String]]("ccy", "Optional margin currency")
        val reduceOnly = param[Option[Boolean]]("reduceOnly", "Only reduce an existing position")
        val algoClOrdId = param[Option[String]]("algoClOrdId", "Optional client algo order ID")
        val tpTriggerPx = param[Option[String]]("tpTriggerPx", "Optional take-profit trigger price")
        val tpOrdPx = param[Option[String]]("tpOrdPx", "Optional take-profit order price (-1 for market)")
        val slTriggerPx = param[Option[String]]("slTriggerPx", "Optional stop-loss trigger price")
        val slOrdPx = param[Option[String]]("slOrdPx", "Optional stop-loss order price (-1 for market)")
        val triggerPx = param[Option[String]]("triggerPx", "Optional trigger price (for ordType=trigger)")
        val orderPx = param[Option[String]]("orderPx", "Optional order price (for ordType=trigger)")
        val callbackRatio = param[Option[String]]("callbackRatio", "Optional trailing-stop callback ratio")
        val callbackSpread = param[Option[String]]("callbackSpread", "Optional trailing-stop callback spread")
        val activePx = param[Option[String]]("activePx", "Optional trailing-stop activation price")
        handle {
          service.tradeAlgoOrder(
            PlaceAlgoOrderRequest(
              profile = profile.value,
              instId = instId.value,
              tdMode = tdMode.value,
              side = side.value,
              ordType = ordType.value,
              sz = sz.value,
              closeFraction = closeFraction.value,
              posSide = posSide.value,
              ccy = ccy.value,
              reduceOnly = reduceOnly.value,
              algoClOrdId = algoClOrdId.value,
              tpTriggerPx = tpTriggerPx.value,
              tpOrdPx = tpOrdPx.value,
              slTriggerPx = slTriggerPx.value,
              slOrdPx = slOrdPx.value,
              triggerPx = triggerPx.value,
              orderPx = orderPx.value,
              callbackRatio = callbackRatio.value,
              callbackSpread = callbackSpread.value,
              activePx = activePx.value
            )
          )
        }
      }
      command[Vector[AlgoOrderAck]]("cancelAlgo") {
        description("Cancel up to 10 pending algorithmic orders")
        val input = body[CancelAlgoRequest]("Explicit profile and list of {instId, algoId} pairs")
        handle { service.tradeCancelAlgo(input.value) }
      }
      command[Vector[AlgoOrderDetail]]("openAlgoOrders") {
        description("List pending algorithmic orders")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val ordType = param[String]("ordType", "Algo order type: conditional, oco, trigger, move_order_stop or twap") { default("conditional") }
        val instType = param[Option[String]]("instType", "Optional instrument type filter")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val algoId = param[Option[String]]("algoId", "Optional algoId filter")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeOpenAlgoOrders(profile.value, ordType.value, instType.value, instId.value, algoId.value, limit.value) }
      }
    }

    commands("asset") {
      description("Inspect OKX funding balances, total cross-account valuation and internal account transfers")
      command[Vector[FundingBalance]]("balances") {
        description("Read funding account balances")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional comma-separated currency filter (e.g. USDT,BTC)")
        val nonZeroOnly = param[Boolean]("nonZeroOnly", "Omit zero-balance currencies") { default(true) }
        handle { service.assetBalances(profile.value, ccy.value, nonZeroOnly.value) }
      }
      command[AssetValuation]("valuation") {
        description("Read total asset valuation across funding, trading and earn accounts")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val ccy = param[String]("ccy", "Valuation unit currency (e.g. USD, USDT, BTC, CNY)") { default("USD"); minLength(2) }
        handle { service.assetValuation(profile.value, ccy.value) }
      }
      command[TransferResult]("transfer") {
        description("Transfer funds between funding ('funding'/'6') and trading ('trading'/'18') accounts or sub-accounts")
        val profile = param[String]("profile", "Explicit OKX profile name") { minLength(1); maxLength(64) }
        val ccy = param[String]("ccy", "Currency to transfer (e.g. USDT, BTC)") { minLength(1) }
        val amt = param[String]("amt", "Transfer amount") { minLength(1) }
        val from = param[String]("from", "Source account: funding (6) or trading (18)") { default("funding"); minLength(1) }
        val to = param[String]("to", "Destination account: trading (18) or funding (6)") { default("trading"); minLength(1) }
        val transferType = param[String]("transferType", "Transfer type: 0 (within account), 1 (master->sub), 2 (sub->master)") { default("0") }
        val subAcct = param[Option[String]]("subAcct", "Optional sub-account name when transferType is 1 or 2")
        val instId = param[Option[String]]("instId", "Optional isolated margin instrument ID (source)")
        val toInstId = param[Option[String]]("toInstId", "Optional isolated margin instrument ID (destination)")
        val clientId = param[Option[String]]("clientId", "Optional client transfer ID (1..32 alphanumeric chars)")
        handle {
          service.assetTransfer(
            TransferRequest(profile.value, ccy.value, amt.value, from.value, to.value, transferType.value, subAcct.value, instId.value, toInstId.value, clientId.value)
          )
        }
      }
    }
  }
