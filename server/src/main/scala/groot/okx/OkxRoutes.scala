package groot.okx

import framework.http.ErrorBody
import framework.rpc.{CommandsScope, SSE}
import framework.rpcDsl.*

object OkxRoutes:
  def register(service: OkxService)(using CommandsScope): Unit = commands("okx") {
    description("Access OKX v5 spot/derivatives market data, public metrics, unified accounts, trading, on-chain withdrawals and live streams")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid OKX parameter, missing explicit profile, sizing error or rejected business request") }
    val unauth = response.json[ErrorBody](401) { description("OKX profile not found or API key/signature/passphrase invalid") }
    val forbidden = response.json[ErrorBody](403) { description("OKX API key lacks permission, IP restricted, or blocked by local tradePolicy/allowWithdrawal") }
    val missing = response.json[ErrorBody](404) { description("OKX instrument, order, profile or resource not found") }
    val conflict = response.json[ErrorBody](409) { description("OKX duplicate clOrdId/clientId or state conflict") }
    val large = response.json[ErrorBody](413) { description("OKX response or WebSocket frame exceeds maxJsonBytes") }
    val rateLimited = response.json[ErrorBody](429) { description("OKX API rate limit exceeded") }
    val upstream = response.json[ErrorBody](502) { description("OKX REST or WebSocket upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("OKX REST or WebSocket request timed out") }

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

    command[WhoamiResult]("login") {
      exposeOn(cli)
      description("Verify OKX API credentials against account/config and save under an explicit profile in $GROOT_HOME/okx/state.json (0600)")
      val profile = param[String]("profile", "Explicit profile name to save (e.g. main, sub1, demo)") { minLength(1); maxLength(64) }
      val apiKey = param[String]("apiKey", "OKX API Key") { minLength(4) }
      val secretKey = param[String]("secretKey", "OKX Secret Key") { minLength(4) }
      val passphrase = param[String]("passphrase", "OKX API Passphrase") { minLength(1) }
      val simulated = param[Boolean]("simulated", "Enable OKX demo/simulated trading mode (x-simulated-trading: 1)") { default(false) }
      val label = param[Option[String]]("label", "Optional human-readable note for this profile")
      handle { service.login(profile.value, apiKey.value, secretKey.value, passphrase.value, simulated.value, label.value) }
    }

    command[LogoutResult]("logout") {
      exposeOn(cli)
      description("Remove an explicitly named OKX credential profile from $GROOT_HOME/okx/state.json")
      val profile = param[String]("profile", "Explicit profile name to remove") { minLength(1); maxLength(64) }
      handle { service.logout(profile.value) }
    }

    command[WhoamiResult]("whoami") {
      description("Inspect a named OKX profile, account mode, permissions and local trade/withdrawal policy")
      val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
      handle { service.whoami(profile.value) }
    }

    command[OkxApiResponse]("api") {
      description("Send a raw OKX v5 REST request; requires explicit profile when auth=true")
      val input = body[OkxApiRequest]("HTTP method, /api/v5/* path, query, headers, JSON body, auth flag and explicit profile (required when auth=true)")
      handle { service.api(input.value) }
    }

    command[SSE[OkxStreamEvent]]("stream") {
      exposeOn(cli)
      description("Stream real-time OKX v5 WebSocket events as SSE; private channels require an explicit profile")
      val channel = param[String]("channel", "OKX WS channel (e.g. tickers, books5, trades, candle1m, account, positions, orders)") { minLength(1) }
      val instId = param[Option[String]]("instId", "Optional instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)")
      val instType = param[Option[String]]("instType", "Optional instrument type (SPOT, MARGIN, SWAP, FUTURES, OPTION)")
      val instFamily = param[Option[String]]("instFamily", "Optional instrument family (e.g. BTC-USDT)")
      val ccy = param[Option[String]]("ccy", "Optional currency filter for private account channel")
      val scope = param[Option[String]]("scope", "WS endpoint scope: auto (default), public, private or business")
      val profile = param[Option[String]]("profile", "Explicit credential profile name (required for private channels)")
      val simulated = param[Option[Boolean]]("simulated", "Override simulated/demo WebSocket endpoint")
      val maxEvents = param[Option[Int]]("maxEvents", "Optional maximum number of events before closing")
      val duration = param[Option[String]]("duration", "Optional stream duration before closing (e.g. 10s, 5m)")
      handle {
        service.stream(
          channel = channel.value,
          instId = instId.value,
          instType = instType.value,
          instFamily = instFamily.value,
          ccy = ccy.value,
          scope = scope.value,
          profile = profile.value,
          simulated = simulated.value,
          maxEvents = maxEvents.value,
          duration = duration.value
        )
      }
    }

    command[WatchResult]("watch") {
      description("Collect a bounded batch of live OKX v5 WebSocket events and return structured JSON; private channels require an explicit profile")
      val channel = param[String]("channel", "OKX WS channel (e.g. tickers, books5, trades, candle1m, account, positions, orders)") { minLength(1) }
      val instId = param[Option[String]]("instId", "Optional instrument ID (e.g. BTC-USDT or BTC-USDT-SWAP)")
      val instType = param[Option[String]]("instType", "Optional instrument type (SPOT, MARGIN, SWAP, FUTURES, OPTION)")
      val instFamily = param[Option[String]]("instFamily", "Optional instrument family (e.g. BTC-USDT)")
      val ccy = param[Option[String]]("ccy", "Optional currency filter for private account channel")
      val scope = param[Option[String]]("scope", "WS endpoint scope: auto (default), public, private or business")
      val profile = param[Option[String]]("profile", "Explicit credential profile name (required for private channels)")
      val simulated = param[Option[Boolean]]("simulated", "Override simulated/demo WebSocket endpoint")
      val maxEvents = param[Int]("maxEvents", "Maximum events to collect before returning") { default(5); minimum(1); maximum(200) }
      val duration = param[String]("duration", "Maximum wait window (up to 60s, e.g. 5s, 15s)") { default("5s"); minLength(2) }
      handle {
        service.watch(
          channel = channel.value,
          instId = instId.value,
          instType = instType.value,
          instFamily = instFamily.value,
          ccy = ccy.value,
          scope = scope.value,
          profile = profile.value,
          simulated = simulated.value,
          maxEvents = maxEvents.value,
          duration = duration.value
        )
      }
    }

    commands("profile") {
      description("Inspect saved OKX credential profiles (every private operation requires specifying profile explicitly)")
      command[Vector[ProfileSummary]]("list") {
        description("List saved OKX profiles with masked API keys, account modes and simulation flags")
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
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional comma-separated currency filter (e.g. BTC,ETH,USDT)")
        val nonZeroOnly = param[Boolean]("nonZeroOnly", "Omit zero-balance currencies") { default(true) }
        handle { service.accountBalance(profile.value, ccy.value, nonZeroOnly.value) }
      }
      command[Vector[PositionInfo]]("positions") {
        description("List open derivative/margin positions with mark price, liquidation price and unrealized PnL")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional filter: MARGIN, SWAP, FUTURES or OPTION")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val posId = param[Option[String]]("posId", "Optional position ID filter")
        handle { service.accountPositions(profile.value, instType.value, instId.value, posId.value) }
      }
      command[Vector[AccountBill]]("bills") {
        description("Read recent unified account ledger bills (trades, funding fees, transfers, liquidations)")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional instrument type filter")
        val ccy = param[Option[String]]("ccy", "Optional currency filter")
        val mgnMode = param[Option[String]]("mgnMode", "Optional margin mode filter: isolated or cross")
        val billType = param[Option[String]]("billType", "Optional OKX bill type code (e.g. 1=transfer, 2=trade, 8=funding)")
        val limit = param[Int]("limit", "Maximum bills to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.accountBills(profile.value, instType.value, ccy.value, mgnMode.value, billType.value, limit.value) }
      }
      command[Vector[LeverageSetting]]("setLeverage") {
        description("Set cross or isolated leverage for an instrument or currency")
        val input = body[SetLeverageRequest]("Explicit profile, target lever, mgnMode ('cross' or 'isolated'), instId or ccy, and optional posSide")
        handle { service.accountSetLeverage(input.value) }
      }
    }

    commands("trade") {
      description("Place, amend, cancel and inspect spot, margin, futures, swap and algorithmic orders")
      command[OrderAck]("order") {
        description("Place a spot or derivative order; supports contract sz or automatic ctVal conversion via baseSz plus attached TP/SL")
        val input = body[PlaceOrderRequest]("Explicit profile and order parameters (instId, side, ordType, tdMode, sz or baseSz, px, TP/SL triggers, clOrdId)")
        handle { service.tradeOrder(input.value) }
      }
      command[OrderAck]("cancel") {
        description("Cancel an open order by ordId or clOrdId")
        val input = body[CancelOrderRequest]("Explicit profile, target instId, and ordId or clOrdId")
        handle { service.tradeCancel(input.value) }
      }
      command[OrderAck]("amend") {
        description("Amend newSz and/or newPx of an open order by ordId or clOrdId")
        val input = body[AmendOrderRequest]("Explicit profile, target instId, ordId or clOrdId, and newSz/newPx")
        handle { service.tradeAmend(input.value) }
      }
      command[OrderDetail]("get") {
        description("Inspect a single order by instId and ordId or clOrdId")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val instId = param[String]("instId", "Instrument ID") { minLength(3) }
        val ordId = param[Option[String]]("ordId", "OKX order ID")
        val clOrdId = param[Option[String]]("clOrdId", "Client-supplied order ID")
        handle { service.tradeGet(profile.value, instId.value, ordId.value, clOrdId.value) }
      }
      command[Vector[OrderDetail]]("openOrders") {
        description("List currently open (pending/partially filled) orders")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val instType = param[Option[String]]("instType", "Optional filter: SPOT, MARGIN, SWAP, FUTURES or OPTION")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val ordType = param[Option[String]]("ordType", "Optional order type filter")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeOpenOrders(profile.value, instType.value, instId.value, ordType.value, limit.value) }
      }
      command[Vector[OrderDetail]]("history") {
        description("List recent completed/canceled historical orders (last 7 days)")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val instType = param[String]("instType", "Instrument type: SPOT, MARGIN, SWAP, FUTURES or OPTION") { default("SPOT") }
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val ordType = param[Option[String]]("ordType", "Optional order type filter")
        val state = param[Option[String]]("state", "Optional state filter: filled or canceled")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeHistory(profile.value, instType.value, instId.value, ordType.value, state.value, limit.value) }
      }
      command[AlgoOrderAck]("algoOrder") {
        description("Place a conditional TP/SL, OCO, trigger, trailing-stop or TWAP algorithmic order")
        val input = body[PlaceAlgoOrderRequest]("Explicit profile and algo order parameters (instId, tdMode, side, ordType, sz or closeFraction, trigger prices)")
        handle { service.tradeAlgoOrder(input.value) }
      }
      command[Vector[AlgoOrderAck]]("cancelAlgo") {
        description("Cancel up to 10 pending algorithmic orders")
        val input = body[CancelAlgoRequest]("Explicit profile and list of {instId, algoId} pairs")
        handle { service.tradeCancelAlgo(input.value) }
      }
      command[Vector[AlgoOrderDetail]]("openAlgoOrders") {
        description("List pending algorithmic orders")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ordType = param[String]("ordType", "Algo order type: conditional, oco, trigger, move_order_stop or twap") { default("conditional") }
        val instType = param[Option[String]]("instType", "Optional instrument type filter")
        val instId = param[Option[String]]("instId", "Optional instrument ID filter")
        val algoId = param[Option[String]]("algoId", "Optional algoId filter")
        val limit = param[Int]("limit", "Maximum orders to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.tradeOpenAlgoOrders(profile.value, ordType.value, instType.value, instId.value, algoId.value, limit.value) }
      }
    }

    commands("asset") {
      description("Manage OKX funding balances, chain fee specs, deposit addresses, account transfers and on-chain/internal withdrawals")
      command[Vector[FundingBalance]]("balances") {
        description("Read funding account balances")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional comma-separated currency filter (e.g. USDT,BTC)")
        val nonZeroOnly = param[Boolean]("nonZeroOnly", "Omit zero-balance currencies") { default(true) }
        handle { service.assetBalances(profile.value, ccy.value, nonZeroOnly.value) }
      }
      command[Vector[CurrencyChainInfo]]("currencies") {
        description("List currency network chains, deposit/withdrawal availability, minimum withdrawal limits and network fees")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional comma-separated currency filter (e.g. USDT,USDC,BTC)")
        handle { service.assetCurrencies(profile.value, ccy.value) }
      }
      command[Vector[DepositAddressInfo]]("depositAddress") {
        description("Read deposit addresses and memo/tag metadata for a currency")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[String]("ccy", "Currency symbol (e.g. USDT, BTC)") { minLength(1) }
        val chain = param[Option[String]]("chain", "Optional exact chain filter (e.g. USDT-TRC20, USDT-Arbitrum One)")
        handle { service.assetDepositAddress(profile.value, ccy.value, chain.value) }
      }
      command[TransferResult]("transfer") {
        description("Transfer funds between funding ('funding'/'6') and trading ('trading'/'18') accounts or sub-accounts")
        val input = body[TransferRequest]("Explicit profile, currency, amount, from/to accounts ('funding' or 'trading'), optional subAcct and clientId")
        handle { service.assetTransfer(input.value) }
      }
      command[WithdrawAck]("withdraw") {
        description("Submit an on-chain ('on_chain'/'4') or internal ('internal'/'3') withdrawal from the funding account")
        val input = body[WithdrawRequest]("Explicit profile, currency, amount, toAddr, dest ('on_chain' or 'internal'), optional chain, fee, clientId and rcvrInfo")
        handle { service.assetWithdraw(input.value) }
      }
      command[CancelWithdrawResult]("cancelWithdraw") {
        description("Cancel a pending withdrawal before on-chain broadcast")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val wdId = param[String]("wdId", "Withdrawal ID") { minLength(1) }
        handle { service.assetCancelWithdraw(profile.value, wdId.value) }
      }
      command[Vector[DepositRecord]]("depositHistory") {
        description("List recent deposit records with block confirmation status")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional currency filter")
        val txId = param[Option[String]]("txId", "Optional on-chain transaction hash filter")
        val state = param[Option[String]]("state", "Optional deposit state filter")
        val limit = param[Int]("limit", "Maximum records to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.assetDepositHistory(profile.value, ccy.value, txId.value, state.value, limit.value) }
      }
      command[Vector[WithdrawalRecord]]("withdrawalHistory") {
        description("List recent on-chain and internal withdrawal records")
        val profile = param[String]("profile", "Explicit OKX credential profile name") { minLength(1); maxLength(64) }
        val ccy = param[Option[String]]("ccy", "Optional currency filter")
        val wdId = param[Option[String]]("wdId", "Optional withdrawal ID filter")
        val clientId = param[Option[String]]("clientId", "Optional client-supplied withdrawal ID filter")
        val txId = param[Option[String]]("txId", "Optional on-chain transaction hash filter")
        val state = param[Option[String]]("state", "Optional withdrawal state filter")
        val limit = param[Int]("limit", "Maximum records to return (1-100)") { default(50); minimum(1); maximum(100) }
        handle { service.assetWithdrawalHistory(profile.value, ccy.value, wdId.value, clientId.value, txId.value, state.value, limit.value) }
      }
    }
  }
