package groot.command

import io.circe.Json

private[command] object BuiltinCommands:
  private val NamePattern = "^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"

  val BilibiliPlayId = "bilibili.play"
  val MgtvPlayId = "mgtv.play"
  val QishuiPlayId = "qishui.play"

  def all(timestamp: String): Vector[StoredCommandDef] = Vector(
    bilibiliPlay(timestamp),
    mgtvPlay(timestamp),
    qishuiPlay(timestamp)
  )

  private def bilibiliPlay(ts: String): StoredCommandDef = StoredCommandDef(
    id = BilibiliPlayId,
    enabled = true,
    builtin = true,
    modified = false,
    description =
      "Play a Bilibili video, multi-part series, UP-owner anthology or bangumi/movie on groot.mpv either by explicit id (BV.../ss.../ep.../URL) OR one-click search query (judged by groot.decide)",
    params = Vector(
      CommandParamSpec("id", CommandParamType.string, "BV ID, av ID, numeric aid, ss/ep ID, bilibili.com URL (with optional ?p=N) or b23.tv short link (mutually exclusive with query)", minLength = Some(2), maxLength = Some(512)),
      CommandParamSpec("query", CommandParamType.string, "One-click search keyword: concurrently recalls media/bangumi/video candidates and uses groot.decide to pick and play the best match (mutually exclusive with id)", minLength = Some(1), maxLength = Some(128)),
      CommandParamSpec("model", CommandParamType.string, "Optional decision model override when query is used (e.g. Qwen3-4B-Q4_K_M.gguf)", minLength = Some(1)),
      CommandParamSpec("page", CommandParamType.integer, "Optional 1-based part/episode number to start from; overrides URL ?p=N and saved watch history", minimum = Some(1)),
      CommandParamSpec("startSec", CommandParamType.number, "Optional start timestamp in seconds; overrides saved watch history", minimum = Some(0)),
      CommandParamSpec("resume", CommandParamType.boolean, "Automatically resume from saved Bilibili watch-history part and timestamp when page/startSec are omitted", default = Some(Json.True)),
      CommandParamSpec("autoNext", CommandParamType.boolean, "Automatically queue subsequent parts/episodes into mpv playlist for continuous playback", default = Some(Json.True)),
      CommandParamSpec("includeSeason", CommandParamType.boolean, "When autoNext=true and the video belongs to an UP-owner anthology (ugc_season), also queue subsequent anthology episodes", default = Some(Json.True)),
      CommandParamSpec("mpvName", CommandParamType.string, "Target groot.mpv instance name ('cast' is reserved for mobile casting)", default = Some(Json.fromString("main")), pattern = Some(NamePattern)),
      CommandParamSpec("video", CommandParamType.boolean, "Enable video window output (false runs headless background audio)", default = Some(Json.True)),
      CommandParamSpec("volume", CommandParamType.integer, "Optional initial mpv volume (0..150)", minimum = Some(0), maximum = Some(150)),
      CommandParamSpec("speed", CommandParamType.number, "Optional playback speed multiplier (0.25..4.0)", minimum = Some(0.25), maximum = Some(4.0)),
      CommandParamSpec("present", CommandParamType.boolean, "Automatically present groot-mpv-<mpvName> fullscreen onto Sway stage when video=true", default = Some(Json.True))
    ),
    code =
      """const rawId = typeof args.id === "string" ? args.id.trim() : "";
        |const rawQuery = typeof args.query === "string" ? args.query.trim() : "";
        |if ((rawId.length > 0) === (rawQuery.length > 0)) {
        |  throw new Error("[400:invalid_bilibili] Provide either id (e.g. BV.../ss...) OR query (search keyword), not both");
        |}
        |const mpvName = typeof args.mpvName === "string" && args.mpvName.trim() ? args.mpvName.trim() : "main";
        |if (mpvName === "cast") {
        |  throw new Error("[400:invalid_bilibili] mpvName 'cast' is reserved for mobile casting; use 'main' or another name");
        |}
        |const resume = args.resume !== false;
        |const autoNext = args.autoNext !== false;
        |const includeSeason = args.includeSeason !== false;
        |const video = args.video !== false;
        |const present = args.present !== false;
        |
        |const QUALIFIERS = [
        |  "未删减版", "未删减", "中英字幕", "完整版", "国产剧", "电视剧", "纪录片",
        |  "美剧", "英剧", "日剧", "韩剧", "泰剧", "网剧", "电影", "番剧", "动漫", "动画",
        |  "国漫", "日漫", "新番", "综艺", "正片", "全集", "中字", "国语", "粤语", "超清",
        |  "高清", "蓝光", "1080p", "imax", "4k", "hdr"
        |];
        |const RECAP_KW = ["一口气看完", "分钟看完", "影视解说", "电影解说", "解说", "速看", "混剪", "盘点", "弃用片段", "预告", "花絮"];
        |const SPAM_KW = ["需要自取", "主页自取", "主页领取", "评论区自取", "置顶自取", "无偿分享"];
        |
        |function stripQualifiers(q) {
        |  const tokens = q.split(/[\s,，/]+/).filter(Boolean);
        |  const qSet = new Set(QUALIFIERS);
        |  const filtered = tokens.filter(t => !qSet.has(t.toLowerCase()));
        |  if (filtered.length > 0 && !(tokens.length === 1 && filtered.length === 1)) {
        |    return filtered.join(" ");
        |  }
        |  const cand = filtered.length > 0 ? filtered[0] : q;
        |  const lower = cand.toLowerCase();
        |  for (const pfx of QUALIFIERS) {
        |    if (pfx.length >= 2 && lower.startsWith(pfx) && cand.length > pfx.length) {
        |      return cand.slice(pfx.length).trim() || q;
        |    }
        |  }
        |  return filtered.length > 0 ? filtered.join(" ") : q;
        |}
        |
        |function seasonRank(title) {
        |  if (/第[一1][季部]/.test(title)) return 1;
        |  if (/第[二2][季部]/.test(title)) return 2;
        |  if (/第[三3][季部]/.test(title)) return 3;
        |  if (/第[四4][季部]/.test(title)) return 4;
        |  if (/第[五5][季部]/.test(title)) return 5;
        |  return 50;
        |}
        |
        |let targetId = rawId;
        |let matchedQuery = null;
        |let matchedConfidence = null;
        |let decisionModel = null;
        |
        |if (!targetId) {
        |  const coreQuery = stripQualifiers(rawQuery);
        |  const [mRes, bRes, vRes] = await Promise.allSettled([
        |    tools.bilibili.search({ keyword: coreQuery, kind: "media", page: 1, limit: 5 }),
        |    tools.bilibili.search({ keyword: coreQuery, kind: "bangumi", page: 1, limit: 5 }),
        |    tools.bilibili.search({ keyword: rawQuery, kind: "video", page: 1, limit: 12 }),
        |  ]);
        |  if (mRes.status === "rejected" && bRes.status === "rejected" && vRes.status === "rejected") {
        |    throw vRes.reason;
        |  }
        |  const official = [
        |    ...(mRes.status === "fulfilled" ? mRes.value.body.items || [] : []),
        |    ...(bRes.status === "fulfilled" ? bRes.value.body.items || [] : []),
        |  ].map((it, idx) => ({ it, idx }))
        |   .sort((a, b) => (seasonRank(a.it.title) - seasonRank(b.it.title)) || (a.idx - b.idx))
        |   .map(x => x.it);
        |  const merged = [...official, ...(vRes.status === "fulfilled" ? vRes.value.body.items || [] : [])];
        |  const seen = new Set();
        |  const options = [];
        |  for (const item of merged) {
        |    const tid = item.seasonId > 0 ? `ss${item.seasonId}` : (item.bvid || (item.aid > 0 ? `av${item.aid}` : ""));
        |    if (!tid || seen.has(tid) || seen.size >= 18) continue;
        |    seen.add(tid);
        |    let label = "";
        |    if (item.kind === "media" || item.kind === "bangumi") {
        |      const tag = item.kind === "media" ? "官方正版影视" : "官方正版番剧";
        |      const parts = [`[${tag}] 《${item.title}》`];
        |      if (item.subtitle) parts.push(`类型:${item.subtitle}`);
        |      if (item.episodeCount) parts.push(`共${item.episodeCount}集`);
        |      if (item.score) parts.push(`评分:${Number(item.score).toFixed(1)}`);
        |      if (item.badge) parts.push(`标签:${item.badge}`);
        |      label = parts.join(" | ");
        |    } else {
        |      const dur = Number(item.durationSec || 0);
        |      const durText = item.durationSec != null ? `${Math.floor(dur / 60)}分${dur % 60}秒` : "未知";
        |      let tag = "UP主投稿视频";
        |      if ((dur > 0 && dur < 60) || SPAM_KW.some(k => item.title.includes(k))) tag = "UP主投稿·极短无效";
        |      else if (RECAP_KW.some(k => item.title.includes(k))) tag = "UP主投稿·解说剪辑";
        |      else if (dur > 0 && dur < 600) tag = "UP主投稿·短片";
        |      const parts = [`[${tag}] 《${item.title}》`, `时长:${durText}`];
        |      if (item.views != null) parts.push(`播放:${item.views}`);
        |      if (item.danmaku != null) parts.push(`弹幕:${item.danmaku}`);
        |      if (item.favorites != null) parts.push(`收藏:${item.favorites}`);
        |      if (item.author) parts.push(`UP主:${item.author}`);
        |      if (item.subtitle) parts.push(`分区:${item.subtitle}`);
        |      label = parts.join(" | ");
        |    }
        |    options.push({ id: tid, label });
        |  }
        |  if (options.length === 0) {
        |    throw new Error(`[404:bilibili_not_found] No Bilibili search results found for '${rawQuery}'`);
        |  }
        |  const decReq = {
        |    question: "选出最匹配用户搜索词的原版完整正片：优先官方正版剧集或电影（用户未指定第几季时，第一季优先于第二季）；若无官方正版，则选完整正片投稿；绝不选解说剪辑、速看、短片或极短无效视频（若用户未主动搜解说/短片且无完整正片，则选 0）。",
        |    context: `用户搜索词：${rawQuery}`,
        |    options,
        |    allowNone: true,
        |    minConfidence: 0.2,
        |  };
        |  if (typeof args.model === "string" && args.model.trim()) decReq.model = args.model.trim();
        |  const decision = (await tools.decide.choice(decReq)).body;
        |  if (!decision.selectedId) {
        |    throw new Error(`[404:bilibili_not_found] No candidate matched '${rawQuery}' with sufficient confidence`);
        |  }
        |  targetId = decision.selectedId;
        |  matchedQuery = rawQuery;
        |  matchedConfidence = decision.confidence;
        |  decisionModel = decision.model;
        |}
        |
        |const videoInfo = (await tools.bilibili.video({ id: targetId })).body;
        |const pages = (videoInfo.pages && videoInfo.pages.length > 0) ? videoInfo.pages : [{
        |  page: 1,
        |  cid: videoInfo.cid || 0,
        |  title: videoInfo.title,
        |  durationSec: videoInfo.durationSec || 0,
        |  bvid: videoInfo.bvid || null,
        |  aid: videoInfo.aid || null,
        |  epId: videoInfo.epId || null,
        |  playUrl: videoInfo.playUrl,
        |}];
        |
        |function unfinishedHistorySec(part) {
        |  const sec = Number(videoInfo.progressSec || 0);
        |  if (sec > 0 && ((part.durationSec || 0) <= 30 || sec < part.durationSec - 15)) return sec;
        |  return null;
        |}
        |
        |const explicitPage = args.page != null ? Number(args.page) : (videoInfo.requestedPage != null ? Number(videoInfo.requestedPage) : null);
        |let selectedPart = pages[0];
        |let effectiveStartSec = 0;
        |let resumedFromHistory = false;
        |
        |if (explicitPage != null) {
        |  const found = pages.find(p => p.page === explicitPage) || pages[explicitPage - 1];
        |  if (!found) {
        |    throw new Error(`[400:invalid_bilibili] Requested page ${explicitPage} is out of range (1..${pages.length})`);
        |  }
        |  selectedPart = found;
        |  if (args.startSec != null) {
        |    effectiveStartSec = Number(args.startSec);
        |  } else if (resume && videoInfo.lastPlayPage === found.page) {
        |    const h = unfinishedHistorySec(found);
        |    if (h != null) { effectiveStartSec = h; resumedFromHistory = true; }
        |  }
        |} else if (args.startSec != null) {
        |  effectiveStartSec = Number(args.startSec);
        |} else if (resume) {
        |  const histPart = videoInfo.lastPlayPage != null
        |    ? (pages.find(p => p.page === videoInfo.lastPlayPage) || pages[videoInfo.lastPlayPage - 1])
        |    : null;
        |  if (histPart) {
        |    const prog = Number(videoInfo.progressSec || 0);
        |    const finished = (histPart.durationSec || 0) > 30 && prog >= histPart.durationSec - 15;
        |    if (finished) {
        |      const idx = pages.findIndex(p => p.page === histPart.page);
        |      if (autoNext && idx >= 0 && idx + 1 < pages.length) {
        |        selectedPart = pages[idx + 1];
        |        resumedFromHistory = true;
        |      }
        |    } else if (prog > 0) {
        |      selectedPart = histPart;
        |      effectiveStartSec = prog;
        |      resumedFromHistory = true;
        |    } else {
        |      selectedPart = histPart;
        |      resumedFromHistory = histPart.page > 1;
        |    }
        |  } else {
        |    const h = unfinishedHistorySec(pages[0]);
        |    if (h != null) { effectiveStartSec = h; resumedFromHistory = true; }
        |  }
        |}
        |
        |function directPartUrl(p) {
        |  if (videoInfo.kind === "video") {
        |    if (p.bvid) return `https://www.bilibili.com/video/${p.bvid}?p=${p.page}`;
        |    if (p.aid) return `https://www.bilibili.com/video/av${p.aid}?p=${p.page}`;
        |  }
        |  return p.playUrl;
        |}
        |
        |const startIdx = Math.max(0, pages.findIndex(p => p.page === selectedPart.page));
        |const currentUrls = autoNext ? pages.slice(startIdx).map(directPartUrl) : [directPartUrl(selectedPart)];
        |const seasonEps = videoInfo.seasonEpisodes || [];
        |const seasonUrls = [];
        |if (autoNext && includeSeason && seasonEps.length > 0) {
        |  const curIdx = seasonEps.findIndex(e => e.current);
        |  if (curIdx >= 0) {
        |    for (const ep of seasonEps.slice(curIdx + 1)) {
        |      const cnt = Math.max(1, Number(ep.pageCount || 1));
        |      for (let pg = 1; pg <= cnt; pg++) {
        |        if (ep.bvid) seasonUrls.push(`https://www.bilibili.com/video/${ep.bvid}?p=${pg}`);
        |        else if (ep.aid) seasonUrls.push(`https://www.bilibili.com/video/av${ep.aid}?p=${pg}`);
        |        else seasonUrls.push(ep.playUrl);
        |      }
        |    }
        |  }
        |}
        |const queuedUrls = [...currentUrls, ...seasonUrls].slice(0, 256);
        |
        |const mpvReq = {
        |  name: mpvName,
        |  items: queuedUrls.map(url => ({ url })),
        |  append: false,
        |  video,
        |};
        |if (effectiveStartSec > 0) mpvReq.startSec = effectiveStartSec;
        |if (args.volume != null) mpvReq.volume = Number(args.volume);
        |if (args.speed != null) mpvReq.speed = Number(args.speed);
        |
        |const mpvStatus = (await tools.mpv.play(mpvReq)).body;
        |const windowClass = mpvStatus.windowClass || (video ? `groot-mpv-${mpvName}` : null);
        |let presented = false;
        |if (video && present && windowClass) {
        |  const pRes = await tools.sway.present({ target: windowClass, mode: "fullscreen", replaceStage: true });
        |  presented = Array.isArray(pRes.body.presentedConIds) && pRes.body.presentedConIds.length > 0;
        |}
        |
        |return {
        |  kind: videoInfo.kind,
        |  title: videoInfo.title,
        |  partTitle: selectedPart.title,
        |  bvid: selectedPart.bvid || videoInfo.bvid || null,
        |  aid: selectedPart.aid || videoInfo.aid || null,
        |  seasonId: videoInfo.seasonId || null,
        |  epId: selectedPart.epId || videoInfo.epId || null,
        |  ugcSeasonId: videoInfo.ugcSeasonId || null,
        |  ugcSeasonTitle: videoInfo.ugcSeasonTitle || null,
        |  selectedPage: selectedPart.page,
        |  totalPages: pages.length,
        |  resumedFromHistory,
        |  startSec: effectiveStartSec,
        |  currentUrl: queuedUrls[0],
        |  queuedCount: queuedUrls.length,
        |  mpvName,
        |  windowClass,
        |  presented,
        |  matchedQuery,
        |  matchedConfidence,
        |  decisionModel,
        |};""".stripMargin,
      exposeOn = Vector("cli", "codemode", "graaljs"),
      cpu = "5s",
      timeout = "60s",
      updatedAt = ts
    )

  private def mgtvPlay(ts: String): StoredCommandDef = StoredCommandDef(
    id = MgtvPlayId,
    enabled = true,
    builtin = true,
    modified = false,
    description =
      "Play a Mango TV (芒果TV) variety show, drama or movie on groot.mpv (via domestic direct HLS m3u8 up to 1080P) either by explicit id (vid / cid:<id> / mgtv.com URL) OR one-click search query (judged by groot.decide)",
    params = Vector(
      CommandParamSpec("id", CommandParamType.string, "Episode vid, 'cid:<collectionId>', episode URL (/b/<cid>/<vid>.html) or show URL (/h/<cid>.html) (mutually exclusive with query)", minLength = Some(3), maxLength = Some(512)),
      CommandParamSpec("query", CommandParamType.string, "One-click search keyword judged by groot.decide to pick and play the best Mango TV show, drama or movie (mutually exclusive with id)", minLength = Some(1), maxLength = Some(128)),
      CommandParamSpec("model", CommandParamType.string, "Optional decision model override when query is used", minLength = Some(1)),
      CommandParamSpec("episode", CommandParamType.integer, "Optional 1-based episode index in the show's episode list; overrides URL vid and saved watch history", minimum = Some(1)),
      CommandParamSpec("startSec", CommandParamType.number, "Optional start timestamp in seconds; overrides saved watch history", minimum = Some(0)),
      CommandParamSpec("resume", CommandParamType.boolean, "Automatically resume from saved Mango TV cloud watch-history episode and timestamp when episode/startSec are omitted", default = Some(Json.True)),
      CommandParamSpec("autoNext", CommandParamType.boolean, "Automatically resolve and queue subsequent episodes into mpv playlist", default = Some(Json.True)),
      CommandParamSpec("queueCount", CommandParamType.integer, "Maximum episodes to resolve and queue into mpv when autoNext=true", default = Some(Json.fromInt(5)), minimum = Some(1), maximum = Some(20)),
      CommandParamSpec("quality", CommandParamType.string, "Preferred video quality ceiling: sd (480P), hd (576P), qhd (720P) or fhd (1080P)", enumValues = Vector("sd", "hd", "qhd", "fhd")),
      CommandParamSpec("mpvName", CommandParamType.string, "Target groot.mpv instance name ('cast' is reserved for mobile casting)", default = Some(Json.fromString("main")), pattern = Some(NamePattern)),
      CommandParamSpec("video", CommandParamType.boolean, "Enable video window output (false runs headless background audio)", default = Some(Json.True)),
      CommandParamSpec("volume", CommandParamType.integer, "Optional initial mpv volume (0..150)", minimum = Some(0), maximum = Some(150)),
      CommandParamSpec("speed", CommandParamType.number, "Optional playback speed multiplier (0.25..4.0)", minimum = Some(0.25), maximum = Some(4.0)),
      CommandParamSpec("present", CommandParamType.boolean, "Automatically present groot-mpv-<mpvName> fullscreen onto Sway stage when video=true", default = Some(Json.True))
    ),
    code =
      """const rawId = typeof args.id === "string" ? args.id.trim() : "";
        |const rawQuery = typeof args.query === "string" ? args.query.trim() : "";
        |if ((rawId.length > 0) === (rawQuery.length > 0)) {
        |  throw new Error("[400:invalid_mgtv] Provide either id (vid / cid:<id> / mgtv.com URL) OR query (search keyword), not both");
        |}
        |const mpvName = typeof args.mpvName === "string" && args.mpvName.trim() ? args.mpvName.trim() : "main";
        |if (mpvName === "cast") {
        |  throw new Error("[400:invalid_mgtv] mpvName 'cast' is reserved for mobile casting; use 'main' or another name");
        |}
        |const resume = args.resume !== false;
        |const autoNext = args.autoNext !== false;
        |const queueCount = Math.min(20, Math.max(1, Number(args.queueCount || 5)));
        |const video = args.video !== false;
        |const present = args.present !== false;
        |
        |const CLIP_KW = ["预告", "花絮", "看点", "纯享", "混剪", "速看", "解说", "宣传片", "MV", "特辑"];
        |
        |let targetId = rawId;
        |let matchedQuery = null;
        |let matchedConfidence = null;
        |let decisionModel = null;
        |
        |if (!targetId) {
        |  const searchRes = (await tools.mgtv.search({ keyword: rawQuery, page: 1, limit: 15 })).body;
        |  const items = searchRes.items || [];
        |  if (items.length === 0) {
        |    throw new Error(`[404:mgtv_not_found] No Mango TV search results found for '${rawQuery}'`);
        |  }
        |  const seen = new Set();
        |  const options = [];
        |  for (const item of items) {
        |    const isFullWork = item.kind === "program" || item.kind === "serial" || item.kind === "movie" || item.kind === "cartoon" || item.kind === "documentary";
        |    const tid = (isFullWork && item.cid) ? `cid:${item.cid}` : (item.vid ? `vid:${item.vid}` : (item.cid ? `cid:${item.cid}` : item.playUrl));
        |    if (!tid || seen.has(tid) || seen.size >= 18) continue;
        |    seen.add(tid);
        |    let tag = "单条视频";
        |    if (item.kind === "program") tag = "官方综艺正片";
        |    else if (item.kind === "serial") tag = "官方电视剧正片";
        |    else if (item.kind === "movie") tag = "官方电影正片";
        |    else if (CLIP_KW.some(k => (item.title || "").includes(k))) tag = "短片·预告花絮";
        |    const parts = [`[${tag}] 《${item.title}》`];
        |    if (item.year) parts.push(`年份:${item.year}`);
        |    if (item.category) parts.push(`类型:${item.category}`);
        |    if (item.updateInfo) parts.push(`进度:${item.updateInfo}`);
        |    if (item.episodeCount) parts.push(`集数:${item.episodeCount}`);
        |    if (item.score) parts.push(`评分:${item.score}`);
        |    if (item.vipBadge) parts.push(`角标:${item.vipBadge}`);
        |    if (item.subtitle) parts.push(`信息:${item.subtitle}`);
        |    options.push({ id: tid, label: parts.join(" | ") });
        |  }
        |  if (options.length === 0) {
        |    throw new Error(`[404:mgtv_not_found] No playable Mango TV candidates found for '${rawQuery}'`);
        |  }
        |  const decReq = {
        |    question: "选出最匹配用户搜索词的芒果TV官方原版完整正片合集或电影（若用户指定了季数/年份则严格匹配对应季，未指定季数时优先最新主季或原版第一季；绝不选预告、花絮、MV、特辑等短片，若无匹配正片则选 0）。",
        |    context: `用户搜索词：${rawQuery}`,
        |    options,
        |    allowNone: true,
        |    minConfidence: 0.2,
        |  };
        |  if (typeof args.model === "string" && args.model.trim()) decReq.model = args.model.trim();
        |  const decision = (await tools.decide.choice(decReq)).body;
        |  if (!decision.selectedId) {
        |    throw new Error(`[404:mgtv_not_found] No Mango TV show matched '${rawQuery}' with sufficient confidence`);
        |  }
        |  targetId = decision.selectedId;
        |  matchedQuery = rawQuery;
        |  matchedConfidence = decision.confidence;
        |  decisionModel = decision.model;
        |}
        |
        |const videoInfo = (await tools.mgtv.video({ id: targetId, includeExtras: false })).body;
        |const episodes = (videoInfo.episodes && videoInfo.episodes.length > 0) ? videoInfo.episodes : [{
        |  index: 1,
        |  vid: videoInfo.vid,
        |  cid: videoInfo.cid || null,
        |  title: videoInfo.videoTitle || videoInfo.title,
        |  durationSec: videoInfo.durationSec || 0,
        |  vipRequired: Boolean(videoInfo.vipRequired),
        |  playUrl: videoInfo.playUrl,
        |}];
        |
        |function unfinishedHistorySec(ep) {
        |  const sec = Number(videoInfo.progressSec || 0);
        |  if (sec > 0 && ((ep.durationSec || 0) <= 30 || sec < ep.durationSec - 15)) return sec;
        |  return null;
        |}
        |
        |let selectedEp = episodes[0];
        |let effectiveStartSec = 0;
        |let resumedFromHistory = false;
        |
        |if (args.episode != null) {
        |  const reqIdx = Number(args.episode);
        |  const found = episodes.find(e => e.index === reqIdx) || episodes[reqIdx - 1];
        |  if (!found) {
        |    throw new Error(`[400:invalid_mgtv] Requested episode ${reqIdx} is out of range (1..${episodes.length})`);
        |  }
        |  selectedEp = found;
        |  if (args.startSec != null) {
        |    effectiveStartSec = Number(args.startSec);
        |  } else if (resume && videoInfo.lastPlayVid === found.vid) {
        |    const h = unfinishedHistorySec(found);
        |    if (h != null) { effectiveStartSec = h; resumedFromHistory = true; }
        |  }
        |} else if (videoInfo.requestedVid) {
        |  const byVid = episodes.find(e => e.vid === videoInfo.requestedVid);
        |  if (byVid) selectedEp = byVid;
        |  if (args.startSec != null) {
        |    effectiveStartSec = Number(args.startSec);
        |  } else if (resume && videoInfo.lastPlayVid === selectedEp.vid) {
        |    const h = unfinishedHistorySec(selectedEp);
        |    if (h != null) { effectiveStartSec = h; resumedFromHistory = true; }
        |  }
        |} else if (args.startSec != null) {
        |  effectiveStartSec = Number(args.startSec);
        |} else if (resume && videoInfo.lastPlayVid) {
        |  const histEp = episodes.find(e => e.vid === videoInfo.lastPlayVid);
        |  if (histEp) {
        |    const prog = Number(videoInfo.progressSec || 0);
        |    const finished = (histEp.durationSec || 0) > 30 && prog >= histEp.durationSec - 15;
        |    if (finished) {
        |      const idx = episodes.findIndex(e => e.vid === histEp.vid);
        |      if (autoNext && idx >= 0 && idx + 1 < episodes.length) {
        |        selectedEp = episodes[idx + 1];
        |        resumedFromHistory = true;
        |      }
        |    } else if (prog > 0) {
        |      selectedEp = histEp;
        |      effectiveStartSec = prog;
        |      resumedFromHistory = true;
        |    } else {
        |      selectedEp = histEp;
        |      resumedFromHistory = histEp.index > 1;
        |    }
        |  }
        |}
        |
        |const startIdx = Math.max(0, episodes.findIndex(e => e.vid === selectedEp.vid));
        |const queuedEps = autoNext ? episodes.slice(startIdx, startIdx + queueCount) : [selectedEp];
        |const streamArgs = { ids: queuedEps.map(e => e.vid) };
        |if (typeof args.quality === "string" && args.quality) streamArgs.quality = args.quality;
        |const streamRes = (await tools.mgtv.stream(streamArgs)).body;
        |const streams = streamRes.streams || [];
        |if (streams.length === 0) {
        |  throw new Error(`[422:mgtv_not_playable] None of the selected Mango TV episodes returned a playable HLS stream`);
        |}
        |
        |const mpvReq = {
        |  name: mpvName,
        |  items: streams.map(s => ({
        |    url: s.url,
        |    title: s.title,
        |    ytdl: false,
        |  })),
        |  append: false,
        |  video,
        |  headers: { Referer: streamRes.referer || "https://www.mgtv.com/" },
        |};
        |if (effectiveStartSec > 0) mpvReq.startSec = effectiveStartSec;
        |if (args.volume != null) mpvReq.volume = Number(args.volume);
        |if (args.speed != null) mpvReq.speed = Number(args.speed);
        |if (streams[0].subtitles && streams[0].subtitles.length > 0 && streams[0].subtitles[0].url) {
        |  mpvReq.subFile = streams[0].subtitles[0].url;
        |}
        |
        |const mpvStatus = (await tools.mpv.play(mpvReq)).body;
        |const windowClass = mpvStatus.windowClass || (video ? `groot-mpv-${mpvName}` : null);
        |let presented = false;
        |if (video && present && windowClass) {
        |  const pRes = await tools.sway.present({ target: windowClass, mode: "fullscreen", replaceStage: true });
        |  presented = Array.isArray(pRes.body.presentedConIds) && pRes.body.presentedConIds.length > 0;
        |}
        |
        |return {
        |  cid: videoInfo.cid || streams[0].cid || null,
        |  vid: streams[0].vid,
        |  title: videoInfo.title,
        |  episodeTitle: streams[0].title,
        |  selectedEpisode: selectedEp.index,
        |  totalEpisodes: episodes.length,
        |  quality: streams[0].quality,
        |  qualityLabel: streams[0].qualityLabel,
        |  resumedFromHistory,
        |  startSec: effectiveStartSec,
        |  queuedCount: streams.length,
        |  mpvName,
        |  windowClass,
        |  presented,
        |  matchedQuery,
        |  matchedConfidence,
        |  decisionModel,
        |};""".stripMargin,
    exposeOn = Vector("cli", "codemode", "graaljs"),
    cpu = "5s",
    timeout = "60s",
    updatedAt = ts
  )

  private def qishuiPlay(ts: String): StoredCommandDef = StoredCommandDef(
    id = QishuiPlayId,
    enabled = true,
    builtin = true,
    modified = false,
    description =
      "Play Qishui Music on groot.mpv (headless background audio by default, native CENC decryption up to 24-bit Lossless FLAC) via one orthogonal target: track, playlist ('liked'/'recent'/ID/URL), query (judged by groot.decide), or feed ('default', sceneId, or scene name)",
    params = Vector(
      CommandParamSpec("track", CommandParamType.string, "Single Qishui track ID or track share URL (mutually exclusive with playlist, query and feed)", minLength = Some(3), maxLength = Some(512)),
      CommandParamSpec("playlist", CommandParamType.string, "Qishui playlist ID, playlist share URL, 'liked' ('我的喜欢'), or 'recent' (最近播放) (mutually exclusive with track, query and feed)", minLength = Some(3), maxLength = Some(512)),
      CommandParamSpec("query", CommandParamType.string, "One-click song search keyword judged by groot.decide (mutually exclusive with track, playlist and feed)", minLength = Some(1), maxLength = Some(128)),
      CommandParamSpec("feed", CommandParamType.string, "Recommendation radio mode: 'default' (personalized FM), numeric sceneId (e.g. '34'), or scene name from qishui.modes (e.g. '专注模式', '摸鱼', '驾车', '助眠模式')", minLength = Some(1), maxLength = Some(64)),
      CommandParamSpec("model", CommandParamType.string, "Optional decision model override when query is used", minLength = Some(1)),
      CommandParamSpec("quality", CommandParamType.string, "Preferred audio quality ceiling: standard, high, lossless or hires", enumValues = Vector("standard", "high", "lossless", "hires")),
      CommandParamSpec("count", CommandParamType.integer, "Maximum tracks to queue when playing a playlist or feed", default = Some(Json.fromInt(15)), minimum = Some(1), maximum = Some(50)),
      CommandParamSpec("append", CommandParamType.boolean, "Append to existing mpv queue instead of replacing current playback", default = Some(Json.False)),
      CommandParamSpec("mpvName", CommandParamType.string, "Target groot.mpv instance name (defaults to 'music')", default = Some(Json.fromString("music")), pattern = Some(NamePattern)),
      CommandParamSpec("video", CommandParamType.boolean, "Create mpv video window (defaults to false for headless background music)", default = Some(Json.False)),
      CommandParamSpec("volume", CommandParamType.integer, "Optional initial mpv volume (0..150)", minimum = Some(0), maximum = Some(150)),
      CommandParamSpec("loop", CommandParamType.string, "Optional mpv loop mode: none, track or playlist", enumValues = Vector("none", "track", "playlist"))
    ),
    code =
      """const rawTrack = typeof args.track === "string" ? args.track.trim() : "";
        |const rawPlaylist = typeof args.playlist === "string" ? args.playlist.trim() : "";
        |const rawQuery = typeof args.query === "string" ? args.query.trim() : "";
        |const rawFeed = typeof args.feed === "string" ? args.feed.trim() : "";
        |const sourceCount = (rawTrack ? 1 : 0) + (rawPlaylist ? 1 : 0) + (rawQuery ? 1 : 0) + (rawFeed ? 1 : 0);
        |if (sourceCount !== 1) {
        |  throw new Error("[400:invalid_qishui] Provide exactly one playback target among track, playlist, query, or feed");
        |}
        |const mpvName = typeof args.mpvName === "string" && args.mpvName.trim() ? args.mpvName.trim() : "music";
        |if (mpvName === "cast") {
        |  throw new Error("[400:invalid_qishui] mpvName 'cast' is reserved for mobile wireless casting");
        |}
        |const count = Math.min(50, Math.max(1, Number(args.count || 15)));
        |const append = args.append === true;
        |const video = args.video === true;
        |
        |function isLikedAlias(s) {
        |  const l = s.toLowerCase();
        |  return l === "liked" || l === "qishui-liked" || l === "favorite" || l === "favorites";
        |}
        |function extractPlaylistUrlId(s) {
        |  const m = s.match(/(?:\?|&)playlist_id=(\d{5,30})(?:[&#]|$)/) || s.match(/\/(?:playlist|list)\/(\d{5,30})(?:[/?#]|$)/);
        |  return m ? m[1] : null;
        |}
        |function formatArtists(list) {
        |  return Array.isArray(list) ? list.map(a => a && a.name).filter(Boolean).join(" / ") : "";
        |}
        |
        |let sourceLabel = "";
        |let trackIds = [];
        |let matchedQuery = null;
        |let matchedConfidence = null;
        |let decisionModel = null;
        |
        |if (rawFeed) {
        |  const fArgs = { limit: Math.min(count, 30), reset: false };
        |  const lowerFeed = rawFeed.toLowerCase();
        |  if (lowerFeed === "default" || lowerFeed === "fm" || lowerFeed === "recommend") {
        |    sourceLabel = "feed:default";
        |  } else if (/^\d+$/.test(rawFeed)) {
        |    const sid = Number(rawFeed);
        |    fArgs.sceneId = sid;
        |    sourceLabel = `feed:${sid}`;
        |  } else {
        |    const modes = (await tools.qishui.modes({})).body || [];
        |    const matched = modes.find(m => m && typeof m.name === "string" && m.name.toLowerCase() === lowerFeed)
        |      || modes.find(m => m && typeof m.name === "string" && m.name.toLowerCase().includes(lowerFeed));
        |    if (!matched) {
        |      throw new Error(`[400:invalid_qishui] Unknown Qishui feed mode '${rawFeed}'; pass 'default', a numeric sceneId, or a scene name from qishui.modes`);
        |    }
        |    fArgs.sceneId = Number(matched.id);
        |    sourceLabel = `feed:${matched.id}:${matched.name}`;
        |  }
        |  const res = (await tools.qishui.feed(fArgs)).body;
        |  trackIds = (res.tracks || []).slice(0, count).map(t => t.id);
        |} else if (rawPlaylist) {
        |  const lowerPl = rawPlaylist.toLowerCase();
        |  if (isLikedAlias(rawPlaylist)) {
        |    const res = (await tools.qishui.playlist({ id: "liked", limit: count, offset: 0 })).body;
        |    sourceLabel = "playlist:liked";
        |    trackIds = (res.tracks || []).slice(0, count).map(t => t.id);
        |  } else if (lowerPl === "recent") {
        |    const res = (await tools.qishui.recent({ limit: count, offset: 0 })).body;
        |    sourceLabel = "playlist:recent";
        |    trackIds = (res.tracks || []).slice(0, count).map(t => t.id);
        |  } else {
        |    const plTarget = lowerPl.startsWith("playlist:") ? rawPlaylist.slice(9).trim() : rawPlaylist;
        |    const res = (await tools.qishui.playlist({ id: plTarget, limit: count, offset: 0 })).body;
        |    sourceLabel = `playlist:${(res.playlist && res.playlist.id) || plTarget}`;
        |    trackIds = (res.tracks || []).slice(0, count).map(t => t.id);
        |  }
        |} else if (rawTrack) {
        |  const lowerTr = rawTrack.toLowerCase();
        |  if (isLikedAlias(rawTrack) || lowerTr === "recent" || lowerTr.startsWith("playlist:") || extractPlaylistUrlId(rawTrack)) {
        |    throw new Error("[400:invalid_qishui] 'track' only accepts a single song ID or track share URL; pass playlist targets ('liked', 'recent', or playlist ID/URL) via 'playlist'");
        |  }
        |  sourceLabel = `track:${rawTrack}`;
        |  trackIds = [rawTrack];
        |} else {
        |  const searchRes = (await tools.qishui.search({ keyword: rawQuery, kind: "track", limit: 15, offset: 0 })).body;
        |  const tracks = searchRes.tracks || [];
        |  if (tracks.length === 0) {
        |    throw new Error(`[404:qishui_not_found] No Qishui songs found for '${rawQuery}'`);
        |  }
        |  const seen = new Set();
        |  const options = [];
        |  for (const item of tracks) {
        |    if (seen.has(item.id)) continue;
        |    seen.add(item.id);
        |    let playTag = "歌曲";
        |    if (item.playable === "full") {
        |      const quals = item.qualities || [];
        |      playTag = quals.includes("lossless") || quals.includes("hires") ? "完整可播·无损FLAC" : "完整可播·高音质";
        |    } else if (item.playable === "preview") {
        |      playTag = "仅试听片段";
        |    } else if (item.vipRequired) {
        |      playTag = "需VIP";
        |    }
        |    const dur = Math.floor(Number(item.durationSec || 0));
        |    const parts = [`[${playTag}] 《${item.name}》`];
        |    const artistText = formatArtists(item.artists);
        |    if (artistText) parts.push(`歌手:${artistText}`);
        |    if (item.album) parts.push(`专辑:${item.album}`);
        |    parts.push(`时长:${Math.floor(dur / 60)}分${dur % 60}秒`);
        |    if (item.collectedCount != null) parts.push(`收藏:${item.collectedCount}`);
        |    if (item.commentCount != null) parts.push(`评论:${item.commentCount}`);
        |    options.push({ id: item.id, label: parts.join(" | ") });
        |  }
        |  const decReq = {
        |    question: "选出最匹配用户搜歌关键词的歌曲：优先原唱官方完整可播版本（收藏与评论数高、时长正常），绝不选仅几十秒的试听残片或无关翻唱/DJ改版（除非用户明确搜翻唱/DJ）；若无匹配歌曲则选 0。",
        |    context: `用户搜歌关键词：${rawQuery}`,
        |    options,
        |    allowNone: true,
        |    minConfidence: 0.15,
        |  };
        |  if (typeof args.model === "string" && args.model.trim()) decReq.model = args.model.trim();
        |  const decision = (await tools.decide.choice(decReq)).body;
        |  if (!decision.selectedId) {
        |    throw new Error(`[404:qishui_not_found] No Qishui song matched '${rawQuery}' with sufficient confidence`);
        |  }
        |  sourceLabel = `query:${rawQuery}`;
        |  trackIds = [decision.selectedId];
        |  matchedQuery = rawQuery;
        |  matchedConfidence = decision.confidence;
        |  decisionModel = decision.model;
        |}
        |
        |if (trackIds.length === 0) {
        |  throw new Error(`[404:qishui_not_found] No Qishui tracks found for ${sourceLabel}`);
        |}
        |const streamArgs = { ids: trackIds };
        |if (typeof args.quality === "string" && args.quality) streamArgs.quality = args.quality;
        |const streamRes = (await tools.qishui.stream(streamArgs)).body;
        |const streams = streamRes.streams || [];
        |if (streams.length === 0) {
        |  throw new Error(`[422:qishui_not_playable] None of the selected Qishui tracks (${sourceLabel}) returned a playable audio stream`);
        |}
        |if (sourceLabel.startsWith("track:")) {
        |  sourceLabel = `track:${streams[0].id}`;
        |}
        |
        |const mpvReq = {
        |  name: mpvName,
        |  items: streams.map(s => {
        |    const artistText = formatArtists(s.artists);
        |    return {
        |      url: s.url,
        |      title: artistText ? `${s.name} - ${artistText}` : s.name,
        |      decryptionKey: s.decryptionKey || null,
        |      ytdl: false,
        |    };
        |  }),
        |  append,
        |  video,
        |};
        |if (args.volume != null) mpvReq.volume = Number(args.volume);
        |if (typeof args.loop === "string" && args.loop) mpvReq.loop = args.loop;
        |await tools.mpv.play(mpvReq);
        |
        |const queued = streams.map(s => ({
        |  id: s.id,
        |  name: s.name,
        |  artists: s.artists || [],
        |  quality: s.quality,
        |  bitrateKbps: s.bitrateKbps,
        |  codec: s.codec,
        |  encrypted: s.encrypted,
        |  previewOnly: s.previewOnly,
        |}));
        |return {
        |  source: sourceLabel,
        |  mpvName,
        |  video,
        |  append,
        |  queuedCount: queued.length,
        |  nowPlaying: queued[0],
        |  tracks: queued,
        |  matchedQuery,
        |  matchedConfidence,
        |  decisionModel,
        |};""".stripMargin,
    exposeOn = Vector("cli", "codemode", "graaljs"),
    cpu = "5s",
    timeout = "60s",
    updatedAt = ts
  )
