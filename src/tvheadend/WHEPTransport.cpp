/*
 *  WHEP (WebRTC-HTTP egress) client transport for tvheadend live TV.
 *
 *  SPDX-License-Identifier: GPL-2.0-or-later
 */

#include "WHEPTransport.h"

#include <algorithm>
#include <cerrno>
#include <cinttypes>
#include <cstdio>
#include <cstring>
#include <deque>
#include <set>
#include <tuple>

#include <arpa/inet.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <unistd.h>

#include <openssl/evp.h>
#include <rtc/rtc.hpp>

namespace tvheadend
{
namespace whep
{

namespace
{
constexpr int LOG_ERR = 0, LOG_WARN = 1, LOG_INFO = 2, LOG_DBG = 3;

// ---------------------------------------------------------------- JSON (control channel)

} // namespace

struct Json
{
  enum Type { Null, Bool, Num, Str, Arr, Obj } type = Null;
  bool b = false;
  double n = 0;
  std::string s;
  std::vector<Json> a;
  std::vector<std::pair<std::string, Json>> o;

  const Json* Get(const std::string& k) const
  {
    for (const auto& kv : o)
      if (kv.first == k)
        return &kv.second;
    return nullptr;
  }
  std::string Str_(const std::string& k, const std::string& def = "") const
  {
    const Json* j = Get(k);
    return j && j->type == Str ? j->s : def;
  }
  bool Bool_(const std::string& k, bool def = false) const
  {
    const Json* j = Get(k);
    return j && j->type == Bool ? j->b : def;
  }
  double Num_(const std::string& k, double def = 0) const
  {
    const Json* j = Get(k);
    return j && j->type == Num ? j->n : def;
  }
};

namespace
{

struct JsonParser
{
  const std::string& t;
  size_t p = 0;
  explicit JsonParser(const std::string& s) : t(s) {}
  void Ws()
  {
    while (p < t.size() && (t[p] == ' ' || t[p] == '\t' || t[p] == '\n' || t[p] == '\r'))
      p++;
  }
  bool Lit(const char* l)
  {
    size_t n = strlen(l);
    if (t.compare(p, n, l) == 0)
    {
      p += n;
      return true;
    }
    return false;
  }
  bool ParseString(std::string& out)
  {
    if (p >= t.size() || t[p] != '"')
      return false;
    p++;
    out.clear();
    while (p < t.size() && t[p] != '"')
    {
      char c = t[p++];
      if (c == '\\' && p < t.size())
      {
        char e = t[p++];
        switch (e)
        {
          case 'n': out += '\n'; break;
          case 't': out += '\t'; break;
          case 'r': out += '\r'; break;
          case 'b': out += '\b'; break;
          case 'f': out += '\f'; break;
          case 'u':
          {
            if (p + 4 > t.size())
              return false;
            unsigned cp = static_cast<unsigned>(strtoul(t.substr(p, 4).c_str(), nullptr, 16));
            p += 4;
            if (cp < 0x80)
              out += static_cast<char>(cp);
            else if (cp < 0x800)
            {
              out += static_cast<char>(0xC0 | (cp >> 6));
              out += static_cast<char>(0x80 | (cp & 0x3F));
            }
            else
            {
              out += static_cast<char>(0xE0 | (cp >> 12));
              out += static_cast<char>(0x80 | ((cp >> 6) & 0x3F));
              out += static_cast<char>(0x80 | (cp & 0x3F));
            }
            break;
          }
          default: out += e;
        }
      }
      else
        out += c;
    }
    if (p >= t.size())
      return false;
    p++;
    return true;
  }
  bool Value(Json& j, int depth = 0)
  {
    if (depth > 16)
      return false;
    Ws();
    if (p >= t.size())
      return false;
    char c = t[p];
    if (c == '{')
    {
      p++;
      j.type = Json::Obj;
      Ws();
      if (p < t.size() && t[p] == '}')
      {
        p++;
        return true;
      }
      for (;;)
      {
        Ws();
        std::string k;
        if (!ParseString(k))
          return false;
        Ws();
        if (p >= t.size() || t[p++] != ':')
          return false;
        Json v;
        if (!Value(v, depth + 1))
          return false;
        j.o.emplace_back(std::move(k), std::move(v));
        Ws();
        if (p >= t.size())
          return false;
        if (t[p] == ',')
        {
          p++;
          continue;
        }
        if (t[p] == '}')
        {
          p++;
          return true;
        }
        return false;
      }
    }
    if (c == '[')
    {
      p++;
      j.type = Json::Arr;
      Ws();
      if (p < t.size() && t[p] == ']')
      {
        p++;
        return true;
      }
      for (;;)
      {
        Json v;
        if (!Value(v, depth + 1))
          return false;
        j.a.push_back(std::move(v));
        Ws();
        if (p >= t.size())
          return false;
        if (t[p] == ',')
        {
          p++;
          continue;
        }
        if (t[p] == ']')
        {
          p++;
          return true;
        }
        return false;
      }
    }
    if (c == '"')
    {
      j.type = Json::Str;
      return ParseString(j.s);
    }
    if (Lit("true"))
    {
      j.type = Json::Bool;
      j.b = true;
      return true;
    }
    if (Lit("false"))
    {
      j.type = Json::Bool;
      return true;
    }
    if (Lit("null"))
      return true;
    char* end = nullptr;
    j.n = strtod(t.c_str() + p, &end);
    if (end == t.c_str() + p)
      return false;
    j.type = Json::Num;
    p = static_cast<size_t>(end - t.c_str());
    return true;
  }
};

bool ParseJson(const std::string& s, Json& out)
{
  JsonParser jp(s);
  out = Json();
  return jp.Value(out);
}

std::string JsonEscape(const std::string& s)
{
  std::string o = "\"";
  for (unsigned char c : s)
  {
    if (c == '"' || c == '\\')
    {
      o += '\\';
      o += static_cast<char>(c);
    }
    else if (c < 0x20)
    {
      char b[8];
      snprintf(b, sizeof(b), "\\u%04x", c);
      o += b;
    }
    else
      o += static_cast<char>(c);
  }
  return o + "\"";
}

// ---------------------------------------------------------------- crypto helpers

std::string Md5Hex(const std::string& in)
{
  unsigned char md[EVP_MAX_MD_SIZE];
  unsigned int mdl = 0;
  EVP_Digest(in.data(), in.size(), md, &mdl, EVP_md5(), nullptr);
  static const char hex[] = "0123456789abcdef";
  std::string o;
  for (unsigned i = 0; i < mdl; i++)
  {
    o += hex[md[i] >> 4];
    o += hex[md[i] & 15];
  }
  return o;
}

std::string Base64(const std::string& in)
{
  static const char tbl[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  std::string o;
  size_t i = 0;
  while (i + 2 < in.size())
  {
    uint32_t v = (static_cast<uint8_t>(in[i]) << 16) | (static_cast<uint8_t>(in[i + 1]) << 8) |
                 static_cast<uint8_t>(in[i + 2]);
    o += tbl[v >> 18];
    o += tbl[(v >> 12) & 63];
    o += tbl[(v >> 6) & 63];
    o += tbl[v & 63];
    i += 3;
  }
  if (i + 1 == in.size())
  {
    uint32_t v = static_cast<uint8_t>(in[i]) << 16;
    o += tbl[v >> 18];
    o += tbl[(v >> 12) & 63];
    o += "==";
  }
  else if (i + 2 == in.size())
  {
    uint32_t v = (static_cast<uint8_t>(in[i]) << 16) | (static_cast<uint8_t>(in[i + 1]) << 8);
    o += tbl[v >> 18];
    o += tbl[(v >> 12) & 63];
    o += tbl[(v >> 6) & 63];
    o += '=';
  }
  return o;
}

std::string DigestResponse(const std::string& user, const std::string& pass, const std::string& realm,
                           const std::string& nonce, const std::string& method, const std::string& uri,
                           const std::string& qop, const std::string& nc, const std::string& cnonce)
{
  std::string ha1 = Md5Hex(user + ":" + realm + ":" + pass);
  std::string ha2 = Md5Hex(method + ":" + uri);
  if (qop.empty())
    return Md5Hex(ha1 + ":" + nonce + ":" + ha2);
  return Md5Hex(ha1 + ":" + nonce + ":" + nc + ":" + cnonce + ":" + qop + ":" + ha2);
}

// parse key=value, key="value" pairs of an auth challenge
std::map<std::string, std::string> ParseAuthParams(const std::string& s)
{
  std::map<std::string, std::string> m;
  size_t p = 0;
  while (p < s.size())
  {
    while (p < s.size() && (s[p] == ' ' || s[p] == ','))
      p++;
    size_t eq = s.find('=', p);
    if (eq == std::string::npos)
      break;
    std::string k = s.substr(p, eq - p);
    std::transform(k.begin(), k.end(), k.begin(), [](unsigned char c) { return std::tolower(c); });
    p = eq + 1;
    std::string v;
    if (p < s.size() && s[p] == '"')
    {
      p++;
      while (p < s.size() && s[p] != '"')
      {
        if (s[p] == '\\' && p + 1 < s.size())
          p++;
        v += s[p++];
      }
      p++;
    }
    else
    {
      while (p < s.size() && s[p] != ',')
        v += s[p++];
    }
    m[k] = v;
  }
  return m;
}

std::string Lower(std::string s)
{
  std::transform(s.begin(), s.end(), s.begin(), [](unsigned char c) { return std::tolower(c); });
  return s;
}

// ---------------------------------------------------------------- H.264 helpers

struct BitReader
{
  std::vector<uint8_t> d; // unescaped
  size_t pos = 0; // bit position
  BitReader(const uint8_t* p, size_t n)
  {
    d.reserve(n);
    int zeros = 0;
    for (size_t i = 0; i < n; i++)
    {
      if (zeros >= 2 && p[i] == 3)
      {
        zeros = 0;
        continue;
      }
      zeros = p[i] == 0 ? zeros + 1 : 0;
      d.push_back(p[i]);
    }
  }
  bool Eof() const { return pos >= d.size() * 8; }
  uint32_t U1()
  {
    if (Eof())
      return 0;
    uint32_t v = (d[pos >> 3] >> (7 - (pos & 7))) & 1;
    pos++;
    return v;
  }
  uint32_t U(int n)
  {
    uint32_t v = 0;
    while (n-- > 0)
      v = (v << 1) | U1();
    return v;
  }
  uint32_t Ue()
  {
    int z = 0;
    while (!Eof() && U1() == 0 && z < 32)
      z++;
    if (z == 0)
      return 0;
    return ((1u << z) - 1) + U(z);
  }
  int32_t Se()
  {
    uint32_t k = Ue();
    return (k & 1) ? static_cast<int32_t>((k + 1) / 2) : -static_cast<int32_t>(k / 2);
  }
};

bool ParseSps(const uint8_t* sps, size_t n, VideoInfo& vi)
{
  if (n < 4)
    return false;
  BitReader br(sps + 1, n - 1); // skip the NAL header
  int profile = static_cast<int>(br.U(8));
  br.U(8);
  int level = static_cast<int>(br.U(8));
  br.Ue(); // sps id
  uint32_t chroma = 1;
  switch (profile)
  {
    case 100: case 110: case 122: case 244: case 44: case 83: case 86: case 118: case 128:
    case 138: case 139: case 134: case 135:
    {
      chroma = br.Ue();
      if (chroma == 3)
        br.U1();
      br.Ue();
      br.Ue();
      br.U1();
      if (br.U1())
      {
        for (uint32_t i = 0; i < (chroma != 3 ? 8u : 12u); i++)
          if (br.U1())
          {
            int size = i < 6 ? 16 : 64, last = 8, next = 8;
            for (int j = 0; j < size; j++)
            {
              if (next != 0)
              {
                next = (last + br.Se() + 256) % 256;
              }
              last = next == 0 ? last : next;
            }
          }
      }
      break;
    }
    default: break;
  }
  br.Ue(); // log2_max_frame_num
  uint32_t poc = br.Ue();
  if (poc == 0)
    br.Ue();
  else if (poc == 1)
  {
    br.U1();
    br.Se();
    br.Se();
    uint32_t cnt = br.Ue();
    for (uint32_t i = 0; i < cnt && i < 256; i++)
      br.Se();
  }
  br.Ue(); // max_num_ref_frames
  br.U1();
  uint32_t wmb = br.Ue() + 1, hmu = br.Ue() + 1;
  uint32_t fmo = br.U1();
  if (!fmo)
    br.U1();
  br.U1();
  uint32_t cl = 0, cr = 0, ct = 0, cb = 0;
  if (br.U1())
  {
    cl = br.Ue();
    cr = br.Ue();
    ct = br.Ue();
    cb = br.Ue();
  }
  if (br.Eof() || wmb > 1000 || hmu > 1000)
    return false;
  // VUI: aspect ratio, timing
  vi.sarNum = vi.sarDen = vi.fpsNum = vi.fpsDen = 0;
  if (br.U1())
  {
    if (br.U1())
    {
      static const int sar[17][2] = {{0, 0},  {1, 1},   {12, 11}, {10, 11}, {16, 11}, {40, 33},
                                     {24, 11}, {20, 11}, {32, 11}, {80, 33}, {18, 11}, {15, 11},
                                     {64, 33}, {160, 99}, {4, 3},   {3, 2},   {2, 1}};
      uint32_t idc = br.U(8);
      if (idc == 255)
      {
        vi.sarNum = static_cast<int>(br.U(16));
        vi.sarDen = static_cast<int>(br.U(16));
      }
      else if (idc >= 1 && idc <= 16)
      {
        vi.sarNum = sar[idc][0];
        vi.sarDen = sar[idc][1];
      }
    }
    if (br.U1())
      br.U1(); // overscan
    if (br.U1())
    {
      br.U(4); // video_format, full range
      if (br.U1())
        br.U(24);
    }
    if (br.U1())
    {
      br.Ue();
      br.Ue();
    }
    if (br.U1())
    {
      uint32_t units = br.U(32), scale = br.U(32);
      if (!br.Eof() && units > 0 && scale > 0)
      {
        vi.fpsNum = static_cast<int>(scale);
        vi.fpsDen = static_cast<int>(units) * 2;
      }
    }
    if (br.Eof() || vi.sarNum <= 0 || vi.sarDen <= 0)
      vi.sarNum = vi.sarDen = 0;
  }
  uint32_t cux = (chroma == 1 || chroma == 2) ? 2 : 1;
  uint32_t cuy = (chroma == 1 ? 2 : 1) * (2 - fmo);
  vi.width = static_cast<int>(wmb * 16 - cux * (cl + cr));
  vi.height = static_cast<int>((2 - fmo) * hmu * 16 - cuy * (ct + cb));
  vi.profileIdc = profile;
  vi.levelIdc = level;
  return true;
}

// H.265 SPS (NAL with its 2 byte header): picture size
bool ParseHevcSps(const uint8_t* sps, size_t n, VideoInfo& vi)
{
  if (n < 16)
    return false;
  BitReader br(sps + 2, n - 2);
  br.U(4); // vps id
  uint32_t maxSub = br.U(3);
  br.U1(); // temporal id nesting
  // profile_tier_level(1, maxSub): general part is 88 bits, then the level
  vi.profileIdc = 0;
  br.U(2);
  br.U1();
  vi.profileIdc = static_cast<int>(br.U(5));
  br.U(32);
  br.U(16);
  br.U(16);
  br.U(16); // 4 flags + 43 reserved + 1: 48 bits in total after the 32 compat flags
  vi.levelIdc = static_cast<int>(br.U(8));
  uint32_t subProfile = 0, subLevel = 0;
  for (uint32_t i = 0; i < maxSub; i++)
  {
    subProfile |= br.U1() << i;
    subLevel |= br.U1() << i;
  }
  if (maxSub > 0)
    for (uint32_t i = maxSub; i < 8; i++)
      br.U(2);
  for (uint32_t i = 0; i < maxSub; i++)
  {
    if (subProfile & (1u << i))
    {
      br.U(32);
      br.U(32);
      br.U(24);
    }
    if (subLevel & (1u << i))
      br.U(8);
  }
  br.Ue(); // sps id
  uint32_t chroma = br.Ue();
  if (chroma == 3)
    br.U1();
  uint32_t w = br.Ue(), h = br.Ue();
  uint32_t cl = 0, cr = 0, ct = 0, cb = 0;
  if (br.U1())
  {
    cl = br.Ue();
    cr = br.Ue();
    ct = br.Ue();
    cb = br.Ue();
  }
  if (br.Eof() || w == 0 || h == 0 || w > 16384 || h > 16384)
    return false;
  uint32_t sx = (chroma == 1 || chroma == 2) ? 2 : 1, sy = chroma == 1 ? 2 : 1;
  vi.width = static_cast<int>(w - sx * (cl + cr));
  vi.height = static_cast<int>(h - sy * (ct + cb));
  return true;
}

// slice_type: 0 P, 1 B, 2 I, 3 SP, 4 SI (+5)
int SliceType(const uint8_t* nal, size_t n)
{
  if (n < 2)
    return -1;
  BitReader br(nal + 1, std::min<size_t>(n - 1, 16));
  br.Ue();
  uint32_t st = br.Ue();
  return static_cast<int>(st % 5);
}

} // namespace

// ---------------------------------------------------------------- internal types

// Receiving RTCP session that remembers the send callback of the track, so that
// our own RTCP (generic NACK) can be sent as control messages: libdatachannel
// refuses ordinary binary messages on a recvonly track.
class NackSession : public rtc::RtcpReceivingSession
{
public:
  void incoming(rtc::message_vector& messages, const rtc::message_callback& send) override
  {
    {
      std::lock_guard<std::mutex> lk(m_sendMutex);
      if (!m_send)
        m_send = send;
    }
    rtc::RtcpReceivingSession::incoming(messages, send);
  }
  bool SendRaw(const std::vector<uint8_t>& pkt)
  {
    rtc::message_callback cb;
    {
      std::lock_guard<std::mutex> lk(m_sendMutex);
      cb = m_send;
    }
    if (!cb)
      return false;
    const rtc::byte* b = reinterpret_cast<const rtc::byte*>(pkt.data());
    cb(rtc::make_message(b, b + pkt.size(), rtc::Message::Control));
    return true;
  }

private:
  std::mutex m_sendMutex;
  rtc::message_callback m_send;
};

struct WHEPTransport::Pending
{
  bool done = false;
  Json reply;
};

struct RtpPacket
{
  uint16_t seq = 0;
  uint32_t ts = 0;
  int pt = 0;
  bool marker = false;
  bool hasPtsOff = false;
  int32_t ptsOff = 0;
  int64_t arrival = 0;
  std::vector<uint8_t> payload;
};

struct WHEPTransport::Track
{
  StreamType type = StreamType::Video;
  Codec codec = Codec::Unknown;
  int clock = 90000;
  std::shared_ptr<rtc::Track> track;
  std::shared_ptr<NackSession> rr;
  StreamStats* st = nullptr;
  std::atomic<uint32_t> ssrc{0};
  std::atomic<bool> haveSsrc{false};

  // reorder buffer
  bool started = false;
  int64_t highExt = 0, nextExt = 0;
  std::map<int64_t, RtpPacket> buf;
  int64_t gapSince = 0, lastNack = 0;
  struct NackState
  {
    int64_t last = 0;
    int tries = 0;
  };
  std::map<int64_t, NackState> nacks; ///< requested sequence numbers (extended)
  std::set<int64_t> givenUp; ///< skipped sequence numbers: a late arrival tells the buffer is too small
  int64_t waitUs = 60000; ///< adaptive reorder buffer: how long a gap is waited for
  int64_t rttUs = 20000; ///< NACK -> retransmit round trip (smoothed)
  uint64_t delivered = 0;
  bool disc = false;
  std::unique_ptr<RtpPacket> held; // simulate-reorder
  // simulate-loss: SRTP replay protection rejects a retransmission of a packet we saw (and dropped
  // only after decryption), so the dropped packets are kept and "retransmitted" on NACK
  std::map<uint16_t, RtpPacket> simStash;
  std::vector<std::pair<int64_t, RtpPacket>> simDue;
  int64_t lastMarkerExt = -100;
  int simBurstLeft = 0;

  // time
  bool haveTs = false;
  uint32_t lastTs = 0, firstTs = 0;
  int64_t extTs = 0;
  bool haveSync = false;
  int64_t t0us = 0;
  int64_t firstArrival = 0;
  struct Out
  {
    EsPacket pkt;
    int64_t ext;
    bool hasOff;
    int32_t off;
  };
  std::deque<Out> pending; // waiting for the time sync
  const char* syncSrc = "none";
  bool loggedFirst = false;
  int64_t lastTicks = NOPTS;
  uint32_t lastSeg = 0;
  int64_t lastTl = NOPTS; ///< timeline position of the last unit emitted (server anchors)
  int64_t holdSince = 0; ///< a unit of a not yet announced timeline segment is held back since
  int64_t lastResyncCheck = 0;
  uint64_t lastSrNtp = 0;
  int64_t resyncCand = 0;
  // server anchor (start / audio event): RTP timestamp of timeline 0 and the clock of the track
  bool anchorValid = false;
  uint32_t anchorTs0 = 0;
  int anchorClock = 0;
  int anchorPt = -1; ///< audio: the payload type the anchor is for (-1: any)

  // audio
  int curPt = -1;
  uint32_t audioGen = 0;
  std::vector<uint8_t> abuf; ///< reassembly
  uint32_t abufTs = 0;
  bool abufOk = false;
  int fragTotal = 0, fragGot = 0;
  size_t auSize = 0;
  int aot = 2, sri = 3, achans = 2;
  int audioIndex = -1;
  int cfgChannels = 0;
  std::string mid; ///< audio: SDP mid of the m-line

  // video access unit
  std::vector<uint8_t> au;
  bool auActive = false, auCorrupt = false, auKey = false, auHasSps = false, auClean = false;
  bool auAllI = true, auAnySlice = false;
  char auType = '_';
  uint32_t auTs = 0;
  bool auHasOff = false;
  int32_t auOff = 0;
  bool fuActive = false;
  size_t fuStart = 0;
  int64_t auExt = 0, auArrival = 0;
  int64_t lastPli = 0;
  int64_t keyWaitSince = 0;
};

// Outgoing RTCP, sent after m_mutex is released
struct OutBox
{
  std::vector<uint32_t> nackV;
  std::vector<std::pair<void*, std::vector<uint32_t>>> nackA; ///< per audio track
  bool pli = false;
};

int64_t WHEPTransport::NowUs()
{
  return std::chrono::duration_cast<std::chrono::microseconds>(
             std::chrono::steady_clock::now().time_since_epoch())
      .count();
}

WHEPTransport::WHEPTransport(const Config& cfg) : m_cfg(cfg), m_rng(cfg.simulateSeed)
{
  InitTracks();

  // http://host[:port][/webroot]
  std::string u = cfg.baseUrl;
  if (u.compare(0, 7, "http://") == 0)
    u = u.substr(7);
  size_t sl = u.find('/');
  std::string hp = sl == std::string::npos ? u : u.substr(0, sl);
  m_webroot = sl == std::string::npos ? "" : u.substr(sl);
  while (!m_webroot.empty() && m_webroot.back() == '/')
    m_webroot.pop_back();
  size_t colon = hp.rfind(':');
  if (colon != std::string::npos && hp.find(']') == std::string::npos)
  {
    m_host = hp.substr(0, colon);
    m_port = atoi(hp.c_str() + colon + 1);
  }
  else
    m_host = hp;
}

void WHEPTransport::InitTracks()
{
  std::lock_guard<std::mutex> lk(m_mutex);
  m_video.reset(new Track);
  m_video->type = StreamType::Video;
  m_video->codec = m_sessionVideo;
  m_video->clock = 90000;
  m_video->st = &m_stats.video;
  m_video->waitUs = int64_t(m_cfg.reorderWaitMs) * 1000;
  m_audioTrks.clear();
  m_audioTrks.push_back(std::make_shared<Track>());
  m_audio = m_audioTrks[0].get();
  m_audio->type = StreamType::Audio;
  m_audio->codec = Codec::Opus;
  m_audio->clock = 48000;
  m_audio->st = &m_stats.audio;
  m_audio->waitUs = int64_t(m_cfg.reorderWaitMs) * 1000;
  m_audio->mid = "audio";
  m_stats = Stats();
  m_prevStats = Stats();
  m_haveBase = false;
  m_haveBaseTl = false;
  m_serverAnchors = 0;
  m_waitKey = true;
  m_curEpoch = m_wantEpoch = 0;
  m_epoch = 0;
  m_videoInfo = VideoInfo();
  m_lastDts = NOPTS;
}

WHEPTransport::~WHEPTransport()
{
  Close();
}

void WHEPTransport::Log(int level, const std::string& msg) const
{
  if (m_log)
    m_log(level, msg);
}

// ---------------------------------------------------------------- HTTP

// poll() in short slices so that Config::cancel ends the wait quickly; returns like poll (0: timeout or cancelled)
static int PollCancel(struct pollfd* pf, int timeoutMs, const std::function<bool()>& cancel)
{
  if (!cancel)
    return poll(pf, 1, timeoutMs);
  int left = timeoutMs;
  for (;;)
  {
    if (cancel())
      return 0;
    const int slice = left < 50 ? left : 50;
    const int r = poll(pf, 1, slice);
    if (r != 0)
      return r;
    left -= slice;
    if (left <= 0)
      return 0;
  }
}

// condition variable wait in short slices so that Config::cancel ends it quickly
template <class Pred>
static bool WaitSliced(std::condition_variable& cv, std::unique_lock<std::mutex>& lk, int ms,
                       const std::function<bool()>& cancel, Pred pred)
{
  if (!cancel)
    return cv.wait_for(lk, std::chrono::milliseconds(ms), pred);
  const auto until = std::chrono::steady_clock::now() + std::chrono::milliseconds(ms);
  while (!pred())
  {
    if (cancel())
      return false;
    const auto now = std::chrono::steady_clock::now();
    if (now >= until)
      return pred();
    cv.wait_until(lk, std::min(until, now + std::chrono::milliseconds(50)), pred);
  }
  return true;
}

bool WHEPTransport::HttpExchange(const std::string& method, const std::string& path,
                                 const std::string& contentType, const std::string& body, int& status,
                                 std::string& respBody, std::map<std::string, std::string>& respHeaders,
                                 std::string& error)
{
  for (int attempt = 0; attempt < 2; attempt++)
  {
    // authorization header from a known challenge
    std::string auth;
    if (!m_cfg.user.empty() && !m_authScheme.empty())
    {
      if (m_authScheme == "basic")
        auth = "Authorization: Basic " + Base64(m_cfg.user + ":" + m_cfg.pass) + "\r\n";
      else
      {
        char nc[16];
        snprintf(nc, sizeof(nc), "%08x", ++m_authNc);
        char cn[24];
        snprintf(cn, sizeof(cn), "%08x%08x", static_cast<unsigned>(m_rng()), static_cast<unsigned>(m_rng()));
        std::string uri = path; // includes the query string
        std::string resp = DigestResponse(m_cfg.user, m_cfg.pass, m_authRealm, m_authNonce, method, uri,
                                          m_authQop, nc, cn);
        auth = "Authorization: Digest username=\"" + m_cfg.user + "\", realm=\"" + m_authRealm +
               "\", nonce=\"" + m_authNonce + "\", uri=\"" + uri + "\", response=\"" + resp + "\"";
        if (!m_authQop.empty())
          auth += ", qop=" + m_authQop + ", nc=" + nc + ", cnonce=\"" + cn + "\"";
        if (!m_authOpaque.empty())
          auth += ", opaque=\"" + m_authOpaque + "\"";
        auth += "\r\n";
      }
    }

    std::string req = method + " " + path + " HTTP/1.1\r\nHost: " + m_host + ":" + std::to_string(m_port) +
                      "\r\nUser-Agent: pvr.hts-whep\r\nConnection: close\r\nAccept: application/sdp\r\n" + auth;
    if (!contentType.empty())
      req += "Content-Type: " + contentType + "\r\n";
    req += "Content-Length: " + std::to_string(body.size()) + "\r\n\r\n" + body;

    // connect
    struct addrinfo hints = {}, *res = nullptr;
    hints.ai_socktype = SOCK_STREAM;
    char ps[16];
    snprintf(ps, sizeof(ps), "%d", m_port);
    if (getaddrinfo(m_host.c_str(), ps, &hints, &res) != 0 || !res)
    {
      error = "cannot resolve " + m_host;
      return false;
    }
    int fd = -1;
    for (struct addrinfo* ai = res; ai; ai = ai->ai_next)
    {
      fd = socket(ai->ai_family, ai->ai_socktype, ai->ai_protocol);
      if (fd < 0)
        continue;
      fcntl(fd, F_SETFL, fcntl(fd, F_GETFL, 0) | O_NONBLOCK);
      int r = connect(fd, ai->ai_addr, ai->ai_addrlen);
      if (r != 0 && errno == EINPROGRESS)
      {
        struct pollfd pf = {fd, POLLOUT, 0};
        if (PollCancel(&pf, m_cfg.httpTimeoutMs, m_cfg.cancel) == 1)
        {
          int err = 0;
          socklen_t el = sizeof(err);
          getsockopt(fd, SOL_SOCKET, SO_ERROR, &err, &el);
          r = err ? -1 : 0;
        }
        else
          r = -1;
      }
      if (r == 0)
        break;
      close(fd);
      fd = -1;
    }
    freeaddrinfo(res);
    if (fd < 0)
    {
      error = "cannot connect to " + m_host + ":" + std::to_string(m_port);
      return false;
    }
    int one = 1;
    setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));

    // send
    size_t off = 0;
    bool ok = true;
    while (off < req.size())
    {
      struct pollfd pf = {fd, POLLOUT, 0};
      if (PollCancel(&pf, m_cfg.httpTimeoutMs, m_cfg.cancel) != 1)
      {
        ok = false;
        break;
      }
      ssize_t n = send(fd, req.data() + off, req.size() - off, MSG_NOSIGNAL);
      if (n <= 0 && errno != EAGAIN)
      {
        ok = false;
        break;
      }
      if (n > 0)
        off += static_cast<size_t>(n);
    }
    // receive
    std::string raw;
    size_t hdrEnd = std::string::npos;
    size_t contentLen = std::string::npos;
    bool chunked = false;
    while (ok)
    {
      if (hdrEnd != std::string::npos && !chunked && contentLen != std::string::npos &&
          raw.size() >= hdrEnd + contentLen)
        break;
      struct pollfd pf = {fd, POLLIN, 0};
      if (PollCancel(&pf, m_cfg.httpTimeoutMs, m_cfg.cancel) != 1)
      {
        ok = false;
        break;
      }
      char tmp[4096];
      ssize_t n = recv(fd, tmp, sizeof(tmp), 0);
      if (n < 0 && (errno == EAGAIN || errno == EINTR))
        continue;
      if (n <= 0)
        break;
      raw.append(tmp, static_cast<size_t>(n));
      if (hdrEnd == std::string::npos)
      {
        size_t e = raw.find("\r\n\r\n");
        if (e != std::string::npos)
        {
          hdrEnd = e + 4;
          std::string h = Lower(raw.substr(0, e));
          size_t cl = h.find("\r\ncontent-length:");
          if (cl != std::string::npos)
            contentLen = static_cast<size_t>(atol(h.c_str() + cl + 17));
          chunked = h.find("transfer-encoding: chunked") != std::string::npos;
        }
      }
    }
    close(fd);
    if (!ok || hdrEnd == std::string::npos)
    {
      error = "HTTP request failed (timeout or connection closed)";
      return false;
    }

    // parse
    status = atoi(raw.c_str() + (raw.find(' ') == std::string::npos ? 0 : raw.find(' ') + 1));
    respHeaders.clear();
    std::string wwwAuth;
    {
      size_t p = raw.find("\r\n");
      while (p != std::string::npos && p < hdrEnd - 2)
      {
        size_t e = raw.find("\r\n", p + 2);
        std::string line = raw.substr(p + 2, e - p - 2);
        size_t c = line.find(':');
        if (c != std::string::npos)
        {
          std::string k = Lower(line.substr(0, c));
          std::string v = line.substr(c + 1);
          while (!v.empty() && v[0] == ' ')
            v.erase(0, 1);
          if (k == "www-authenticate")
            wwwAuth += (wwwAuth.empty() ? "" : "\n") + v;
          else
            respHeaders[k] = v;
        }
        p = e;
      }
    }
    respBody = raw.substr(hdrEnd);
    if (chunked)
    {
      std::string dec;
      size_t p = 0;
      while (p < respBody.size())
      {
        size_t e = respBody.find("\r\n", p);
        if (e == std::string::npos)
          break;
        size_t len = strtoul(respBody.c_str() + p, nullptr, 16);
        if (len == 0)
          break;
        dec.append(respBody, e + 2, len);
        p = e + 2 + len + 2;
      }
      respBody = dec;
    }
    else if (contentLen != std::string::npos && respBody.size() > contentLen)
      respBody.resize(contentLen);

    if (status == 401 && attempt == 0 && !m_noChallenge && !m_cfg.user.empty() && !wwwAuth.empty())
    {
      // pick Digest if offered, else Basic
      std::string digest, basic;
      size_t p = 0;
      while (p < wwwAuth.size())
      {
        size_t e = wwwAuth.find('\n', p);
        std::string l = wwwAuth.substr(p, e == std::string::npos ? std::string::npos : e - p);
        if (Lower(l.substr(0, 6)) == "digest")
          digest = l.substr(6);
        else if (Lower(l.substr(0, 5)) == "basic")
          basic = l.substr(5);
        if (e == std::string::npos)
          break;
        p = e + 1;
      }
      if (!digest.empty())
      {
        auto pr = ParseAuthParams(digest);
        m_authScheme = "digest";
        m_authRealm = pr["realm"];
        m_authNonce = pr["nonce"];
        m_authOpaque = pr["opaque"];
        std::string qop = pr["qop"];
        m_authQop = qop.find("auth") != std::string::npos ? "auth" : "";
        m_authNc = 0;
        continue;
      }
      if (!basic.empty())
      {
        m_authScheme = "basic";
        continue;
      }
    }
    return true;
  }
  error = "authentication failed";
  return false;
}

// ---------------------------------------------------------------- ticket authorization

std::string WHEPTransport::CurrentTicket(bool refresh)
{
  if (m_ticketOff)
    return "";
  if (!m_cfg.ticketProvider)
    return m_cfg.ticket;
  int64_t now = NowUs();
  if (!refresh && !m_ticket.empty() && now - m_ticketAt < int64_t(m_cfg.ticketMaxAgeS) * 1000000)
    return m_ticket;
  m_ticket = m_cfg.ticketProvider();
  m_ticketAt = now;
  if (m_ticket.empty())
  {
    Log(LOG_INFO, "no WHEP ticket from the server, using HTTP authentication");
    m_ticketOff = true;
  }
  return m_ticket;
}

// Ticket first (?ticket=), the Digest/Basic credentials as the fallback (older server, ticket
// rejected or expired and not renewable).
bool WHEPTransport::AuthExchange(const std::string& method, const std::string& path,
                                 const std::string& contentType, const std::string& body, int& status,
                                 std::string& respBody, std::map<std::string, std::string>& respHeaders,
                                 std::string& error)
{
  m_usedTicket = false;
  for (int pass = 0; pass < 2; pass++)
  {
    std::string t = CurrentTicket(pass == 1);
    if (t.empty())
      break;
    std::string p = path + (path.find('?') == std::string::npos ? "?" : "&") + "ticket=" + t;
    m_noChallenge = true;
    bool ok = HttpExchange(method, p, contentType, body, status, respBody, respHeaders, error);
    m_noChallenge = false;
    if (!ok)
      return false;
    if (status != 401)
    {
      m_usedTicket = true;
      return true;
    }
    Log(LOG_INFO, pass == 0 && m_cfg.ticketProvider ? "WHEP ticket rejected, asking for a new one"
                                                    : "WHEP ticket rejected, falling back to HTTP authentication");
    if (!m_cfg.ticketProvider)
      break;
  }
  m_ticketOff = true;
  return HttpExchange(method, path, contentType, body, status, respBody, respHeaders, error);
}

void WHEPTransport::SendNoWait(const std::string& type, const std::string& fields)
{
  int64_t id;
  {
    std::lock_guard<std::mutex> lk(m_ctlMutex);
    id = m_nextId++;
  }
  std::string msg = "{\"id\":" + std::to_string(id) + ",\"type\":" + JsonEscape(type);
  if (!fields.empty())
    msg += "," + fields;
  msg += "}";
  if (!m_dc || !m_dc->isOpen())
    return;
  Log(LOG_DBG, "ctl tx: " + msg);
  try
  {
    m_dc->send(msg);
  }
  catch (const std::exception& e)
  {
    Log(LOG_DBG, std::string("ctl send: ") + e.what());
  }
}

// ---------------------------------------------------------------- session

namespace
{
std::once_flag g_logInit;
std::mutex g_logMutex;
WHEPTransport::LogCb* g_logCb = nullptr;
} // namespace

// receive handler (reorder / NACK / RTP callback) of a track
void WHEPTransport::SetupTrack(Track& t, std::shared_ptr<rtc::Track> rt)
{
  t.track = rt;
  t.rr = std::make_shared<NackSession>();
  t.track->setMediaHandler(t.rr);
  Track* tp = &t;
  t.track->onMessage([this, tp](rtc::binary msg) { OnRtp(*tp, reinterpret_cast<const uint8_t*>(msg.data()), msg.size()); },
                     nullptr);
}

std::string WHEPTransport::BuildOffer(bool& ok, std::string& error, bool encrypt)
{
  rtc::Configuration config;
  config.disableAutoNegotiation = true;
  if (!encrypt)
    config.srtpProfiles = "SRTP_NULL_SHA1_80"; // integrity protected only (server: webrtc_allow_null_srtp)
  m_pc = std::make_shared<rtc::PeerConnection>(config);

  m_pc->onStateChange(
      [this](rtc::PeerConnection::State s)
      {
        Log(LOG_DBG, "pc state " + std::to_string(static_cast<int>(s)));
        if (s == rtc::PeerConnection::State::Connected && !m_connected)
        {
          m_tConnected = NowUs();
          m_connected = true;
        }
        if (s == rtc::PeerConnection::State::Failed || s == rtc::PeerConnection::State::Closed)
        {
          if (!m_connected)
            m_failedEarly = true;
          else if (!m_closing && m_open)
          {
            m_open = false;
            if (m_onStop)
              m_onStop("connection lost");
          }
        }
        m_ctlCv.notify_all();
      });
  m_pc->onGatheringStateChange(
      [this](rtc::PeerConnection::GatheringState s)
      {
        if (s == rtc::PeerConnection::GatheringState::Complete)
        {
          m_gatherDone = true;
          m_ctlCv.notify_all();
        }
      });

  // control channel first: the application m-line
  m_dc = m_pc->createDataChannel("tvh-control");
  m_dc->onOpen(
      [this]()
      {
        m_tControl = NowUs();
        m_dcOpen = true;
        m_ctlCv.notify_all();
      });
  m_dc->onMessage([](rtc::binary) {}, [this](std::string s) { OnControl(s); });
  m_dc->onClosed(
      [this]()
      {
        // the control channel is gone (server restart / SCTP abort): the session is dead, the demuxer reconnects
        if (m_dcOpen && !m_closing && m_open.exchange(false))
        {
          Log(LOG_INFO, "control channel closed");
          if (m_onStop)
            m_onStop("connection lost");
        }
      });

  rtc::Description::Video video("video", rtc::Description::Direction::RecvOnly);
  video.addH264Codec(96);
  if (m_cfg.offerH265)
    video.addH265Codec(98);
  video.addExtMap(rtc::Description::Entry::ExtMap(4, "urn:tvheadend:rtp-hdrext:pts-offset"));
  rtc::Description::Audio audio("audio", rtc::Description::Direction::RecvOnly);
  if (m_cfg.audioPassthrough)
  {
    // native formats first (the server passes the source codec through if it is offered), Opus last
    audio.addRtpMap(rtc::Description::Media::RtpMap("14 MPA/90000"));
    audio.addRtpMap(rtc::Description::Media::RtpMap("100 ac3/48000"));
    audio.addRtpMap(rtc::Description::Media::RtpMap("101 eac3/48000"));
    audio.addRtpMap(rtc::Description::Media::RtpMap("102 mpeg4-generic/48000/2"));
    audio.addRtpMap(rtc::Description::Media::RtpMap("103 MP4A-LATM/48000/2"));
  }
  audio.addOpusCodec(111);

  SetupTrack(*m_video, m_pc->addTrack(video));
  SetupTrack(*m_audio, m_pc->addTrack(audio));

  m_pc->setLocalDescription(rtc::Description::Type::Offer);
  int64_t t0 = NowUs();
  {
    std::unique_lock<std::mutex> lk(m_ctlMutex);
    WaitSliced(m_ctlCv, lk, m_cfg.gatherTimeoutMs, m_cfg.cancel, [this] { return m_gatherDone.load(); });
  }
  Log(LOG_DBG, "ICE gathering " + std::string(m_gatherDone ? "complete" : "timed out") + " after " +
                   std::to_string((NowUs() - t0) / 1000) + " ms");
  auto desc = m_pc->localDescription();
  if (!desc)
  {
    ok = false;
    error = "no local description";
    return "";
  }
  ok = true;
  return std::string(*desc);
}

bool WHEPTransport::Open(const std::string& firstChannel, std::string& error)
{
  if (m_open)
  {
    error = "already open";
    return false;
  }
  const bool enc = m_cfg.encryptMedia;
  if (OpenOnce(firstChannel, error, enc))
    return true;
  if (!enc && m_failedEarly)
  {
    Log(LOG_WARN, "the server refused unencrypted media (SRTP_NULL_SHA1_80; server option "
                  "webrtc_allow_null_srtp?), retrying with SRTP encryption");
    error.clear();
    return OpenOnce(firstChannel, error, true);
  }
  return false;
}

bool WHEPTransport::OpenOnce(const std::string& firstChannel, std::string& error, bool encrypt)
{
  // a clean slate (also for the encrypted retry)
  {
    std::lock_guard<std::mutex> lk(m_workMutex);
    m_stopWorker = false;
  }
  m_connected = false;
  m_dcOpen = false;
  m_lastRtpUs = 0;
  m_gatherDone = false;
  m_failedEarly = false;
  m_srtpKnown = false;
  m_srtp.clear();
  m_serverSrtp.clear();
  m_encrypted = encrypt;
  m_serverTimeshift = false;
  m_eof = false;
  m_renegAnswered = false;
  m_recDurationMs = 0;
  m_tuned = false;
  m_audioPts.clear();
  m_ptsExtId = 0;
  m_sessionVideo = Codec::H264;
  InitTracks();
  m_renegOn = false;
  m_rtcAudio.clear();
  {
    std::lock_guard<std::mutex> lk(m_renegMutex);
    m_offers.clear();
    m_stopReneg = false;
  }
  {
    std::lock_guard<std::mutex> lk(m_setMutex);
    m_audioSet.clear();
    m_setSig.clear();
  }
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_meta.clear();
    m_audioTracks.clear();
    m_audioIndex = -1;
    m_audioConfig.clear();
    m_subTimeshift = false;
    m_haveTs = false;
    m_segs.clear();
    m_awaitSeg = false;
    m_dropBeforeTl = INT64_MIN;
    m_dtsShift = 0;
    m_mapEpoch = 0xffffffffu;
    m_mapKind = -1;
    m_segCounter = 0;
  }
  {
    std::lock_guard<std::mutex> lk(m_ctlMutex);
    m_pending.clear();
    m_accepted.clear();
  }
  std::call_once(g_logInit,
                 []()
                 {
                   rtc::InitLogger(rtc::LogLevel::Warning,
                                   [](rtc::LogLevel l, std::string m)
                                   {
                                     std::lock_guard<std::mutex> lk(g_logMutex);
                                     if (g_logCb && *g_logCb)
                                       (*g_logCb)(l <= rtc::LogLevel::Error ? LOG_ERR : LOG_WARN, "libdatachannel: " + m);
                                   });
                 });
  {
    std::lock_guard<std::mutex> lk(g_logMutex);
    static LogCb s_cb;
    s_cb = m_log;
    g_logCb = &s_cb;
  }
  m_closing = false;
  m_tPost = NowUs();
  bool ok = false;
  std::string offer;
  try
  {
    offer = BuildOffer(ok, error, encrypt);
  }
  catch (const std::exception& e)
  {
    error = std::string("PeerConnection: ") + e.what();
    ok = false;
  }
  if (!ok)
  {
    Close();
    return false;
  }

  std::string path = m_webroot + "/whep/";
  bool chPost = m_cfg.channelPost && !firstChannel.empty();
  if (!m_cfg.recordingId.empty())
    path += "recording/" + m_cfg.recordingId;
  else
    path += chPost ? "channel/" + firstChannel : "session";
  // the caps ride on the POST as well (before the DataChannel hello): the server then picks
  // passthrough right away instead of detecting B-frames first. AuthExchange appends ticket= with '&'.
  {
    // the caps the server reads from the POST query (before the DataChannel hello): bframes, timeshift,
    // all audio tracks in the start event (early_start=0), no IDR rewrite
    std::string q;
    for (const auto& c : m_cfg.caps)
    {
      if (c == "bframes")
        q += "&bframes=1";
      else if (c == "timeshift")
        q += "&timeshift=1";
      else if (c == "audio-tracks")
        q += "&early_start=0";
      else if (c == "noidr")
        q += "&h264_idr_rewrite=0";
    }
    if (!q.empty())
      path += "?" + q.substr(1);
  }
  int status = 0;
  std::string resp;
  std::map<std::string, std::string> hdr;
  if (!AuthExchange("POST", path, "application/sdp", offer, status, resp, hdr, error))
  {
    Close();
    return false;
  }
  m_tPostDone = NowUs();
  if (status != 201 && status != 200)
  {
    error = "WHEP POST failed: HTTP " + std::to_string(status);
    Close();
    return false;
  }
  m_sessionPath = hdr["location"];
  Log(LOG_INFO, "WHEP session " + m_sessionPath + " created in " +
                    std::to_string((m_tPostDone - m_tPost) / 1000) + " ms");

  // the video codec the server chose (one codec in the answer)
  m_sessionVideo = resp.find("H265/90000") != std::string::npos ? Codec::H265 : Codec::H264;
  m_video->codec = m_sessionVideo;
  Log(LOG_INFO, std::string("session video codec ") + (m_sessionVideo == Codec::H265 ? "H265" : "H264") +
                    (m_usedTicket ? ", ticket auth" : ", http auth"));

  // pts-offset extension id from the answer
  m_ptsExtId = 0;
  {
    size_t p = resp.find("urn:tvheadend:rtp-hdrext:pts-offset");
    if (p != std::string::npos)
    {
      size_t ls = resp.rfind("a=extmap:", p);
      if (ls != std::string::npos)
        m_ptsExtId = atoi(resp.c_str() + ls + 9);
    }
  }
  ParseAudioAnswer(resp);
  try
  {
    m_pc->setRemoteDescription(rtc::Description(resp, rtc::Description::Type::Answer));
  }
  catch (const std::exception& e)
  {
    error = std::string("answer rejected: ") + e.what();
    Close();
    return false;
  }

  m_open = true;
  m_worker = std::thread([this] { WorkerLoop(); });

  {
    std::unique_lock<std::mutex> lk(m_ctlMutex);
    bool up = WaitSliced(m_ctlCv, lk, m_cfg.connectTimeoutMs, m_cfg.cancel,
                               [this] { return (m_connected && m_dcOpen) || m_closing || m_failedEarly; });
    if (!up || !m_connected || !m_dcOpen)
    {
      error = m_failedEarly ? "WebRTC connection failed"
                            : (m_connected ? "control channel did not open" : "WebRTC connection timed out");
      lk.unlock();
      Close();
      return false;
    }
  }

  try
  {
    auto sp = m_pc->srtpProfile();
    m_srtp = sp ? *sp : "";
    m_srtpKnown = true;
  }
  catch (...)
  {
  }

  // hello
  std::vector<std::string> capList = m_cfg.caps;
  if (m_cfg.renegotiation && std::find(capList.begin(), capList.end(), "renegotiation") == capList.end())
    capList.push_back("renegotiation");
  if (!m_cfg.renegotiation)
    capList.erase(std::remove(capList.begin(), capList.end(), std::string("renegotiation")), capList.end());
  const bool wantReneg = std::find(capList.begin(), capList.end(), "renegotiation") != capList.end();
  std::string caps = "\"caps\":[";
  for (size_t i = 0; i < capList.size(); i++)
    caps += (i ? "," : "") + JsonEscape(capList[i]);
  caps += "]";
  if (!m_cfg.audioLang.empty())
    caps += ",\"lang\":" + JsonEscape(m_cfg.audioLang);
  // the server's first offer can follow its reply to the hello at once: be ready for it
  m_renegOn = wantReneg;
  if (wantReneg)
    m_renegThread = std::thread([this] { RenegLoop(); });
  Json reply;
  std::string err;
  if (!Request("hello", "\"version\":1," + caps, reply, err, 3000))
  {
    error = "hello failed: " + err;
    Close();
    return false;
  }
  {
    std::lock_guard<std::mutex> lk(m_ctlMutex);
    m_accepted.clear();
    if (const Json* a = reply.Get("accepted"))
      for (const auto& e : a->a)
        m_accepted.push_back(e.s);
  }
  if (const Json* c = reply.Get("caps"))
    for (const auto& e : c->a)
      if (e.s == "timeshift")
        m_serverTimeshift = true;
  if (!m_cfg.recordingId.empty())
    m_serverTimeshift = true; // a recording is seekable / pausable by definition
  m_serverSrtp = reply.Str_("srtp");
  if (wantReneg)
  {
    bool acc = false;
    {
      std::lock_guard<std::mutex> lk(m_ctlMutex);
      acc = std::find(m_accepted.begin(), m_accepted.end(), "renegotiation") != m_accepted.end();
    }
    m_renegOn = acc;
    Log(LOG_INFO, std::string("audio renegotiation: ") + (acc ? "accepted by the server" : "not accepted (fast-start audio only)"));
  }
  Log(LOG_INFO, "media transport: SRTP profile " + (m_srtp.empty() ? std::string("?") : m_srtp) + " (server: " +
                    (m_serverSrtp.empty() ? std::string("?") : m_serverSrtp) + ")" +
                    (m_srtp.find("NULL") != std::string::npos ? " - media is NOT encrypted" : ""));
  return true;
}

std::vector<std::string> WHEPTransport::AcceptedCaps()
{
  std::lock_guard<std::mutex> lk(m_ctlMutex);
  return m_accepted;
}

bool WHEPTransport::Request(const std::string& type, const std::string& fields, Json& reply,
                            std::string& error, int timeoutMs)
{
  auto pend = std::make_shared<Pending>();
  int64_t id;
  {
    std::lock_guard<std::mutex> lk(m_ctlMutex);
    id = m_nextId++;
    m_pending[id] = pend;
  }
  std::string msg = "{\"id\":" + std::to_string(id) + ",\"type\":" + JsonEscape(type);
  if (!fields.empty())
    msg += "," + fields;
  msg += "}";
  if (!m_dc || !m_dc->isOpen())
  {
    error = "control channel closed";
    return false;
  }
  Log(LOG_DBG, "ctl tx: " + msg);
  try
  {
    m_dc->send(msg);
  }
  catch (const std::exception& e)
  {
    error = e.what();
    return false;
  }
  std::unique_lock<std::mutex> lk(m_ctlMutex);
  bool got = WaitSliced(m_ctlCv, lk, timeoutMs, m_cfg.cancel, [&] { return pend->done || m_closing; });
  m_pending.erase(id);
  if (!got || !pend->done)
  {
    error = "timeout";
    return false;
  }
  reply = pend->reply;
  if (!reply.Bool_("ok"))
  {
    error = reply.Str_("error", "request failed");
    return false;
  }
  return true;
}

static void ParseAudioJson(const Json& a, StartEvent& ev)
{
  ev.audioCodec = a.Str_("codec");
  ev.audioSource = a.Str_("source");
  ev.audioTranscoded = a.Bool_("transcoded");
  ev.audioPayload = a.Str_("payload");
  ev.audioPt = static_cast<int>(a.Num_("pt", -1));
  ev.audioRate = static_cast<int>(a.Num_("rate"));
  ev.audioChannels = static_cast<int>(a.Num_("channels"));
  ev.audioIndex = static_cast<int>(a.Num_("index", -1));
  ev.audioLang = a.Str_("lang");
  ev.audioType = a.Str_("type");
  ev.audioConfig = a.Str_("config");
  ev.audioMid = a.Str_("mid");
}

// codec named by the server's audio event ("AC3", "MPEG2AUDIO", "AAC", ...)
static Codec CodecOfName(const std::string& n)
{
  std::string u = Lower(n);
  if (u == "mpa" || u == "mp2" || u.find("mpeg2audio") != std::string::npos || u.find("mpeg1audio") != std::string::npos)
    return Codec::Mpa;
  if (u == "eac3" || u == "e-ac-3")
    return Codec::Eac3;
  if (u == "ac3")
    return Codec::Ac3;
  if (u == "latm" || u == "mp4a")
    return Codec::Latm;
  if (u.find("aac") != std::string::npos)
    return Codec::Aac;
  if (u == "opus")
    return Codec::Opus;
  return Codec::Unknown;
}

void WHEPTransport::ApplyAudioMeta(const std::string& mid, const Json& a)
{
  std::lock_guard<std::mutex> lk(m_infoMutex);
  AudioMeta& m = m_meta[mid];
  m.index = static_cast<int>(a.Num_("index", -1));
  m.codec = a.Str_("codec");
  m.config = a.Str_("config");
  m.lang = a.Str_("lang");
  m.type = a.Str_("type");
  m.channels = static_cast<int>(a.Num_("channels"));
  m.rate = static_cast<int>(a.Num_("rate"));
}

// payload type -> codec from the rtpmap lines of the answer's audio m-line
void WHEPTransport::ParseAudioAnswer(const std::string& sdp)
{
  m_audioPts.clear();
  size_t ms = sdp.find("m=audio");
  if (ms == std::string::npos)
    return;
  size_t me = sdp.find("\nm=", ms + 7);
  std::string sec = sdp.substr(ms, me == std::string::npos ? std::string::npos : me - ms);
  // the m= line lists the payload types: static ones without rtpmap (14 = MPA)
  {
    size_t e = sec.find('\n');
    std::string ml = sec.substr(0, e);
    size_t sp = 0;
    for (int k = 0; k < 3 && sp != std::string::npos; k++)
      sp = ml.find(' ', sp + 1);
    while (sp != std::string::npos && sp < ml.size())
    {
      int pt = atoi(ml.c_str() + sp + 1);
      if (pt == 14)
        m_audioPts[14] = AudioFmt{Codec::Mpa, 90000};
      sp = ml.find(' ', sp + 1);
    }
  }
  size_t p = 0;
  while ((p = sec.find("a=rtpmap:", p)) != std::string::npos)
  {
    int pt = atoi(sec.c_str() + p + 9);
    size_t sp = sec.find(' ', p);
    size_t eol = sec.find_first_of("\r\n", p);
    if (sp == std::string::npos || sp > eol)
    {
      p += 9;
      continue;
    }
    std::string enc = Lower(sec.substr(sp + 1, eol - sp - 1));
    std::string name = enc.substr(0, enc.find('/'));
    int clock = 48000;
    size_t sl = enc.find('/');
    if (sl != std::string::npos)
      clock = atoi(enc.c_str() + sl + 1);
    AudioFmt f;
    f.clock = clock;
    if (name == "mpa")
      f.codec = Codec::Mpa;
    else if (name == "ac3")
      f.codec = Codec::Ac3;
    else if (name == "eac3")
      f.codec = Codec::Eac3;
    else if (name == "mpeg4-generic")
      f.codec = Codec::Aac;
    else if (name == "mp4a-latm")
      f.codec = Codec::Latm;
    else if (name == "opus")
      f.codec = Codec::Opus;
    if (f.codec != Codec::Unknown)
      m_audioPts[pt] = f;
    p = eol;
  }
  std::string l;
  for (const auto& kv : m_audioPts)
    l += " " + std::to_string(kv.first) + "=" + std::to_string(static_cast<int>(kv.second.codec)) + "/" +
         std::to_string(kv.second.clock);
  Log(LOG_DBG, "audio payload types of the answer (pt=codec/clock):" + l);
}

// ---------------------------------------------------------------- audio renegotiation (SDP offer / answer)
//
// The server offers one sendonly audio m-line per audio stream of the channel (JSEP, RFC 8829; best first, a=lang,
// title in i=) over the control channel; the answer says which of them are sent: recvonly (port != 0) takes it,
// a=inactive does not. Every taken m-line gets its own rtc::Track and receiver state (Track); the answer only
// keeps the native payload type (the first one of the offer's m= line).

namespace
{
struct OfferLine
{
  std::string mid, title, lang, type;
  int port = 9;
  bool inactive = false;
  std::vector<int> pts; ///< payload types in the order of the m= line
  std::map<int, std::string> names; ///< payload type -> lower case encoding name
  int nativePt = -1;
  Codec native = Codec::Unknown;
  std::vector<int> keep; ///< payload types the answer keeps (all the passthrough formats, Opus only if there is nothing else)
  int channels = 0;
  int order = 0;
};

Codec CodecOfRtpName(const std::string& n)
{
  if (n == "mpa")
    return Codec::Mpa;
  if (n == "ac3")
    return Codec::Ac3;
  if (n == "eac3")
    return Codec::Eac3;
  if (n == "mpeg4-generic")
    return Codec::Aac;
  if (n == "mp4a-latm")
    return Codec::Latm;
  if (n == "opus")
    return Codec::Opus;
  return Codec::Unknown;
}

// ISO 639-1 -> ISO 639-2 (terminologic, like the server's es_lang) for the languages DVB / IPTV carry
const char* const kLangTable[][2] = {
    {"de", "deu"}, {"en", "eng"}, {"fr", "fra"}, {"es", "spa"}, {"it", "ita"}, {"nl", "nld"}, {"pt", "por"},
    {"pl", "pol"}, {"cs", "ces"}, {"sk", "slk"}, {"sv", "swe"}, {"da", "dan"}, {"no", "nor"}, {"nb", "nob"},
    {"fi", "fin"}, {"tr", "tur"}, {"ru", "rus"}, {"el", "ell"}, {"hu", "hun"}, {"ro", "ron"}, {"bg", "bul"},
    {"hr", "hrv"}, {"sr", "srp"}, {"sl", "slv"}, {"uk", "ukr"}, {"ar", "ara"}, {"ja", "jpn"}, {"zh", "zho"},
    {"ko", "kor"}, {"he", "heb"}, {"hi", "hin"}, {"ca", "cat"}, {"eu", "eus"}, {"is", "isl"}, {"lt", "lit"},
    {"lv", "lav"}, {"et", "est"}, {"ga", "gle"}, {"sq", "sqi"}, {"mk", "mkd"}, {"bs", "bos"}};
// ISO 639-2/B spellings of the terminologic codes above
const char* const kLangB[][2] = {{"deu", "ger"}, {"fra", "fre"}, {"nld", "dut"}, {"ces", "cze"}, {"slk", "slo"},
                                 {"ell", "gre"}, {"ron", "rum"}, {"zho", "chi"}, {"eus", "baq"}, {"isl", "ice"},
                                 {"sqi", "alb"}, {"mkd", "mac"}};

// the ISO 639-2/T code of a language tag of any of the usual spellings ("de", "ger", "deu", "de-AT"), "" if unknown
std::string Lang3(std::string tag)
{
  tag = Lower(tag.substr(0, tag.find_first_of("-_")));
  if (tag.size() == 2)
  {
    for (const auto& e : kLangTable)
      if (tag == e[0])
        return e[1];
    return "";
  }
  if (tag.size() != 3)
    return "";
  for (const auto& e : kLangB)
    if (tag == e[1])
      return e[0];
  return tag;
}

std::string NormLang(const std::string& l)
{
  std::string n = Lang3(l);
  return n.empty() ? l : n;
}

std::string TypeOfTitle(const std::string& title)
{
  // the server's titles: "<language> - Audiodeskription (MP2 2.0)", "... - Clean Audio ...", "... - H\xc3\xb6rgesch\xc3\xa4" "digte ..."
  if (title.find("Audiodeskription") != std::string::npos || title.find("Audio Description") != std::string::npos)
    return "visually-impaired";
  if (title.find("Clean Audio") != std::string::npos)
    return "clean";
  if (title.find("rgesch") != std::string::npos)
    return "hearing-impaired";
  return "normal";
}

// the format the title names: "Deutsch (AC3 5.1)" -> "ac3"
std::string FormatOfTitle(const std::string& title)
{
  size_t o = title.rfind('('), c = title.rfind(')');
  if (o == std::string::npos || c == std::string::npos || c < o)
    return "";
  std::string in = Lower(title.substr(o + 1, c - o - 1));
  in = in.substr(0, in.find(' '));
  return in;
}

// "(AC3 5.1)" -> 6, "(MP2 1.0)" -> 1, "(AAC 4ch)" -> 4
int ChannelsOfTitle(const std::string& title)
{
  size_t o = title.rfind('('), c = title.rfind(')');
  if (o == std::string::npos || c == std::string::npos || c < o)
    return 0;
  std::string in = title.substr(o + 1, c - o - 1);
  size_t sp = in.rfind(' ');
  if (sp == std::string::npos)
    return 0;
  const char* p = in.c_str() + sp + 1;
  int a = atoi(p);
  const char* dot = strchr(p, '.');
  if (dot)
    return a + atoi(dot + 1);
  return a;
}

std::vector<OfferLine> ParseOfferLines(const std::string& sdp)
{
  std::vector<OfferLine> v;
  OfferLine* m = nullptr;
  size_t pos = 0;
  int order = 0;
  while (pos < sdp.size())
  {
    size_t e = sdp.find('\n', pos);
    std::string l = sdp.substr(pos, e == std::string::npos ? std::string::npos : e - pos);
    pos = e == std::string::npos ? sdp.size() : e + 1;
    while (!l.empty() && (l.back() == '\r' || l.back() == ' '))
      l.pop_back();
    if (l.compare(0, 8, "m=audio ") == 0)
    {
      v.emplace_back();
      m = &v.back();
      m->order = order++;
      m->port = atoi(l.c_str() + 8);
      // m=audio <port> <proto> <pt>...
      size_t sp = l.find(' ', 8);
      sp = sp == std::string::npos ? sp : l.find(' ', sp + 1);
      while (sp != std::string::npos && sp < l.size())
      {
        m->pts.push_back(atoi(l.c_str() + sp + 1));
        sp = l.find(' ', sp + 1);
      }
    }
    else if (l.compare(0, 2, "m=") == 0)
      m = nullptr;
    else if (!m)
      continue;
    else if (l.compare(0, 2, "i=") == 0)
      m->title = l.substr(2);
    else if (l.compare(0, 6, "a=mid:") == 0)
      m->mid = l.substr(6);
    else if (l.compare(0, 7, "a=lang:") == 0)
      m->lang = l.substr(7);
    else if (l == "a=inactive")
      m->inactive = true;
    else if (l.compare(0, 9, "a=rtpmap:") == 0)
    {
      int pt = atoi(l.c_str() + 9);
      size_t sp = l.find(' ');
      if (sp != std::string::npos)
      {
        std::string n = Lower(l.substr(sp + 1));
        m->names[pt] = n.substr(0, n.find('/'));
      }
    }
  }
  for (auto& m2 : v)
  {
    if (m2.names.find(14) == m2.names.end() &&
        std::find(m2.pts.begin(), m2.pts.end(), 14) != m2.pts.end())
      m2.names[14] = "mpa"; // static payload type 14 (RFC 3551)
    // The format of the m-line: the server lists its stream's format first, but the title ("(AC3 5.1)") is
    // the more reliable hint (the first m-line can list Opus first). The answer keeps every passthrough
    // format of the offer (RFC 3264: it says what the client can receive, the offerer picks what it sends).
    const std::string tf = FormatOfTitle(m2.title);
    auto titleMatches = [&](const std::string& rtpName)
    {
      if (tf == "mp2" || tf == "mp3")
        return rtpName == "mpa";
      if (tf == "aac")
        return rtpName == "mpeg4-generic" || rtpName == "mp4a-latm";
      return !tf.empty() && rtpName == tf;
    };
    for (int pt : m2.pts)
    {
      auto it = m2.names.find(pt);
      if (it == m2.names.end())
        continue;
      Codec c = CodecOfRtpName(it->second);
      if (c == Codec::Unknown || c == Codec::Opus)
        continue;
      m2.keep.push_back(pt);
      if (m2.nativePt < 0 || (titleMatches(it->second) && !titleMatches(m2.names[m2.nativePt])))
      {
        m2.nativePt = pt;
        m2.native = c;
      }
    }
    if (m2.nativePt < 0)
      for (int pt : m2.pts)
      {
        auto it = m2.names.find(pt);
        if (it != m2.names.end() && CodecOfRtpName(it->second) == Codec::Opus)
        {
          m2.nativePt = pt;
          m2.native = Codec::Opus;
          m2.keep.push_back(pt);
          break;
        }
      }
    m2.type = TypeOfTitle(m2.title);
    m2.channels = ChannelsOfTitle(m2.title);
    m2.lang = m2.lang.empty() ? "" : m2.lang;
  }
  return v;
}

// smaller is better: preferred language, normal over description / clean / hearing impaired, richer codec, channels, order
std::tuple<int, int, int, int, int> RankKey(const OfferLine& l, const std::string& pref3)
{
  int lang = (!pref3.empty() && Lang3(l.lang) == pref3) ? 0 : 1;
  int type = l.type == "normal" ? 0 : (l.type == "clean" ? 1 : (l.type == "hearing-impaired" ? 2 : 3));
  int codec = l.native == Codec::Eac3 ? 0
              : l.native == Codec::Ac3  ? 1
              : (l.native == Codec::Aac || l.native == Codec::Latm) ? 2
              : l.native == Codec::Mpa  ? 3
                                        : 4;
  return std::make_tuple(lang, type, codec, -l.channels, l.order);
}
} // namespace

std::vector<AudioStream> WHEPTransport::AudioStreams()
{
  std::lock_guard<std::mutex> lk(m_setMutex);
  return m_audioSet;
}

bool WHEPTransport::RenegotiationActive()
{
  return m_renegOn;
}

// Store the track set and tell the application if the tracks (mid / codec / language) differ from before.
void WHEPTransport::PublishAudioSet(const std::vector<AudioStream>& set, const char* why, bool force)
{
  std::string sig;
  for (const auto& s : set)
    sig += s.mid + "/" + std::to_string(static_cast<int>(s.codec)) + "/" + s.lang + (s.accepted ? "" : "/x") + ";";
  bool changed;
  {
    std::lock_guard<std::mutex> lk(m_setMutex);
    changed = force || sig != m_setSig;
    m_audioSet = set;
    m_setSig = sig;
  }
  if (changed)
  {
    std::string l;
    for (const auto& s : set)
      l += " [" + s.mid + " codec " + std::to_string(static_cast<int>(s.codec)) + " ch " + std::to_string(s.channels) +
           " '" + s.lang + "' " + s.type + " '" + s.title + "']";
    Log(LOG_INFO, std::string("audio track set (") + why + "):" + (l.empty() ? " none" : l));
    if (m_onAudioSet)
      m_onAudioSet(set);
  }
}

void WHEPTransport::RenegLoop()
{
  for (;;)
  {
    std::string sdp;
    {
      std::unique_lock<std::mutex> lk(m_renegMutex);
      m_renegCv.wait(lk, [this] { return m_stopReneg || !m_offers.empty(); });
      if (m_stopReneg)
        return;
      // a newer offer supersedes the older ones (the server always offers the complete set)
      sdp = m_offers.back();
      m_offers.clear();
    }
    try
    {
      HandleOffer(sdp);
    }
    catch (const std::exception& e)
    {
      Log(LOG_WARN, std::string("audio renegotiation failed: ") + e.what());
    }
  }
}

void WHEPTransport::HandleOffer(const std::string& sdp)
{
  if (m_closing || !m_pc)
    return;
  std::vector<OfferLine> lines = ParseOfferLines(sdp);
  const std::string pref3 = Lang3(m_cfg.audioLang);
  Log(LOG_DBG, "offer of the server: " + std::to_string(lines.size()) + " audio m-lines");

  // the payload types of the offer (same numbers as the first answer in practice)
  {
    std::lock_guard<std::mutex> lk(m_mutex);
    for (const auto& l : lines)
      for (const auto& kv : l.names)
      {
        Codec c = CodecOfRtpName(kv.second);
        if (c == Codec::Unknown || m_audioPts.count(kv.first))
          continue;
        AudioFmt f;
        f.codec = c;
        f.clock = c == Codec::Mpa ? 90000 : 48000;
        m_audioPts[kv.first] = f;
      }
  }

  // decision: which m-lines are taken
  std::vector<const OfferLine*> cand;
  for (const auto& l : lines)
    if (!l.inactive && l.port != 0 && l.native != Codec::Unknown && !l.mid.empty())
      cand.push_back(&l);
  std::stable_sort(cand.begin(), cand.end(), [&](const OfferLine* a, const OfferLine* b)
                   { return RankKey(*a, pref3) < RankKey(*b, pref3); });
  if (!m_cfg.audioAccept && !m_cfg.audioAllTracks && cand.size() > 1)
    cand.resize(1);
  // With audioAccept the application decides per m-line (it lists all of them, the answer takes the wanted ones).
  std::map<std::string, const OfferLine*> accepted;
  std::map<std::string, bool> acceptFlag;
  for (const OfferLine* l : cand)
  {
    bool take = true;
    if (m_cfg.audioAccept)
    {
      AudioStream q;
      q.mid = l->mid;
      q.codec = l->native;
      q.channels = l->channels;
      q.title = l->title;
      q.type = l->type;
      q.lang = NormLang(l->lang);
      q.rank = static_cast<int>(acceptFlag.size());
      take = m_cfg.audioAccept(q);
    }
    acceptFlag[l->mid] = take;
    if (take)
      accepted[l->mid] = l;
  }

  if (m_cfg.renegDropAnswer)
  {
    Log(LOG_INFO, "test: the offer is not answered");
    return;
  }

  // the m-lines of the offer, reciprocated (the answer's m-lines)
  rtc::Description off(sdp, rtc::Description::Type::Offer);
  std::map<std::string, rtc::Description::Media> recip;
  for (int i = 0; i < off.mediaCount(); i++)
  {
    auto e = off.media(i);
    if (std::holds_alternative<rtc::Description::Media*>(e))
    {
      auto* mm = std::get<rtc::Description::Media*>(e);
      if (mm->type() == "audio")
        recip.emplace(mm->mid(), mm->reciprocate());
    }
  }
  auto describe = [&](const std::string& mid) -> rtc::Description::Media
  {
    rtc::Description::Media d = recip.at(mid);
    auto it = accepted.find(mid);
    if (it != accepted.end())
    {
      for (int p : d.payloadTypes())
        if (std::find(it->second->keep.begin(), it->second->keep.end(), p) == it->second->keep.end())
          d.removeRtpMap(p);
      d.setDirection(rtc::Description::Direction::RecvOnly);
    }
    else
      d.setDirection(rtc::Description::Direction::Inactive);
    return d;
  };
  // receiver state for the taken m-lines
  auto ensureState = [&](const std::string& mid, std::shared_ptr<rtc::Track> rt)
  {
    std::shared_ptr<Track> nt;
    {
      std::lock_guard<std::mutex> lk(m_mutex);
      if (AudioTrackByMid(mid))
        return;
      nt = std::make_shared<Track>();
      nt->type = StreamType::Audio;
      nt->codec = Codec::Opus;
      nt->clock = 48000;
      nt->st = &m_stats.audio;
      nt->waitUs = int64_t(m_cfg.reorderWaitMs) * 1000;
      nt->mid = mid;
      m_audioTrks.push_back(nt);
    }
    SetupTrack(*nt, rt);
    Log(LOG_INFO, "audio track " + mid + ": receiving");
  };
  m_rtcAudio["audio"] = m_audio->track;
  for (auto& kv : m_rtcAudio)
    if (recip.count(kv.first))
    {
      kv.second->setDescription(describe(kv.first));
      if (accepted.count(kv.first))
        ensureState(kv.first, kv.second);
    }
  m_pc->onTrack(
      [&](std::shared_ptr<rtc::Track> t)
      {
        const std::string mid = t->mid();
        if (t->description().type() != "audio" || !recip.count(mid))
          return;
        t->setDescription(describe(mid));
        m_rtcAudio[mid] = t;
        if (accepted.count(mid))
          ensureState(mid, t);
      });
  m_pc->setRemoteDescription(rtc::Description(sdp, rtc::Description::Type::Offer));
  m_pc->setLocalDescription(rtc::Description::Type::Answer);
  auto la = m_pc->localDescription();
  if (!la)
    throw std::runtime_error("no local description");
  const std::string answer = std::string(*la);

  // the track set (best first), before the media of the new m-lines can arrive
  std::vector<AudioStream> set;
  {
    for (const OfferLine* l : cand)
    {
      AudioStream as;
      as.mid = l->mid;
      as.codec = l->native;
      as.sampleRate = l->native == Codec::Mpa ? 48000 : 48000;
      as.channels = l->channels;
      as.title = l->title;
      as.type = l->type;
      as.lang = NormLang(l->lang);
      as.rank = static_cast<int>(set.size());
      as.accepted = acceptFlag[l->mid];
      set.push_back(as);
    }
  }
  {
    // formats already known from the stream (channels of the bit stream) are kept by the application
    std::string l;
    for (const auto& ln : lines)
      l += " " + ln.mid + (accepted.count(ln.mid) ? ":take" : ":no");
    Log(LOG_INFO, "audio offer answered:" + l);
  }
  PublishAudioSet(set, "answer");
  m_renegAnswered = true;

  std::string js = "{\"type\":\"answer\",\"sdp\":\"";
  for (char c : answer)
  {
    if (c == '\r')
      js += "\\r";
    else if (c == '\n')
      js += "\\n";
    else if (c == '"')
      js += "\\\"";
    else if (c == '\\')
      js += "\\\\";
    else
      js += c;
  }
  js += "\"}";
  if (m_dc && m_dc->isOpen())
    m_dc->send(js);
  Log(LOG_DBG, "ctl tx: answer (" + std::to_string(answer.size()) + " bytes)");
}

int64_t WHEPTransport::RecordingDurationMs()
{
  std::lock_guard<std::mutex> lk(m_infoMutex);
  return m_recDurationMs;
}

std::string WHEPTransport::NegotiatedSrtp()
{
  return m_srtp;
}

std::vector<AudioTrack> WHEPTransport::AudioTracks()
{
  std::lock_guard<std::mutex> lk(m_infoMutex);
  return m_audioTracks;
}

int WHEPTransport::ActiveAudioIndex()
{
  std::lock_guard<std::mutex> lk(m_infoMutex);
  return m_audioIndex;
}

bool WHEPTransport::SetAudioTrack(int index, std::string& error)
{
  Json reply;
  return Request("audio", "\"index\":" + std::to_string(index), reply, error, 3000);
}

// ---------------------------------------------------------------- timeshift

TimeshiftInfo WHEPTransport::GetTimeshift()
{
  TimeshiftInfo t;
  std::lock_guard<std::mutex> lk(m_infoMutex);
  t.available = m_subTimeshift;
  // valid: a timeshift event of the current subscription is in, the dts domain of it is known (first
  // unit emitted) and no seek is waiting for its first frame
  t.valid = m_haveTs && m_mapEpoch == m_epoch.load() && m_mapKind == 1 && !m_awaitSeg;
  if (!t.valid)
    return t;
  int64_t last = m_lastDts;
  int64_t elapsed = last == NOPTS ? 0 : last - m_tsDtsAtStatus;
  if (elapsed < 0)
    elapsed = 0;
  t.beginTicks = m_tsStartMs * 90 + m_dtsShift;
  t.endTicks = m_tsEndMs * 90 + m_dtsShift + (m_tsSpeed == 100 ? elapsed : 0); // the buffer grows with live
  t.posTicks = last == NOPTS ? m_tsPosMs * 90 + m_dtsShift : last;
  if (t.endTicks < t.posTicks)
    t.endTicks = t.posTicks;
  if (t.beginTicks > t.posTicks)
    t.beginTicks = t.posTicks;
  t.shiftMs = m_tsShiftMs;
  t.speed = m_tsSpeed;
  t.full = m_tsFull;
  return t;
}

bool WHEPTransport::TimeshiftReq(const std::string& type, const std::string& fields, Json& reply,
                                 std::string& error)
{
  if (!m_open)
  {
    error = "not connected";
    return false;
  }
  return Request(type, fields, reply, error, 3000);
}

bool WHEPTransport::Pause(std::string& error)
{
  Json r;
  bool ok = TimeshiftReq("pause", "", r, error);
  Log(ok ? LOG_INFO : LOG_WARN, std::string("ctl pause: ") + (ok ? "ok speed " + std::to_string(static_cast<int>(r.Num_("speed", 0))) : error));
  if (ok)
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_tsSpeed = 0;
  }
  return ok;
}

bool WHEPTransport::SetSpeed(int percent, std::string& error)
{
  Json r;
  bool ok = percent == 100 ? TimeshiftReq("resume", "", r, error)
                           : TimeshiftReq("speed", "\"speed\":" + std::to_string(percent), r, error);
  Log(ok ? LOG_INFO : LOG_WARN, std::string("ctl ") + (percent == 100 ? "resume" : "speed " + std::to_string(percent)) + ": " +
                                    (ok ? "ok speed " + std::to_string(static_cast<int>(r.Num_("speed", percent))) : error));
  if (ok)
  {
    int sp = static_cast<int>(r.Num_("speed", percent));
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_tsSpeed = sp;
  }
  return ok;
}

// seek / live: the reply carries the position the server continues at (stream time, ms). The dts domain
// is that stream time, so landed (the start pts for Kodi) is exactly that position. Media which is
// still on its way from before the seek is dropped (by its timeline position) until the timeline
// event of the new segment arrives.
bool WHEPTransport::SeekTicks(int64_t ticks, int64_t& landed, std::string& error)
{
  int64_t target, shift;
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    if (!m_haveTs || m_mapEpoch != m_epoch.load())
    {
      error = "no timeshift position yet";
      return false;
    }
    shift = m_dtsShift;
    target = (ticks - shift) / 90;
    int64_t endMs = m_tsEndMs, startMs = m_tsStartMs;
    if (target < startMs)
      target = startMs;
    if (!m_cfg.recordingId.empty())
    {
      if (target >= endMs)
        target = endMs > 0 ? endMs - 1 : 0; // a recording has no live edge
    }
    else if (target >= endMs - 1500)
      target = INT64_MIN; // the end: live
    m_awaitSeg = true;
    m_awaitReplied = false;
    m_awaitSegCount = m_segCounter;
    m_awaitSegUntilUs = NowUs() + 4000000;
  }
  Json r;
  bool ok = target == INT64_MIN ? TimeshiftReq("live", "", r, error)
                                : TimeshiftReq("seek", "\"time\":" + std::to_string(target), r, error);
  if (!ok)
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_awaitSeg = false;
    Log(LOG_WARN, std::string("ctl ") + (target == INT64_MIN ? "live" : "seek " + std::to_string(target) + " ms") + ": " + error);
    return false;
  }
  std::lock_guard<std::mutex> lk(m_infoMutex);
  if (m_awaitSeg)
  {
    if (m_segCounter != m_awaitSegCount && !m_segs.empty())
    {
      // its timeline event was faster than this thread
      m_awaitSeg = false;
      m_dropBeforeTl = m_segs.back().fromTl - 3000;
    }
    else if (r.Num_("pos", -1) < 0)
      m_awaitSeg = false; // already live: the server restarts nothing
    else
    {
      m_awaitReplied = true;
      m_awaitSegUntilUs = NowUs() + 1500000;
    }
  }
  int64_t posMs = static_cast<int64_t>(r.Num_("pos", -1));
  if (posMs < 0)
    posMs = target == INT64_MIN ? m_tsEndMs : target;
  landed = posMs * 90 + m_dtsShift;
  Log(LOG_INFO, std::string("ctl ") + (target == INT64_MIN ? "live" : "seek " + std::to_string(target) + " ms") + ": ok, server position " +
                    std::to_string(posMs) + " ms (buffer " + std::to_string(m_tsStartMs) + ".." + std::to_string(m_tsEndMs) +
                    " ms), landed dts " + std::to_string(landed / 90) + " ms");
  return true;
}

bool WHEPTransport::Live(std::string& error)
{
  int64_t landed;
  return SeekTicks(INT64_MAX / 4, landed, error);
}

void WHEPTransport::OnControl(const std::string& text)
{
  Json j;
  if (!ParseJson(text, j) || j.type != Json::Obj)
  {
    Log(LOG_WARN, "invalid control message");
    return;
  }
  Log(LOG_DBG, "ctl rx: " + text);
  std::string type = j.Str_("type");
  if (type == "reply")
  {
    std::lock_guard<std::mutex> lk(m_ctlMutex);
    auto it = m_pending.find(static_cast<int64_t>(j.Num_("id", -1)));
    if (it != m_pending.end())
    {
      it->second->reply = j;
      it->second->done = true;
      m_ctlCv.notify_all();
    }
    // an epoch in the tune reply is known before the first media of that channel
    if (j.Get("epoch") && j.Get("channel"))
      NewEpoch(static_cast<uint32_t>(j.Num_("epoch")));
  }
  else if (type == "start")
  {
    StartEvent ev;
    ev.epoch = static_cast<uint32_t>(j.Num_("epoch"));
    ev.channel = j.Str_("channel");
    ev.profile = j.Str_("profile");
    if (const Json* v = j.Get("video"))
    {
      ev.videoCodec = v->Str_("codec");
      ev.videoPassthrough = v->Bool_("passthrough");
      ev.videoTranscoded = v->Bool_("transcoded");
    }
    if (const Json* a = j.Get("audio"))
      ParseAudioJson(*a, ev);
    if (const Json* tr = j.Get("audio_tracks"))
      for (const auto& e : tr->a)
      {
        AudioTrack at;
        at.index = static_cast<int>(e.Num_("index", -1));
        at.codec = e.Str_("codec");
        at.lang = e.Str_("lang");
        at.type = e.Str_("type");
        at.channels = static_cast<int>(e.Num_("channels"));
        ev.audioTracks.push_back(at);
      }
    ev.timeshift = j.Bool_("timeshift");
    if (const Json* rc = j.Get("recording"))
      if (rc->type == Json::Obj)
      {
        ev.recording = true;
        ev.recordingUuid = rc->Str_("uuid");
        ev.recordingTitle = rc->Str_("title");
        ev.recordingDurationMs = static_cast<int64_t>(rc->Num_("duration_ms"));
        ev.timeshift = true; // position / range come as timeshift events (start 0, end duration)
        std::lock_guard<std::mutex> lk(m_infoMutex);
        m_recDurationMs = ev.recordingDurationMs;
      }
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      m_audioTracks = ev.audioTracks;
      m_audioIndex = ev.audioIndex;
      m_audioConfig = ev.audioConfig;
      m_audioChannels = ev.audioChannels;
      m_audioRate = ev.audioRate;
      m_subTimeshift = ev.timeshift;
      m_haveTs = false;
      m_tsSpeed = 100;
    }
 {
      const Json* a = j.Get("audio");
      if (a && a->type == Json::Obj)
        ApplyAudioMeta(ev.audioMid.empty() ? "audio" : ev.audioMid, *a);
    }
    ApplyAnchors(j, true);
    m_audioGen++;
    Log(LOG_INFO, "start: epoch " + std::to_string(ev.epoch) + " channel " + ev.channel + " video " +
                      (ev.videoCodec.empty() ? "none" : ev.videoCodec) + (ev.videoTranscoded ? " (transcoded)" : "") +
                      ", audio " + (ev.audioCodec.empty() ? "none" : ev.audioCodec + " pt " + std::to_string(ev.audioPt) +
                                                                          " ch " + std::to_string(ev.audioChannels) +
                                                                          " lang '" + ev.audioLang + "'" +
                                                                          (ev.audioTranscoded ? " (transcoded)" : " (passthrough)")) +
                      ", " + std::to_string(ev.audioTracks.size()) + " audio tracks, timeshift " +
                      (ev.timeshift ? "yes" : "no"));
    NewEpoch(ev.epoch);
    if (m_onStart)
      m_onStart(ev);
    // the fast-start track (the only one until the renegotiation is through)
    {
      std::vector<AudioStream> one;
      Codec c = CodecOfName(ev.audioCodec);
      if (c != Codec::Unknown)
      {
        AudioStream as;
        as.mid = ev.audioMid.empty() ? "audio" : ev.audioMid;
        as.codec = c;
        as.channels = ev.audioChannels;
        as.sampleRate = (ev.audioRate == 0 || ev.audioRate == 90000) ? 48000 : ev.audioRate;
        as.lang = NormLang(ev.audioLang);
        as.type = ev.audioType;
        as.index = ev.audioIndex;
        one.push_back(as);
      }
      PublishAudioSet(one, "start", true);
    }
  }
  else if (type == "audio")
  {
    StartEvent ev;
    ev.audioEvent = true;
    ev.epoch = static_cast<uint32_t>(j.Num_("epoch"));
    if (const Json* a = j.Get("audio"))
      ParseAudioJson(*a, ev);
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      m_audioIndex = ev.audioIndex;
      m_audioConfig = ev.audioConfig;
      m_audioChannels = ev.audioChannels;
      m_audioRate = ev.audioRate;
      ev.audioTracks = m_audioTracks;
      ev.timeshift = m_subTimeshift;
    }
 {
      const Json* a = j.Get("audio");
      if (a && a->type == Json::Obj)
        ApplyAudioMeta(ev.audioMid.empty() ? "audio" : ev.audioMid, *a);
    }
    ApplyAnchors(j, false);
    m_audioGen++;
    Log(LOG_INFO, "audio switched: " + ev.audioCodec + " pt " + std::to_string(ev.audioPt) + " index " +
                      std::to_string(ev.audioIndex) + " lang '" + ev.audioLang + "' ch " +
                      std::to_string(ev.audioChannels));
    if (m_onStart)
      m_onStart(ev);
    // a track of the set changed (format / language): the set is updated, a change of the set is reported
    {
      std::vector<AudioStream> set;
      {
        std::lock_guard<std::mutex> lk(m_setMutex);
        set = m_audioSet;
      }
      const std::string mid = ev.audioMid.empty() ? "audio" : ev.audioMid;
      Codec c = CodecOfName(ev.audioCodec);
      bool found = false;
      for (auto& as : set)
        if (as.mid == mid)
        {
          found = true;
          if (c != Codec::Unknown)
            as.codec = c;
          if (!ev.audioLang.empty())
            as.lang = NormLang(ev.audioLang);
          as.type = ev.audioType;
          as.index = ev.audioIndex;
          if (ev.audioChannels > 0)
            as.channels = ev.audioChannels;
        }
      if (!found && c != Codec::Unknown && !m_renegOn)
      {
        AudioStream as;
        as.mid = mid;
        as.codec = c;
        as.channels = ev.audioChannels;
        as.sampleRate = (ev.audioRate == 0 || ev.audioRate == 90000) ? 48000 : ev.audioRate;
        as.lang = NormLang(ev.audioLang);
        as.type = ev.audioType;
        as.index = ev.audioIndex;
        set.clear(); // without renegotiation: one track at a time
        set.push_back(as);
      }
      if (found || !m_renegOn)
        PublishAudioSet(set, "audio event");
    }
  }
  else if (type == "offer")
  {
    if (!m_renegOn)
      Log(LOG_WARN, "offer of the server ignored (renegotiation was not accepted)");
    else
    {
      {
        std::lock_guard<std::mutex> lk(m_renegMutex);
        m_offers.push_back(j.Str_("sdp"));
      }
      m_renegCv.notify_all();
    }
  }
  else if (type == "timeshift")
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    auto ms = [&](const char* k, int64_t& v) -> bool
    {
      const Json* x = j.Get(k);
      if (!x || x->type != Json::Num)
        return false;
      v = static_cast<int64_t>(x->n);
      return true;
    };
    int64_t pos = 0;
    ms("start", m_tsStartMs);
    ms("end", m_tsEndMs);
    ms("shift", m_tsShiftMs);
    m_tsFull = j.Bool_("full");
    m_tsSpeed = static_cast<int>(j.Num_("speed", 100));
    int64_t last = m_lastDts;
    if (ms("pos", pos))
      m_tsPosMs = pos;
    m_tsDtsAtStatus = last == NOPTS ? 0 : last;
    m_haveTs = true;
    Log(LOG_DBG, "timeshift event: buffer " + std::to_string(m_tsStartMs) + ".." + std::to_string(m_tsEndMs) + " ms pos " +
                     std::to_string(m_tsPosMs) + " shift " + std::to_string(m_tsShiftMs) + " speed " + std::to_string(m_tsSpeed));
  }
  else if (type == "seeked")
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_tsPosMs = static_cast<int64_t>(j.Num_("pos"));
    Log(LOG_INFO, "event seeked: server position " + std::to_string(m_tsPosMs) + " ms");
  }
  else if (type == "timeline")
  {
    TlSeg sg;
    sg.epoch = static_cast<uint32_t>(j.Num_("epoch"));
    sg.fromTl = static_cast<int64_t>(j.Num_("from_tl"));
    sg.pts0 = static_cast<int64_t>(j.Num_("pts0"));
    sg.rate = static_cast<int>(j.Num_("rate", 100));
    sg.dir = static_cast<int>(j.Num_("dir", 1));
    if (sg.rate <= 0)
      sg.rate = 100;
    if (sg.dir == 0)
      sg.dir = 1;
    std::lock_guard<std::mutex> lk(m_infoMutex);
    sg.id = ++m_segCounter;
    m_segs.push_back(sg);
    if (m_segs.size() > 16)
      m_segs.erase(m_segs.begin());
    if (m_awaitSeg && m_awaitReplied)
    {
      // the first frame of the position after the seek: everything on the timeline before it is stale
      m_awaitSeg = false;
      m_dropBeforeTl = sg.fromTl - 3000;
    }
    Log(LOG_INFO, "event timeline: epoch " + std::to_string(sg.epoch) + " from_tl " + std::to_string(sg.fromTl / 90) +
                      " ms, source time at tl 0: " + std::to_string(sg.pts0 / 90) + " ms, rate " + std::to_string(sg.rate) + " dir " +
                      std::to_string(sg.dir) + " (segment " + std::to_string(sg.id) + ")");
  }
  else if (type == "speed")
  {
    int sp = static_cast<int>(j.Num_("speed", 100));
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      m_tsSpeed = sp;
    }
    Log(LOG_INFO, "event speed: " + std::to_string(sp));
  }
  else if (type == "stop")
  {
    if (m_onStop)
      m_onStop(j.Str_("reason"));
  }
  else if (type == "eof")
  {
    Log(LOG_INFO, "event eof: end of the recording");
    m_eof = true;
    if (m_onStop)
      m_onStop("eof");
  }
}

void WHEPTransport::NewEpoch(uint32_t epoch)
{
  std::lock_guard<std::mutex> lk(m_mutex);
  if (epoch == m_curEpoch)
    return;
  m_curEpoch = epoch;
  m_epoch = epoch;
  // restart the video at the next keyframe of the new channel
  Track& t = *m_video;
  t.au.clear();
  t.auActive = false;
  t.fuActive = false;
  t.pending.clear();
  m_waitKey = true;
  t.keyWaitSince = NowUs();
  m_video->loggedFirst = false;
  for (auto& a : m_audioTrks)
    a->loggedFirst = false;
}

std::vector<WHEPTransport::Track*> WHEPTransport::AllTracks()
{
  std::vector<Track*> v{m_video.get()};
  for (auto& a : m_audioTrks)
    v.push_back(a.get());
  return v;
}

WHEPTransport::Track* WHEPTransport::AudioTrackByMid(const std::string& mid)
{
  for (auto& a : m_audioTrks)
    if (a->mid == mid)
      return a.get();
  return nullptr;
}

bool WHEPTransport::Tune(const std::string& channel, const std::string& profile, std::string& error,
                         int timeoutMs, bool* prepared, bool wantTimeshift, bool* sameEpoch)
{
  if (sameEpoch)
    *sameEpoch = false;
  const uint32_t prevEpoch = m_epoch;
  bool prevWaitKey;
  std::string f = "\"channel\":" + JsonEscape(channel);
  if (wantTimeshift)
    f += ",\"timeshift\":true";
  if (!profile.empty())
    f += ",\"profile\":" + JsonEscape(profile);
  Json reply;
  m_tuned = true;
  int64_t prevKeyWait;
  {
    std::lock_guard<std::mutex> lk(m_mutex);
    prevWaitKey = m_waitKey;
    prevKeyWait = m_video->keyWaitSince;
    m_waitKey = true;
    m_video->keyWaitSince = NowUs();
  }
  bool ok = Request("tune", f, reply, error, timeoutMs);
  if (ok && wantTimeshift && reply.Get("epoch") && static_cast<uint32_t>(reply.Num_("epoch")) == prevEpoch && prevEpoch != 0)
  {
    // The channel plays already with a timeshift buffer: the server keeps the subscription (same epoch,
    // no start event, the media goes on). Nothing to wait for.
    {
      std::lock_guard<std::mutex> lk(m_mutex);
      m_waitKey = prevWaitKey;
      m_video->keyWaitSince = prevKeyWait;
    }
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      m_subTimeshift = true;
    }
    if (sameEpoch)
      *sameEpoch = true;
    Log(LOG_INFO, "tune with timeshift: the subscription goes on (same epoch " + std::to_string(prevEpoch) + ")");
  }
  if (prepared)
    *prepared = ok && reply.Bool_("prepared");
  return ok;
}

void WHEPTransport::Prepare(const std::vector<std::string>& channels)
{
  if (!m_open)
    return; // (an empty list withdraws the prepared channels)
  std::string f = "\"channels\":[";
  for (size_t i = 0; i < channels.size() && i < 2; i++)
    f += (i ? "," : "") + JsonEscape(channels[i]);
  f += "]";
  SendNoWait("prepare", f);
}

bool WHEPTransport::Ping(int timeoutMs)
{
  Json reply;
  std::string err;
  if (Request("ping", "", reply, err, timeoutMs))
    return true;
  // an error reply (unknown request) is an answer too
  return err != "timeout" && err != "control channel closed" && m_open;
}

void WHEPTransport::Stop()
{
  if (m_open)
    SendNoWait("stop", "");
}

void WHEPTransport::Close()
{
  if (m_closing.exchange(true))
    return;
  bool wasOpen = m_open.exchange(false);
  m_ctlCv.notify_all();
  {
    std::lock_guard<std::mutex> lk(m_workMutex);
    m_stopWorker = true;
  }
  m_workCv.notify_all();
  if (m_worker.joinable())
    m_worker.join();
  {
    std::lock_guard<std::mutex> lk(m_renegMutex);
    m_stopReneg = true;
  }
  m_renegCv.notify_all();
  if (m_renegThread.joinable())
    m_renegThread.join();
  m_renegOn = false;
  if (!m_sessionPath.empty() && wasOpen)
  {
    int status = 0;
    std::string resp, err;
    std::map<std::string, std::string> hdr;
    AuthExchange("DELETE", m_sessionPath, "", "", status, resp, hdr, err);
    Log(LOG_DBG, "DELETE " + m_sessionPath + " -> " + std::to_string(status));
  }
  m_sessionPath.clear();
  try
  {
    if (m_video->track)
      m_video->track->onMessage(nullptr);
    for (auto& a : m_audioTrks)
      if (a->track)
        a->track->onMessage(nullptr);
    if (m_dc)
    {
      m_dc->onMessage(nullptr);
      m_dc->onOpen(nullptr);
      m_dc->onClosed(nullptr);
    }
    if (m_pc)
    {
      m_pc->onStateChange(nullptr);
      m_pc->onGatheringStateChange(nullptr);
      m_pc->close();
    }
  }
  catch (...)
  {
  }
  m_dc.reset();
  m_video->track.reset();
  for (auto& a : m_audioTrks)
  {
    a->track.reset();
    a->rr.reset();
  }
  m_rtcAudio.clear();
  m_video->rr.reset();
  m_pc.reset();
  {
    std::lock_guard<std::mutex> lk(g_logMutex);
    g_logCb = nullptr;
  }
}

VideoInfo WHEPTransport::GetVideoInfo()
{
  std::lock_guard<std::mutex> lk(m_mutex);
  return m_videoInfo;
}

Stats WHEPTransport::GetStats()
{
  std::lock_guard<std::mutex> lk(m_mutex);
  return m_stats;
}

// ---------------------------------------------------------------- RTP receive path

void WHEPTransport::SendNack(Track& t, const std::vector<uint32_t>& seqs)
{
  if (seqs.empty() || !t.haveSsrc || !t.track)
    return;
  std::vector<uint8_t> pkt = {0x81, 205, 0, 0};
  auto put32 = [&](uint32_t v)
  {
    pkt.push_back(static_cast<uint8_t>(v >> 24));
    pkt.push_back(static_cast<uint8_t>(v >> 16));
    pkt.push_back(static_cast<uint8_t>(v >> 8));
    pkt.push_back(static_cast<uint8_t>(v));
  };
  put32(0x74766863); // our (receiver) ssrc
  put32(t.ssrc);
  size_t i = 0, fci = 0;
  while (i < seqs.size() && fci < 16)
  {
    uint16_t pid = static_cast<uint16_t>(seqs[i]);
    uint16_t blp = 0;
    size_t j = i + 1;
    while (j < seqs.size())
    {
      uint16_t d = static_cast<uint16_t>(seqs[j] - pid);
      if (d < 1 || d > 16)
        break;
      blp |= static_cast<uint16_t>(1u << (d - 1));
      j++;
    }
    pkt.push_back(pid >> 8);
    pkt.push_back(pid & 0xff);
    pkt.push_back(blp >> 8);
    pkt.push_back(blp & 0xff);
    fci++;
    i = j;
  }
  size_t words = pkt.size() / 4 - 1;
  pkt[2] = static_cast<uint8_t>(words >> 8);
  pkt[3] = static_cast<uint8_t>(words);
  try
  {
    if (t.rr)
      t.rr->SendRaw(pkt);
  }
  catch (...)
  {
  }
}

void WHEPTransport::RequestKeyframe(Track& t)
{
  try
  {
    if (t.track)
      t.track->requestKeyframe();
  }
  catch (...)
  {
  }
}

void WHEPTransport::OnRtp(Track& t, const uint8_t* d, size_t len)
{
  if (m_closing || len < 12 || (d[0] >> 6) != 2)
    return;
  uint8_t pt = d[1] & 0x7f;
  if (pt >= 72 && pt <= 76) // RTCP that slipped through
    return;
  RtpPacket p;
  p.pt = pt;
  p.marker = (d[1] & 0x80) != 0;
  p.seq = static_cast<uint16_t>((d[2] << 8) | d[3]);
  p.ts = (static_cast<uint32_t>(d[4]) << 24) | (static_cast<uint32_t>(d[5]) << 16) | (d[6] << 8) | d[7];
  uint32_t ssrc = (static_cast<uint32_t>(d[8]) << 24) | (static_cast<uint32_t>(d[9]) << 16) | (d[10] << 8) | d[11];
  size_t hl = 12 + 4 * static_cast<size_t>(d[0] & 0x0f);
  if (hl > len)
    return;
  if (d[0] & 0x10)
  {
    if (hl + 4 > len)
      return;
    uint16_t prof = static_cast<uint16_t>((d[hl] << 8) | d[hl + 1]);
    size_t el = 4 * static_cast<size_t>((d[hl + 2] << 8) | d[hl + 3]);
    if (hl + 4 + el > len)
      return;
    if (prof == 0xBEDE && m_ptsExtId > 0 && t.type == StreamType::Video)
    {
      size_t q = hl + 4, e = q + el;
      while (q < e)
      {
        if (d[q] == 0)
        {
          q++;
          continue;
        }
        int id = d[q] >> 4, l = (d[q] & 15) + 1;
        if (q + 1 + static_cast<size_t>(l) > e)
          break;
        if (id == m_ptsExtId && l == 3)
        {
          int32_t v = (d[q + 1] << 16) | (d[q + 2] << 8) | d[q + 3];
          if (v & 0x800000)
            v -= 0x1000000;
          p.hasPtsOff = true;
          p.ptsOff = v;
        }
        q += 1 + static_cast<size_t>(l);
      }
    }
    hl += 4 + el;
  }
  size_t padding = (d[0] & 0x20) ? d[len - 1] : 0;
  if (hl + padding > len)
    return;
  p.payload.assign(d + hl, d + len - padding);
  p.arrival = NowUs();
  m_lastRtpUs = p.arrival;
  if (!t.haveSsrc)
  {
    t.ssrc = ssrc;
    t.haveSsrc = true;
  }
  else if (ssrc != t.ssrc)
    return;

  OutBox out;
  {
    std::lock_guard<std::mutex> lk(m_mutex);
    int64_t now = p.arrival;
    if (m_cfg.simulateLoss > 0 &&
        (t.simBurstLeft > 0 || std::uniform_real_distribution<double>(0, 1)(m_rng) < m_cfg.simulateLoss))
    {
      if (t.simBurstLeft > 0)
        t.simBurstLeft--;
      else if (m_cfg.simulateBurst > 1)
        t.simBurstLeft = m_cfg.simulateBurst - 1;
      t.st->simDropped++;
      t.st->rtpPackets++;
      if (t.simStash.size() > 1024)
        t.simStash.erase(t.simStash.begin());
      t.simStash[p.seq] = std::move(p);
    }
    else if (m_cfg.simulateReorder > 0 && !t.held &&
             std::uniform_real_distribution<double>(0, 1)(m_rng) < m_cfg.simulateReorder)
    {
      t.st->simReordered++;
      t.held.reset(new RtpPacket(std::move(p)));
    }
    else
    {
      PushRtp(t, std::move(p), out, now);
      if (t.held)
      {
        std::unique_ptr<RtpPacket> h = std::move(t.held);
        PushRtp(t, std::move(*h), out, now);
      }
    }
  }
  FlushOut(out);
}

void WHEPTransport::FlushOut(OutBox& out)
{
  if (m_closing)
    return;
  SendNack(*m_video, out.nackV);
  for (auto& n : out.nackA)
    SendNack(*static_cast<Track*>(n.first), n.second);
  if (out.pli)
    RequestKeyframe(*m_video);
}

// one compact line per minute (info level), also useful on the device
void WHEPTransport::LogStats(int64_t now)
{
  if (!m_lastStatsUs)
  {
    m_lastStatsUs = now;
    return;
  }
  if (now - m_lastStatsUs < 60000000)
    return;
  m_lastStatsUs = now;
  auto line = [](const char* n, const StreamStats& c, const StreamStats& p)
  {
    char b[256];
    snprintf(b, sizeof(b),
             " %s: rx %" PRIu64 " lost %" PRIu64 " recovered(nack) %" PRIu64 " reordered %" PRIu64 " dup %" PRIu64
             " late %" PRIu64 " nack-sent %" PRIu64 " drop-units %" PRIu64 " pli %" PRIu64 " jitter-buf %d ms;",
             n, c.rtpPackets - p.rtpPackets, c.lost - p.lost, c.retransmitsReceived - p.retransmitsReceived,
             c.reorderedRecovered - p.reorderedRecovered, c.dups - p.dups, c.lateDropped - p.lateDropped,
             c.nackSent - p.nackSent, c.droppedUnits - p.droppedUnits, c.pliSent - p.pliSent, c.waitMs);
    return std::string(b);
  };
  Log(LOG_INFO, "rx stats (last 60 s):" + line("video", m_stats.video, m_prevStats.video) +
                    line("audio", m_stats.audio, m_prevStats.audio));
  m_prevStats = m_stats;
}

void WHEPTransport::WorkerLoop()
{
  for (;;)
  {
    {
      std::unique_lock<std::mutex> lk(m_workMutex);
      m_workCv.wait_for(lk, std::chrono::milliseconds(2), [this] { return m_stopWorker; });
      if (m_stopWorker)
        break;
    }
    OutBox out;
    {
      std::lock_guard<std::mutex> lk(m_mutex);
      int64_t now = NowUs();
      LogStats(now);
      for (Track* t : AllTracks())
      {
        // a new sender report: re-sync the time base if it moved by more than 20 ms
        if (t->haveSync && t->rr && now - t->lastResyncCheck > 500000)
        {
          t->lastResyncCheck = now;
          auto sy = t->rr->getSyncTimestamps();
          if (sy.ntpTimestamp != 0 && std::string(t->syncSrc) == "RTCP SR" && sy.ntpTimestamp != t->lastSrNtp)
          {
            t->lastSrNtp = sy.ntpTimestamp;
            int64_t ntpUs = static_cast<int64_t>(sy.ntpTimestamp >> 32) * 1000000 +
                            static_cast<int64_t>(((sy.ntpTimestamp & 0xffffffffull) * 1000000) >> 32);
            int32_t dts = static_cast<int32_t>(t->firstTs - static_cast<uint32_t>(sy.rtpTimestamp));
            int64_t t0 = ntpUs + static_cast<int64_t>(dts) * 1000000 / t->clock;
            int64_t d = t0 - t->t0us;
            // only a shift that two consecutive reports agree on (a single SR is noisy: it carries the
            // time of sending of the last packet)
            if (std::llabs(d) > 20000 && std::llabs(d) < 500000)
            {
              if (t->resyncCand != 0 && std::llabs(d - t->resyncCand) < 15000)
              {
                Log(LOG_INFO, std::string(t->type == StreamType::Video ? "video" : "audio") +
                                  " time base re-synchronized by " + std::to_string(d / 1000) + " ms (RTCP SR)");
                t->t0us = t0;
                t->resyncCand = 0;
              }
              else
                t->resyncCand = d;
            }
            else
              t->resyncCand = 0;
          }
        }
        if (t->held && now - t->held->arrival > int64_t(m_cfg.simulateReorderMs) * 1000)
        {
          std::unique_ptr<RtpPacket> h = std::move(t->held);
          PushRtp(*t, std::move(*h), out, now);
        }
        for (size_t i = 0; i < t->simDue.size();)
        {
          if (t->simDue[i].first <= now)
          {
            RtpPacket rp = std::move(t->simDue[i].second);
            t->simDue.erase(t->simDue.begin() + static_cast<long>(i));
            PushRtp(*t, std::move(rp), out, now);
          }
          else
            i++;
        }
        if (t->started)
          DrainTrack(*t, out, now);
        if (!t->pending.empty() && Ready(*t, now))
        {
          while (!t->pending.empty())
          {
            Track::Out o = std::move(t->pending.front());
            t->pending.pop_front();
            FinalizeUnit(*t, std::move(o.pkt), o.ext, o.hasOff, o.off);
          }
        }
      }
      Track& v = *m_video;
      if (m_waitKey && v.keyWaitSince && now - v.keyWaitSince > 300000 && now - v.lastPli >= 500000 && v.started)
      {
        v.lastPli = now;
        v.st->pliSent++;
        out.pli = true;
      }
    }
    FlushOut(out);
  }
}

void WHEPTransport::PushRtp(Track& t, RtpPacket&& p, OutBox& out, int64_t now)
{
  StreamStats& st = *t.st;
  st.rtpPackets++;
  st.rtpBytes += p.payload.size();
  if (!t.firstArrival)
    t.firstArrival = now;
  if (t.type == StreamType::Video && !m_video->keyWaitSince)
    m_video->keyWaitSince = now;
  int64_t ext;
  if (!t.started)
  {
    t.started = true;
    ext = (int64_t(16) << 16) + p.seq;
    t.highExt = t.nextExt = ext;
  }
  else
  {
    int16_t dd = static_cast<int16_t>(p.seq - static_cast<uint16_t>(t.highExt));
    ext = t.highExt + dd;
    if (ext > t.highExt)
      t.highExt = ext;
  }
  if (ext < t.nextExt || t.buf.count(ext))
  {
    if (t.givenUp.erase(ext))
    {
      // it came after the gap was skipped: the reorder buffer was too short
      st.lateDropped++;
      t.waitUs = std::min<int64_t>(t.waitUs + 20000, int64_t(m_cfg.reorderMaxMs) * 1000);
    }
    else
      st.dups++;
    st.late = st.dups + st.lateDropped;
    return;
  }
  auto nit = t.nacks.find(ext);
  if (nit != t.nacks.end())
  {
    st.retransmitsReceived++;
    int64_t rtt = now - nit->second.last;
    if (rtt > 0 && rtt < 1000000)
      t.rttUs = (t.rttUs * 7 + rtt) / 8;
    t.nacks.erase(nit);
  }
  else if (ext != t.nextExt)
  {
    // arrives ahead of order: a gap opens
  }
  else if (!t.buf.empty())
  {
    st.reorderedRecovered++;
    if (t.gapSince && now - t.gapSince > t.waitUs * 3 / 4) // nearly too late: wait longer next time
      t.waitUs = std::min<int64_t>(t.waitUs + 10000, int64_t(m_cfg.reorderMaxMs) * 1000);
  }
  t.buf.emplace(ext, std::move(p));
  DrainTrack(t, out, now);
}

void WHEPTransport::DrainTrack(Track& t, OutBox& out, int64_t now)
{
  StreamStats& st = *t.st;
  const int64_t minWait = int64_t(m_cfg.reorderWaitMs) * 1000;
  for (;;)
  {
    while (!t.buf.empty() && t.buf.begin()->first == t.nextExt)
    {
      auto it = t.buf.begin();
      RtpPacket pk = std::move(it->second);
      t.buf.erase(it);
      t.nextExt++;
      t.gapSince = 0;
      bool disc = t.disc;
      t.disc = false;
      if ((++t.delivered & 255) == 0 && t.waitUs > minWait) // shrink slowly
        t.waitUs = std::max(minWait, t.waitUs - 2000);
      DeliverRtp(t, std::move(pk), disc, out, now);
    }
    st.waitMs = static_cast<int>(t.waitUs / 1000);
    if (t.buf.empty())
    {
      t.gapSince = 0;
      break;
    }
    int64_t first = t.buf.begin()->first;
    int64_t missing = first - t.nextExt;
    if (!t.gapSince)
    {
      t.gapSince = now;
      t.lastNack = 0;
    }
    const int64_t age = now - t.gapSince;
    bool giveUp = missing > 2000 || t.buf.size() > 1000 || age >= t.waitUs;
    if (!giveUp)
    {
      // NACK only after the reordering window, each number at most twice, the second try after a
      // retransmit timeout (round trip + 20 ms)
      if (m_cfg.sendNack && age >= int64_t(m_cfg.nackDelayMs) * 1000)
      {
        const int64_t rto = t.rttUs + 20000;
        std::vector<uint32_t>* vp = &out.nackV;
        if (t.type != StreamType::Video)
        {
          for (auto& n : out.nackA)
            if (n.first == &t)
              vp = &n.second;
          if (vp == &out.nackV)
          {
            out.nackA.emplace_back(&t, std::vector<uint32_t>());
            vp = &out.nackA.back().second;
          }
        }
        auto& v = *vp;
        for (int64_t e = t.nextExt; e < first && e < t.nextExt + 64; e++)
        {
          auto nit = t.nacks.find(e);
          if (nit != t.nacks.end() && (nit->second.tries >= 2 || now - nit->second.last < rto))
            continue;
          Track::NackState& ns = t.nacks[e];
          ns.tries++;
          ns.last = now;
          v.push_back(static_cast<uint16_t>(e));
          st.nackSent++;
          auto sit = t.simStash.find(static_cast<uint16_t>(e));
          if (sit != t.simStash.end() &&
              std::uniform_real_distribution<double>(0, 1)(m_rng) >= m_cfg.simulateLoss)
          {
            t.simDue.emplace_back(now + 8000, std::move(sit->second)); // 8 ms "round trip"
            t.simStash.erase(sit);
          }
        }
      }
      break;
    }
    st.lost += static_cast<uint64_t>(missing);
    for (int64_t e = t.nextExt; e < first && t.givenUp.size() < 4096; e++)
      t.givenUp.insert(e);
    while (t.givenUp.size() > 512)
      t.givenUp.erase(t.givenUp.begin());
    t.nextExt = first;
    t.disc = true;
    t.gapSince = 0;
    t.nacks.erase(t.nacks.begin(), t.nacks.lower_bound(first));
  }
}

void WHEPTransport::DeliverRtp(Track& t, RtpPacket&& p, bool disc, OutBox& out, int64_t now)
{
  if (t.type == StreamType::Audio && p.pt != t.curPt)
  {
    if (!m_audioPts.count(p.pt))
      return; // not a payload type of the answer
    SetAudioPt(t, p.pt);
  }
  // unwrapped RTP time
  int64_t ext;
  if (!t.haveTs)
  {
    t.haveTs = true;
    t.firstTs = t.lastTs = p.ts;
    t.extTs = 0;
  }
  else
  {
    t.extTs += static_cast<int32_t>(p.ts - t.lastTs);
    t.lastTs = p.ts;
  }
  ext = t.extTs;
  if (t.type == StreamType::Video)
  {
    DepacketizeVideo(t, p, ext, disc, out, now);
    return;
  }
  if (p.payload.empty())
    return;
  if (disc)
  {
    // a lost packet: drop the partial frame, no stall (the next frame starts cleanly)
    t.abuf.clear();
    t.abufOk = false;
    t.fragGot = t.fragTotal = 0;
    t.auSize = 0;
  }
  DepacketizeAudio(t, p, ext, out, now);
}

// ---- audio

namespace
{
const int kAacRates[13] = {96000, 88200, 64000, 48000, 44100, 32000, 24000, 22050, 16000, 12000, 11025, 8000, 7350};

int HexVal(char c)
{
  return c >= '0' && c <= '9' ? c - '0' : (c >= 'a' && c <= 'f' ? c - 'a' + 10 : (c >= 'A' && c <= 'F' ? c - 'A' + 10 : 0));
}

std::vector<uint8_t> FromHex(const std::string& h)
{
  std::vector<uint8_t> v;
  for (size_t i = 0; i + 1 < h.size(); i += 2)
    v.push_back(static_cast<uint8_t>(HexVal(h[i]) * 16 + HexVal(h[i + 1])));
  return v;
}

uint32_t GetBits(const uint8_t* d, size_t n, size_t pos, int cnt)
{
  uint32_t v = 0;
  for (int i = 0; i < cnt; i++)
  {
    size_t b = pos + static_cast<size_t>(i);
    v = (v << 1) | (b / 8 < n ? (d[b / 8] >> (7 - (b & 7))) & 1u : 0u);
  }
  return v;
}

// AC-3 frame header: channels (incl. LFE), sample rate, frame size (bytes, 0 unknown)
bool Ac3Info(const uint8_t* d, size_t n, int& ch, int& rate, size_t& size)
{
  static const int chTab[8] = {2, 1, 2, 3, 3, 4, 4, 5};
  static const uint16_t w48[38] = {64,  64,  80,  80,  96,  96,  112, 112, 128, 128, 160, 160, 192, 192, 224,
                                   224, 256, 256, 320, 320, 384, 384, 448, 448, 512, 512, 640, 640, 768, 768,
                                   896, 896, 1024, 1024, 1152, 1152, 1280, 1280};
  if (n < 8 || d[0] != 0x0b || d[1] != 0x77)
    return false;
  int fscod = d[4] >> 6, frmsiz = d[4] & 63;
  if (fscod == 3 || frmsiz > 37)
    return false;
  size_t bit = 5 * 8 + 0; // byte 5: bsid(5) bsmod(3); acmod follows at byte 6
  uint32_t acmod = GetBits(d, n, 48, 3);
  size_t pos = 51;
  if ((acmod & 1) && acmod != 1)
    pos += 2;
  if (acmod & 4)
    pos += 2;
  if (acmod == 2)
    pos += 2;
  uint32_t lfe = GetBits(d, n, pos, 1);
  (void)bit;
  ch = chTab[acmod] + static_cast<int>(lfe);
  rate = fscod == 0 ? 48000 : (fscod == 1 ? 44100 : 32000);
  size = fscod == 0 ? w48[frmsiz] * 2u : 0; // other rates: no split
  return true;
}

// E-AC-3: independent substream header
bool Eac3Info(const uint8_t* d, size_t n, int& ch, int& rate, size_t& size, bool& indep)
{
  static const int chTab[8] = {2, 1, 2, 3, 3, 4, 4, 5};
  if (n < 6 || d[0] != 0x0b || d[1] != 0x77)
    return false;
  int strmtyp = d[2] >> 6;
  indep = strmtyp != 1;
  size = ((static_cast<size_t>(d[2] & 7) << 8 | d[3]) + 1) * 2;
  int fscod = d[4] >> 6;
  uint32_t acmod = (d[4] >> 1) & 7, lfe = d[4] & 1;
  if (fscod == 3)
  {
    int f2 = (d[4] >> 4) & 3;
    rate = f2 == 0 ? 24000 : (f2 == 1 ? 22050 : 16000);
    acmod = (d[4] >> 1) & 7;
  }
  else
    rate = fscod == 0 ? 48000 : (fscod == 1 ? 44100 : 32000);
  ch = chTab[acmod] + static_cast<int>(lfe);
  return true;
}

// MPEG audio: sample rate, channels, frame size
bool MpaInfo(const uint8_t* d, size_t n, int& ch, int& rate, size_t& size)
{
  static const int br1[3][15] = {{0, 32, 64, 96, 128, 160, 192, 224, 256, 288, 320, 352, 384, 416, 448},
                                 {0, 32, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 384},
                                 {0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320}};
  static const int br2[2][15] = {{0, 32, 48, 56, 64, 80, 96, 112, 128, 144, 160, 176, 192, 224, 256},
                                 {0, 8, 16, 24, 32, 40, 48, 56, 64, 80, 96, 112, 128, 144, 160}};
  static const int rates[3] = {44100, 48000, 32000};
  if (n < 4 || d[0] != 0xff || (d[1] & 0xe0) != 0xe0)
    return false;
  int ver = (d[1] >> 3) & 3; // 3 MPEG1, 2 MPEG2, 0 MPEG2.5
  int layer = 4 - ((d[1] >> 1) & 3); // 1..3
  int bri = d[2] >> 4, sri = (d[2] >> 2) & 3, pad = (d[2] >> 1) & 1;
  if (ver == 1 || layer == 4 || bri == 0 || bri == 15 || sri == 3)
    return false;
  rate = rates[sri] >> (ver == 3 ? 0 : (ver == 2 ? 1 : 2));
  int br = ver == 3 ? br1[layer - 1][bri] : br2[layer == 1 ? 0 : 1][bri];
  if (layer == 1)
    size = static_cast<size_t>((12 * br * 1000 / rate + pad) * 4);
  else if (layer == 3 && ver != 3)
    size = static_cast<size_t>(72 * br * 1000 / rate + pad);
  else
    size = static_cast<size_t>(144 * br * 1000 / rate + pad);
  ch = ((d[3] >> 6) == 3) ? 1 : 2;
  return true;
}
} // namespace

void WHEPTransport::SetAudioPt(Track& t, int pt)
{
  const AudioFmt& f = m_audioPts[pt];
  const bool first = t.curPt < 0;
  if (!first && t.haveSync && f.clock != t.clock)
  {
    // the RTP clock changes with the format (the server continues the timestamps): keep the time line
    t.t0us += t.extTs * 1000000 / t.clock;
    t.extTs = 0;
    t.firstTs = t.lastTs;
  }
  else if (!first && t.anchorValid && f.clock != t.clock)
  {
    t.extTs = 0;
    t.firstTs = t.lastTs; // the anchor of the audio event is relative to the new clock
  }
  Log(LOG_INFO, "audio payload type " + std::to_string(pt) + ": codec " + std::to_string(static_cast<int>(f.codec)) +
                    " clock " + std::to_string(f.clock) + (first ? "" : " (changed)"));
  t.curPt = pt;
  t.codec = f.codec;
  t.clock = f.clock;
  t.abuf.clear();
  t.abufOk = false;
  t.fragGot = t.fragTotal = 0;
  t.auSize = 0;
  t.audioGen = ~m_audioGen.load(); // re-read the config of the event
}

void WHEPTransport::EmitAudioFrame(Track& t, std::vector<uint8_t>&& frame, int64_t ext, int64_t arrival, int64_t now)
{
  if (frame.empty())
    return;
  EsPacket e;
  e.stream = StreamType::Audio;
  e.codec = t.codec == Codec::Latm ? Codec::Aac : t.codec;
  e.keyframe = true;
  e.arrivalUs = arrival;
  e.audioIndex = t.audioIndex;
  e.audioPt = t.curPt;
  e.mid = t.mid;
  switch (t.codec)
  {
    case Codec::Opus:
      e.channels = t.cfgChannels ? t.cfgChannels : 2;
      e.sampleRate = 48000;
      break;
    case Codec::Mpa:
    {
      int ch = 2, rate = 48000;
      size_t sz;
      if (MpaInfo(frame.data(), frame.size(), ch, rate, sz))
      {
        e.channels = ch;
        e.sampleRate = rate;
      }
      else
      {
        e.channels = 2;
        e.sampleRate = 48000;
      }
      break;
    }
    case Codec::Ac3:
    case Codec::Eac3:
    {
      int ch = 2, rate = 48000;
      size_t sz;
      bool ind = true;
      bool ok = t.codec == Codec::Ac3 ? Ac3Info(frame.data(), frame.size(), ch, rate, sz)
                                      : Eac3Info(frame.data(), frame.size(), ch, rate, sz, ind);
      e.channels = ok ? ch : (t.cfgChannels ? t.cfgChannels : 2);
      e.sampleRate = ok ? rate : 48000;
      break;
    }
    case Codec::Aac:
    case Codec::Latm:
    {
      // ADTS header from the AudioSpecificConfig (Kodi's PVR interface has no extradata)
      size_t fl = frame.size() + 7;
      uint8_t h[7] = {0xff,
                      0xf1,
                      static_cast<uint8_t>(((t.aot - 1) << 6) | (t.sri << 2) | ((t.achans >> 2) & 1)),
                      static_cast<uint8_t>(((t.achans & 3) << 6) | ((fl >> 11) & 3)),
                      static_cast<uint8_t>((fl >> 3) & 0xff),
                      static_cast<uint8_t>(((fl & 7) << 5) | 0x1f),
                      0xfc};
      frame.insert(frame.begin(), h, h + 7);
      e.channels = t.achans == 7 ? 8 : t.achans;
      e.sampleRate = t.sri < 13 ? kAacRates[t.sri] : 48000;
      break;
    }
    default: break;
  }
  e.data = std::move(frame);
  t.st->units++;
  EmitUnit(t, std::move(e), ext, false, 0, now);
}

void WHEPTransport::DepacketizeAudio(Track& t, RtpPacket& p, int64_t ext, OutBox& out, int64_t now)
{
  (void)out;
  uint32_t gen = m_audioGen.load();
  if (gen != t.audioGen)
  {
    // new start / audio event: config of the track, no partial frame of the previous one
    t.audioGen = gen;
    t.abuf.clear();
    t.abufOk = false;
    t.fragGot = t.fragTotal = 0;
    t.auSize = 0;
    std::string cfg;
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      auto mi = m_meta.find(t.mid);
      if (mi != m_meta.end())
      {
        cfg = mi->second.config;
        t.audioIndex = mi->second.index;
        t.cfgChannels = mi->second.channels;
      }
    }
    std::vector<uint8_t> c = FromHex(cfg);
    if (t.codec == Codec::Aac && c.size() >= 2)
    {
      t.aot = c[0] >> 3;
      t.sri = ((c[0] & 7) << 1) | (c[1] >> 7);
      t.achans = (c[1] >> 3) & 15;
    }
    else if (t.codec == Codec::Latm && c.size() >= 4)
    {
      // StreamMuxConfig: 15 bits, then the AudioSpecificConfig
      t.aot = static_cast<int>(GetBits(c.data(), c.size(), 15, 5));
      t.sri = static_cast<int>(GetBits(c.data(), c.size(), 20, 4));
      t.achans = static_cast<int>(GetBits(c.data(), c.size(), 24, 4));
    }
    else if (t.codec == Codec::Aac || t.codec == Codec::Latm)
    {
      t.aot = 2;
      t.sri = 3;
      t.achans = 2;
    }
    if (t.achans == 0 || t.aot == 0)
    {
      t.aot = 2;
      t.achans = 2;
    }
  }
  const std::vector<uint8_t>& pl = p.payload;
  const size_t pn = pl.size();
  const uint8_t* d = pl.data();
  auto frameOut = [&](const uint8_t* b, size_t n, int64_t e)
  { EmitAudioFrame(t, std::vector<uint8_t>(b, b + n), e, p.arrival, now); };
  switch (t.codec)
  {
    case Codec::Opus: frameOut(d, pn, ext); break;
    case Codec::Mpa:
    {
      // RFC 2250: 2 bytes MBZ, 2 bytes fragment offset
      if (pn < 4)
        break;
      size_t off = (static_cast<size_t>(d[2]) << 8) | d[3];
      if (!t.abuf.empty() && t.abufOk && p.ts != t.abufTs)
      {
        frameOut(t.abuf.data(), t.abuf.size(), ext); // an unterminated frame: still better than nothing
        t.abuf.clear();
        t.abufOk = false;
      }
      if (off == 0)
      {
        t.abuf.clear();
        t.abufOk = true;
        t.abufTs = p.ts;
      }
      else if (off != t.abuf.size() || !t.abufOk)
      {
        t.abufOk = false;
        t.abuf.clear();
        break;
      }
      t.abuf.insert(t.abuf.end(), d + 4, d + pn);
      int ch, rate;
      size_t sz = 0;
      bool hdr = MpaInfo(t.abuf.data(), t.abuf.size(), ch, rate, sz);
      if ((hdr && sz && t.abuf.size() >= sz) || (!hdr && p.marker))
      {
        frameOut(t.abuf.data(), t.abuf.size(), ext);
        t.abuf.clear();
        t.abufOk = false;
      }
      break;
    }
    case Codec::Ac3:
    case Codec::Eac3:
    {
      // RFC 4184 / 4598: 2 byte header (frame type / frame count)
      if (pn < 2)
        break;
      const bool ac3 = t.codec == Codec::Ac3;
      int ft = ac3 ? (d[0] & 3) : (d[0] & 1);
      int nf = d[1];
      auto emitFrames = [&](const uint8_t* b, size_t n, int count)
      {
        // several complete frames in one packet: one access unit each
        size_t o = 0;
        int i = 0;
        while (o < n)
        {
          int ch, rate;
          size_t sz = 0;
          bool ind = true;
          bool ok = ac3 ? Ac3Info(b + o, n - o, ch, rate, sz) : Eac3Info(b + o, n - o, ch, rate, sz, ind);
          if (!ok || sz == 0 || sz > n - o || count <= 1)
            sz = n - o;
          if (ac3 || ind || sz == n - o)
          {
            if (!ac3 && !ind)
              ;
            else
              frameOut(b + o, sz, ext + static_cast<int64_t>(i) * 1536 * t.clock / 48000);
            if (ac3 || ind)
              i++;
          }
          o += sz;
        }
      };
      if (ft == 0)
      {
        t.abuf.clear();
        t.abufOk = false;
        emitFrames(d + 2, pn - 2, nf);
        break;
      }
      bool first = ac3 ? (ft == 1 || ft == 2) : (t.fragGot == 0 || p.ts != t.abufTs);
      if (first)
      {
        t.abuf.clear();
        t.abufOk = true;
        t.abufTs = p.ts;
        t.fragTotal = nf;
        t.fragGot = 0;
      }
      else if (!t.abufOk || p.ts != t.abufTs)
      {
        t.abufOk = false;
        break;
      }
      t.abuf.insert(t.abuf.end(), d + 2, d + pn);
      if (++t.fragGot == t.fragTotal)
      {
        if (t.abufOk)
          frameOut(t.abuf.data(), t.abuf.size(), ext);
        t.abuf.clear();
        t.abufOk = false;
        t.fragGot = 0;
      }
      break;
    }
    case Codec::Aac:
    {
      // RFC 3640 AAC-hbr: AU-headers-length (bits), 16 bit AU headers (13 bit size + 3 bit index)
      if (pn < 2)
        break;
      size_t hbits = (static_cast<size_t>(d[0]) << 8) | d[1], hb = (hbits + 7) / 8;
      if (pn < 2 + hb)
        break;
      size_t nau = hbits / 16, o = 2 + hb;
      const int64_t dur = 1024LL * t.clock / (t.sri < 13 ? kAacRates[t.sri] : 48000);
      for (size_t i = 0; i < nau; i++)
      {
        size_t sz = (((static_cast<size_t>(d[2 + 2 * i]) << 8) | d[3 + 2 * i]) >> 3);
        if (t.abuf.empty() && t.auSize == 0 && sz <= pn - o)
        {
          frameOut(d + o, sz, ext + static_cast<int64_t>(i) * dur);
          o += sz;
          continue;
        }
        // fragment of one access unit
        if (t.abuf.empty())
        {
          t.auSize = sz;
          t.abufTs = p.ts;
        }
        if (p.ts != t.abufTs)
        {
          t.abuf.clear();
          t.auSize = 0;
          break;
        }
        t.abuf.insert(t.abuf.end(), d + o, d + pn);
        if (t.abuf.size() >= t.auSize)
        {
          frameOut(t.abuf.data(), t.auSize, ext);
          t.abuf.clear();
          t.auSize = 0;
        }
        break;
      }
      break;
    }
    case Codec::Latm:
    {
      // RFC 6416, cpresent=0: PayloadLengthInfo + frame; fragments until the marker
      if (!t.abuf.empty() && p.ts != t.abufTs)
        t.abuf.clear();
      t.abufTs = p.ts;
      t.abuf.insert(t.abuf.end(), d, d + pn);
      if (!p.marker)
        break;
      size_t o = 0, sz = 0;
      while (o < t.abuf.size())
      {
        sz += t.abuf[o];
        if (t.abuf[o++] != 255)
          break;
      }
      if (o + sz <= t.abuf.size())
        frameOut(t.abuf.data() + o, sz, ext);
      t.abuf.clear();
      break;
    }
    default: break;
  }
}

// ---- video access units

namespace
{
const uint8_t kStart[4] = {0, 0, 0, 1};
}

void WHEPTransport::OnNal(Track& t, size_t s, size_t n)
{
  if (n < 1)
    return;
  const uint8_t* nal = t.au.data() + s;
  int type = nal[0] & 0x1f;
  if (type == 1 || type == 5)
  {
    int st = SliceType(nal, n);
    if (!t.auAnySlice)
    {
      t.auType = st == 2 || st == 4 ? 'I' : (st == 1 ? 'B' : 'P');
      t.auAnySlice = true;
    }
    else if (st == 1)
      t.auType = 'B';
    if (type == 5)
      t.auKey = true;
    if (!(st == 2 || st == 4))
      t.auAllI = false;
  }
  else if (type == 7)
  {
    t.auHasSps = true;
    std::vector<uint8_t> sps(nal, nal + n);
    if (sps != m_videoInfo.sps)
    {
      VideoInfo vi = m_videoInfo;
      if (ParseSps(nal, n, vi))
      {
        vi.codec = Codec::H264;
        vi.sps = std::move(sps);
        m_videoInfo = vi;
      }
    }
  }
  else if (type == 8)
  {
    if (std::vector<uint8_t>(nal, nal + n) != m_videoInfo.pps)
      m_videoInfo.pps.assign(nal, nal + n);
  }
}

void WHEPTransport::OnNalH265(Track& t, size_t s, size_t n)
{
  if (n < 3)
    return;
  const uint8_t* nal = t.au.data() + s;
  int type = (nal[0] >> 1) & 0x3f;
  if (type <= 9 || (type >= 16 && type <= 21))
  {
    bool irap = type >= 16;
    if (!t.auAnySlice)
    {
      t.auType = irap ? 'I' : 'P';
      t.auAnySlice = true;
    }
    if (irap)
      t.auKey = true;
    else
      t.auAllI = false;
  }
  else if (type == 32)
  {
    if (std::vector<uint8_t>(nal, nal + n) != m_videoInfo.vps)
      m_videoInfo.vps.assign(nal, nal + n);
  }
  else if (type == 33)
  {
    t.auHasSps = true;
    std::vector<uint8_t> sps(nal, nal + n);
    if (sps != m_videoInfo.sps)
    {
      VideoInfo vi = m_videoInfo;
      if (ParseHevcSps(nal, n, vi))
      {
        vi.codec = Codec::H265;
        vi.sps = std::move(sps);
        m_videoInfo = vi;
      }
    }
  }
  else if (type == 34)
  {
    if (std::vector<uint8_t>(nal, nal + n) != m_videoInfo.pps)
      m_videoInfo.pps.assign(nal, nal + n);
  }
}

// RFC 7798: single NAL unit, aggregation packet (48), fragmentation unit (49); no DONL.
void WHEPTransport::DepacketizeH265(Track& t, RtpPacket& p)
{
  const auto& pl = p.payload;
  if (pl.size() < 3)
  {
    t.auCorrupt = true;
    return;
  }
  int type = (pl[0] >> 1) & 0x3f;
  if (type < 48)
  {
    size_t s = t.au.size() + 4;
    t.au.insert(t.au.end(), kStart, kStart + 4);
    t.au.insert(t.au.end(), pl.begin(), pl.end());
    OnNalH265(t, s, pl.size());
  }
  else if (type == 48)
  {
    size_t o = 2;
    while (o + 2 <= pl.size())
    {
      size_t sz = (static_cast<size_t>(pl[o]) << 8) | pl[o + 1];
      o += 2;
      if (sz < 3 || o + sz > pl.size())
      {
        t.auCorrupt = true;
        break;
      }
      size_t s = t.au.size() + 4;
      t.au.insert(t.au.end(), kStart, kStart + 4);
      t.au.insert(t.au.end(), pl.begin() + static_cast<long>(o), pl.begin() + static_cast<long>(o + sz));
      OnNalH265(t, s, sz);
      o += sz;
    }
  }
  else if (type == 49)
  {
    uint8_t fuh = pl[2];
    if (fuh & 0x80)
    {
      t.au.insert(t.au.end(), kStart, kStart + 4);
      t.fuStart = t.au.size();
      t.au.push_back(static_cast<uint8_t>((pl[0] & 0x81) | ((fuh & 0x3f) << 1)));
      t.au.push_back(pl[1]);
      t.au.insert(t.au.end(), pl.begin() + 3, pl.end());
      t.fuActive = true;
    }
    else if (!t.fuActive)
      t.auCorrupt = true;
    else
      t.au.insert(t.au.end(), pl.begin() + 3, pl.end());
    if ((fuh & 0x40) && t.fuActive)
    {
      t.fuActive = false;
      OnNalH265(t, t.fuStart, t.au.size() - t.fuStart);
    }
  }
  // type 50 (PACI) and others: ignored
}

void WHEPTransport::DepacketizeVideo(Track& t, RtpPacket& p, int64_t ext, bool disc, OutBox& out, int64_t now)
{
  const bool hevc = t.codec == Codec::H265;
  if (disc)
  {
    t.fuActive = false;
    if (t.auActive)
      t.auCorrupt = true;
    if (!m_waitKey)
    {
      m_waitKey = true;
      t.keyWaitSince = now;
    }
    if (now - t.lastPli >= 500000)
    {
      t.lastPli = now;
      t.st->pliSent++;
      out.pli = true;
    }
  }
  if (t.auActive && p.ts != t.auTs)
    FinishVideoUnit(t, out, now);
  const auto& pl = p.payload;
  if (pl.empty())
    return;
  if (!t.auActive)
  {
    t.auActive = true;
    t.au.clear();
    t.auTs = p.ts;
    t.auCorrupt = false;
    t.auKey = t.auHasSps = t.auAnySlice = false;
    t.auAllI = true;
    t.auType = '_';
    t.auHasOff = false;
    t.auOff = 0;
    t.auClean = true;
    t.auExt = ext;
    // does the access unit start cleanly (nothing of it lost before this packet)
    if (hevc)
    {
      int ft = (pl[0] >> 1) & 0x3f;
      if (ft == 48 && pl.size() > 4)
        ft = (pl[4] >> 1) & 0x3f;
      t.auClean = !disc || ft == 32 || ft == 35;
    }
    else
    {
      int ft = pl[0] & 0x1f;
      if (ft == 24 && pl.size() > 3)
        ft = pl[3] & 0x1f;
      t.auClean = !disc || ft == 7 || ft == 9;
    }
  }
  if (p.hasPtsOff)
  {
    t.auHasOff = true;
    t.auOff = p.ptsOff;
  }
  t.auArrival = p.arrival;
  if (hevc)
  {
    DepacketizeH265(t, p);
    if (p.marker)
      FinishVideoUnit(t, out, now);
    return;
  }
  int type = pl[0] & 0x1f;
  if (type >= 1 && type <= 23)
  {
    size_t s = t.au.size() + 4;
    t.au.insert(t.au.end(), kStart, kStart + 4);
    t.au.insert(t.au.end(), pl.begin(), pl.end());
    OnNal(t, s, pl.size());
  }
  else if (type == 24)
  {
    size_t o = 1;
    while (o + 2 <= pl.size())
    {
      size_t sz = (static_cast<size_t>(pl[o]) << 8) | pl[o + 1];
      o += 2;
      if (sz == 0 || o + sz > pl.size())
      {
        t.auCorrupt = true;
        break;
      }
      size_t s = t.au.size() + 4;
      t.au.insert(t.au.end(), kStart, kStart + 4);
      t.au.insert(t.au.end(), pl.begin() + static_cast<long>(o), pl.begin() + static_cast<long>(o + sz));
      OnNal(t, s, sz);
      o += sz;
    }
  }
  else if (type == 28 && pl.size() >= 2)
  {
    uint8_t fuh = pl[1];
    if (fuh & 0x80)
    {
      t.au.insert(t.au.end(), kStart, kStart + 4);
      t.fuStart = t.au.size();
      t.au.push_back(static_cast<uint8_t>((pl[0] & 0xe0) | (fuh & 0x1f)));
      t.au.insert(t.au.end(), pl.begin() + 2, pl.end());
      t.fuActive = true;
    }
    else if (!t.fuActive)
      t.auCorrupt = true;
    else
      t.au.insert(t.au.end(), pl.begin() + 2, pl.end());
    if ((fuh & 0x40) && t.fuActive)
    {
      t.fuActive = false;
      OnNal(t, t.fuStart, t.au.size() - t.fuStart);
    }
  }
  if (p.marker)
    FinishVideoUnit(t, out, now);
}

void WHEPTransport::FinishVideoUnit(Track& t, OutBox& out, int64_t now)
{
  if (!t.auActive)
    return;
  t.auActive = false;
  if (t.fuActive)
  {
    t.fuActive = false;
    t.auCorrupt = true;
  }
  StreamStats& st = *t.st;
  bool drop = t.auCorrupt || t.au.empty() || !t.auAnySlice;
  bool key = t.auKey || (t.auAnySlice && t.auAllI);
  if (!drop && m_waitKey)
  {
    if (key && t.auClean)
    {
      m_waitKey = false;
      Log(LOG_DBG, "video resumes at a keyframe");
    }
    else
      drop = true;
  }
  if (drop)
  {
    st.droppedUnits++;
    if (t.auCorrupt && !m_waitKey)
    {
      m_waitKey = true;
      t.keyWaitSince = now;
    }
    if (t.auCorrupt && now - t.lastPli >= 500000)
    {
      t.lastPli = now;
      st.pliSent++;
      out.pli = true;
    }
    return;
  }
  EsPacket e;
  e.stream = StreamType::Video;
  const bool hevc = t.codec == Codec::H265;
  e.codec = t.codec;
  e.keyframe = key;
  e.frameType = key ? 'I' : t.auType;
  e.arrivalUs = t.auArrival;
  if (key)
  {
    st.keyframes++;
    e.width = m_videoInfo.width;
    e.height = m_videoInfo.height;
    e.sarNum = m_videoInfo.sarNum;
    e.sarDen = m_videoInfo.sarDen;
    e.fpsNum = m_videoInfo.fpsNum;
    e.fpsDen = m_videoInfo.fpsDen;
    if (!t.auHasSps && !m_videoInfo.sps.empty() && !m_videoInfo.pps.empty() &&
        (!hevc || !m_videoInfo.vps.empty()))
    {
      std::vector<uint8_t> pre;
      if (hevc)
      {
        pre.insert(pre.end(), kStart, kStart + 4);
        pre.insert(pre.end(), m_videoInfo.vps.begin(), m_videoInfo.vps.end());
      }
      pre.insert(pre.end(), kStart, kStart + 4);
      pre.insert(pre.end(), m_videoInfo.sps.begin(), m_videoInfo.sps.end());
      pre.insert(pre.end(), kStart, kStart + 4);
      pre.insert(pre.end(), m_videoInfo.pps.begin(), m_videoInfo.pps.end());
      t.au.insert(t.au.begin(), pre.begin(), pre.end());
    }
    if (!m_videoInfo.sps.empty() && !m_videoInfo.pps.empty())
    {
      m_videoInfo.extradata.clear();
      if (hevc && !m_videoInfo.vps.empty())
      {
        m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), kStart, kStart + 4);
        m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), m_videoInfo.vps.begin(), m_videoInfo.vps.end());
      }
      m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), kStart, kStart + 4);
      m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), m_videoInfo.sps.begin(), m_videoInfo.sps.end());
      m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), kStart, kStart + 4);
      m_videoInfo.extradata.insert(m_videoInfo.extradata.end(), m_videoInfo.pps.begin(), m_videoInfo.pps.end());
    }
  }
  else if (t.auType == 'B')
    st.bframes++;
  st.units++;
  e.data = std::move(t.au);
  t.au.clear();
  EmitUnit(t, std::move(e), t.auExt, t.auHasOff, t.auOff, now);
}

// ---- timeline

// The server's anchors (timeline 0 <-> RTP timestamp) of the start / audio events give the original
// timeline of both tracks: DTS = (ts - ts0) / clock, no RTCP SR needed. Without them (older server) the
// sender reports are the time base.
bool WHEPTransport::AnchorUsable(const Track& t)
{
  return t.anchorValid && t.anchorClock > 0 && (t.type == StreamType::Video || t.anchorPt < 0 || t.anchorPt == t.curPt);
}

void WHEPTransport::ApplyAnchors(const Json& j, bool isStart)
{
  std::lock_guard<std::mutex> lk(m_mutex);
  if (!m_cfg.useAnchors)
  {
    m_serverAnchors = -1;
    return;
  }
  bool any = false;
  auto num = [](const Json* o, const char* k, double& v) -> bool
  {
    const Json* x = o ? o->Get(k) : nullptr;
    if (!x || x->type != Json::Num)
      return false;
    v = x->n;
    return true;
  };
  double ts0, clock;
  const Json* v = j.Get("video");
  if (v && v->type == Json::Obj && num(v, "ts0", ts0))
  {
    m_video->anchorValid = true;
    m_video->anchorTs0 = static_cast<uint32_t>(static_cast<int64_t>(ts0));
    m_video->anchorClock = num(v, "clock", clock) ? static_cast<int>(clock) : 90000;
    any = true;
  }
  const Json* a = j.Get("audio");
  if (a && a->type == Json::Obj && num(a, "ts0", ts0))
  {
    // the anchor belongs to the track of the event's mid (the first m-line when the server names none)
    Track* at = AudioTrackByMid(a->Str_("mid", "audio"));
    if (at)
    {
      at->anchorValid = true;
      at->anchorTs0 = static_cast<uint32_t>(static_cast<int64_t>(ts0));
      at->anchorClock = num(a, "clock", clock) ? static_cast<int>(clock) : (num(a, "rate", clock) ? static_cast<int>(clock) : 48000);
      at->anchorPt = static_cast<int>(a->Num_("pt", -1));
      any = true;
    }
    else
      Log(LOG_WARN, "anchor of the unknown audio track " + a->Str_("mid", "audio"));
  }
  if (isStart)
    m_serverAnchors = any ? 1 : (m_serverAnchors == 1 ? 1 : -1);
  if (any)
    Log(LOG_DBG, "server timeline anchors received");
}

// can the unit of this track be given its timestamp now?
bool WHEPTransport::Ready(Track& t, int64_t now)
{
  if (AnchorUsable(t))
  {
    // the dts is the server's stream time: wait (briefly) for the first timeline event of the session
    if (now - t.firstArrival < 300000)
    {
      std::lock_guard<std::mutex> lk(m_infoMutex);
      if (m_segs.empty())
        return false;
    }
    return true;
  }
  if (!t.haveTs)
    return false;
  if (m_serverAnchors == -1)
    return EnsureSync(t, now); // older server: sender reports
  if (now - t.firstArrival > 1500000)
    return EnsureSync(t, now); // the anchors did not come in time: SR (or arrival) as the fallback
  return t.haveSync && m_serverAnchors == 0 ? true : false;
}

bool WHEPTransport::EnsureSync(Track& t, int64_t now)
{
  if (t.haveSync)
    return true;
  if (!t.haveTs)
    return false;
  rtc::RtcpReceivingSession::SyncTimestamps s{0, 0};
  if (t.rr)
    s = t.rr->getSyncTimestamps();
  int64_t tus;
  if (s.ntpTimestamp != 0)
  {
    int64_t ntpUs = static_cast<int64_t>(s.ntpTimestamp >> 32) * 1000000 +
                    static_cast<int64_t>(((s.ntpTimestamp & 0xffffffffull) * 1000000) >> 32);
    int32_t dts = static_cast<int32_t>(t.firstTs - static_cast<uint32_t>(s.rtpTimestamp));
    tus = ntpUs + static_cast<int64_t>(dts) * 1000000 / t.clock;
    t.syncSrc = "RTCP SR";
    Log(LOG_INFO, std::string(t.type == StreamType::Video ? "video" : "audio") +
                      " time base from RTCP sender report after " +
                      std::to_string((now - t.firstArrival) / 1000) + " ms");
  }
  else if (now - t.firstArrival > 1500000)
  {
    tus = t.firstArrival;
    t.syncSrc = "arrival (NO SR)";
    Log(LOG_WARN, std::string(t.type == StreamType::Video ? "video" : "audio") +
                      " time base from arrival time (no RTCP sender report within 1.5 s): A/V sync not guaranteed");
  }
  else
    return false;
  t.t0us = tus;
  t.haveSync = true;
  return true;
}

// A unit far ahead of the last one on the timeline, without a new timeline segment announced yet
// (pause -> resume, seek): the control channel can be slower than the media. Hold it back briefly
// until the timeline event arrives, its stream time depends on it.
bool WHEPTransport::HoldForSegment(Track& t, int64_t ext, int64_t now)
{
  if (!AnchorUsable(t))
    return false;
  int64_t d = static_cast<int64_t>(static_cast<int32_t>(t.firstTs - t.anchorTs0)) + ext;
  int64_t tl = d * 90000 / t.anchorClock;
  uint32_t id = 0;
  bool epochSeg = false;
  {
    std::lock_guard<std::mutex> lk(m_infoMutex);
    for (auto it = m_segs.rbegin(); it != m_segs.rend(); ++it)
    {
      if (it->epoch != m_curEpoch)
        continue;
      epochSeg = true;
      if (it->fromTl - 90000 <= tl)
      {
        id = it->id;
        break;
      }
    }
  }
  const char* why = nullptr;
  if (!epochSeg)
    why = "no timeline event of the subscription";
  else if (t.lastTl != NOPTS && tl > t.lastTl + 22500 && id == t.lastSeg)
    why = "jumps ahead without a timeline event";
  if (!why)
    return false;
  if (!t.holdSince)
    t.holdSince = now;
  if (now - t.holdSince > 300000)
  {
    Log(LOG_WARN, std::string(t.type == StreamType::Video ? "video " : "audio ") + why + ", continuing");
    return false;
  }
  return true;
}

void WHEPTransport::EmitUnit(Track& t, EsPacket&& pkt, int64_t ext, bool hasOff, int32_t off, int64_t now)
{
  if (!Ready(t, now))
  {
    if (t.pending.size() > 600)
      t.pending.pop_front();
    t.pending.push_back(Track::Out{std::move(pkt), ext, hasOff, off});
    return;
  }
  while (!t.pending.empty())
  {
    if (HoldForSegment(t, t.pending.front().ext, now))
      break;
    Track::Out o = std::move(t.pending.front());
    t.pending.pop_front();
    t.holdSince = 0;
    FinalizeUnit(t, std::move(o.pkt), o.ext, o.hasOff, o.off);
  }
  if (!t.pending.empty() || HoldForSegment(t, ext, now))
  {
    if (t.pending.size() > 600)
      t.pending.pop_front();
    t.pending.push_back(Track::Out{std::move(pkt), ext, hasOff, off});
    return;
  }
  t.holdSince = 0;
  FinalizeUnit(t, std::move(pkt), ext, hasOff, off);
}

void WHEPTransport::FinalizeUnit(Track& t, EsPacket&& pkt, int64_t ext, bool hasOff, int32_t off)
{
  int64_t ticks;
  const bool anchored = AnchorUsable(t);
  int64_t tl = 0, tus = 0;
  uint32_t segId = 0;
  if (anchored)
  {
    // the server's own timeline: (ts - ts0) / clock
    int64_t d = static_cast<int64_t>(static_cast<int32_t>(t.firstTs - t.anchorTs0)) + ext;
    tl = d * 90000 / t.anchorClock;
    if (!m_haveBaseTl)
    {
      m_haveBaseTl = true;
      m_baseTl = tl - 3600LL * 90000; // legacy base (no timeline events): headroom for a start before 0
    }
    t.syncSrc = "server anchor (ts0, clock)";
    std::lock_guard<std::mutex> lk(m_infoMutex);
    if (m_awaitSeg && m_awaitReplied && NowUs() > m_awaitSegUntilUs)
    {
      Log(LOG_WARN, "no timeline event after the seek reply, continuing");
      m_awaitSeg = false;
    }
    if (m_awaitSeg || tl < m_dropBeforeTl)
      return; // media of before the seek (or still in flight): not for Kodi
    const TlSeg* sg = nullptr;
    for (auto it = m_segs.rbegin(); it != m_segs.rend(); ++it)
    {
      if (it->epoch != m_curEpoch)
        continue;
      sg = &*it; // (the earliest one of the epoch is kept for units before it)
      if (it->fromTl - 90000 <= tl)
        break;
    }
    int64_t raw;
    int kind;
    if (sg)
    {
      raw = sg->pts0 + sg->dir * tl * sg->rate / 100;
      segId = sg->id;
      kind = 1;
    }
    else
    {
      raw = tl - m_baseTl;
      kind = 0;
    }
    if (m_mapEpoch != m_curEpoch || m_mapKind != kind)
    {
      // first unit of a subscription (or of the timeline events): its stream time starts anew, continue
      // the emitted time where the last unit stopped
      int64_t last = m_lastDts;
      m_dtsShift = (last != NOPTS && m_mapEpoch != 0xffffffffu) ? (last + 3600) - raw : 0;
      if (m_mapEpoch != m_curEpoch || m_mapKind < 0)
        Log(LOG_INFO, "dts domain: epoch " + std::to_string(m_curEpoch) + " stream time " + std::to_string(raw / 90) +
                          " ms, shift " + std::to_string(m_dtsShift / 90) + " ms (" + (kind ? "timeline events" : "legacy base") + ")");
      m_mapEpoch = m_curEpoch;
      m_mapKind = kind;
    }
    ticks = raw + m_dtsShift;
  }
  else
  {
    tus = t.t0us + ext * 1000000 / t.clock;
    if (!m_haveBase)
    {
      m_haveBase = true;
      m_baseUs = tus - 3600LL * 1000000;
    }
    ticks = (tus - m_baseUs) * 9 / 100;
    std::lock_guard<std::mutex> lk(m_infoMutex);
    m_mapEpoch = m_curEpoch; // no stream time without the server's anchors: the timeshift position is not usable
    m_mapKind = 0;
  }
  if (segId != t.lastSeg)
  {
    // a new timeline segment (seek / live / resume / subscription): the time may jump
    Log(LOG_INFO, std::string(t.type == StreamType::Video ? "video" : "audio") + " timeline segment " + std::to_string(t.lastSeg) + " -> " +
                      std::to_string(segId) + ": tl " + std::to_string(tl / 90) + " ms (last " + std::to_string(t.lastTl == NOPTS ? -1 : t.lastTl / 90) +
                      "), dts " + std::to_string(ticks / 90) + " ms");
    if (t.lastSeg != 0 && segId != 0)
      t.lastTicks = NOPTS;
    t.lastSeg = segId;
  }
  if (t.lastTicks != NOPTS && ticks <= t.lastTicks)
    ticks = t.lastTicks + 1; // never backwards
  t.lastTicks = ticks;
  if (anchored)
    t.lastTl = tl;
  pkt.seg = segId;
  pkt.dts = ticks;
  pkt.pts = (t.type == StreamType::Video) ? (hasOff ? ticks + off : NOPTS) : ticks;
  pkt.epoch = m_curEpoch;
  m_lastDts = ticks;
  if (!t.loggedFirst)
  {
    t.loggedFirst = true;
    Log(LOG_INFO, std::string("first ") + (t.type == StreamType::Video ? "video" : "audio") + " unit emitted: dts " +
                      std::to_string(ticks / 90) + " ms pts " +
                      (pkt.pts == NOPTS ? std::string("-") : std::to_string(pkt.pts / 90) + " ms") + " (time base: " +
                      t.syncSrc + ", rtp ts " + std::to_string(ext) + ", clock " + std::to_string(t.clock) + ")");
  }
  if (m_onPacket)
    m_onPacket(std::move(pkt));
}

// ---------------------------------------------------------------- self test

int WHEPTransport::SelfTest(std::string& out)
{
  int fails = 0;
  char b[256], line[400];
  auto check = [&](bool ok, const char* what)
  {
    snprintf(line, sizeof(line), "  %-40.100s %s\n", what, ok ? "ok" : "FAILED");
    out += line;
    if (!ok)
      fails++;
  };
  check(DigestResponse("Mufasa", "Circle Of Life", "testrealm@host.com", "dcd98b7102dd2f0e8b11d0f600bfb0c093",
                       "GET", "/dir/index.html", "auth", "00000001", "0a4f113b") ==
            "6629fae49393a05397450978507c4ef1",
        "digest (RFC 2617 vector)");
  check(Base64("Aladdin:open sesame") == "QWxhZGRpbjpvcGVuIHNlc2FtZQ==", "basic base64");
  Json j;
  check(ParseJson("{\"id\":3,\"type\":\"reply\",\"ok\":true,\"caps\":[\"a\",\"b\"],\"x\":{\"y\":\"z\\n\"}}", j) &&
            j.Num_("id") == 3 && j.Bool_("ok") && j.Get("caps")->a.size() == 2 && j.Get("x")->Str_("y") == "z\n",
        "json parser");
  // x264 1280x720 High@3.1 SPS
  static const uint8_t sps[] = {0x67, 0x64, 0x00, 0x1f, 0xac, 0xd9, 0x40, 0x50, 0x05, 0xbb, 0x01, 0x6c,
                                0x80, 0x00, 0x00, 0x03, 0x00, 0x80, 0x00, 0x00, 0x1e, 0x07, 0x8c, 0x18, 0xcb};
  VideoInfo vi;
  bool ok = ParseSps(sps, sizeof(sps), vi);
  snprintf(b, sizeof(b), "sps parser (%dx%d)", vi.width, vi.height);
  check(ok && vi.width == 1280 && vi.height == 720, b);
  static const uint8_t slB[] = {0x41, 0x9a, 0x24}; // slice: first_mb 0, slice_type ue
  (void)slB;
  return fails;
}

} // namespace whep
} // namespace tvheadend
