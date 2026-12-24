/* Dates: what dates.ml, date_text.ml and calendar.ml of lib/core/query do, for one zone and one unit or format. */

#include "desk.h"

/* ---- the calendar ------------------------------------------------------------------------------------------ */

/* Of what is further away than this only OCaml knows: so there is room for whatever is added to it here. */
#define FURTHEST (1ll << 50)

/* The calendar begins anew after 400 years, and these are whole weeks. So days are counted from some of those before 1970-01-01, and none is less than zero:
   not the day either with which the longest bin begins that Formula.counted allows, 2,000 years. */
enum { A_DAY = 86400000, IN_400_YEARS = 146097, BEFORE = 100, DAYS_BEFORE = BEFORE * IN_400_YEARS };

typedef struct { uint32_t days, time; } moment;
typedef struct { int32_t year; uint32_t month, day; } on;

static inline moment moment_of(int64_t ms) {
  const uint64_t all = (uint64_t)(ms + (int64_t)DAYS_BEFORE * A_DAY), days = all / A_DAY;
  return (moment){ (uint32_t)days, (uint32_t)(all - days * A_DAY) };
}

static inline int64_t start_of_day(uint32_t days) { return ((int64_t)days - DAYS_BEFORE) * A_DAY; }

/* Calendar.civil, and days_of for the first of a month */
static inline on day_of_calendar(uint32_t days) {
  const uint32_t z = days + 719468, era = z / IN_400_YEARS, doe = z - era * IN_400_YEARS;
  const uint32_t yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365, doy = doe - (365 * yoe + yoe / 4 - yoe / 100), mp = (5 * doy + 2) / 153;
  const uint32_t month = mp < 10 ? mp + 3 : mp - 9;
  return (on){ (int32_t)(yoe + era * 400 + (month <= 2)) - 400 * BEFORE, month, doy - (153 * mp + 2) / 5 + 1 };
}

static inline uint32_t first_of_month(int64_t year, uint32_t month) {
  const uint32_t y = (uint32_t)(year + 400 * BEFORE) - (month <= 2), era = y / 400, yoe = y - era * 400;
  return era * IN_400_YEARS + yoe * 365 + yoe / 4 - yoe / 100 + (153 * (month > 2 ? month - 3 : month + 9) + 2) / 5 - 719468;
}

static inline uint32_t weekday(uint32_t days) { return (days + 4) % 7; /* 0 is Sunday */ }
static inline uint32_t iso_weekday(uint32_t days) { return (days + 3) % 7 + 1; }
static inline uint32_t day_of_year(uint32_t days) { return days - first_of_month(day_of_calendar(days).year, 1) + 1; }
static inline uint32_t week(uint32_t days) { return (day_of_year(days) + 6 - weekday(days)) / 7; }

/* The Thursday of a week decides its year. */
static inline uint32_t thursday(uint32_t days) { return days - iso_weekday(days) + 4; }
static inline uint32_t iso_week(uint32_t days) { return (day_of_year(thursday(days)) - 1) / 7 + 1; }
static inline int32_t iso_year(uint32_t days) { return day_of_calendar(thursday(days)).year; }

/* ---- what clocks show ----------------------------------------------------------------------------------------- */

/* Formula.clocks: since when they are ahead by so many milliseconds, twice, and one more if that is summer time. The last one is the end. */
typedef struct { bytes at; uint32_t count; } clocks;

/* what is behind the length and the subtype */
static inline bytes packed_in(const desk *f, uint32_t which) { return node_at(f, which)->constant.at + 5; }

static clocks clocks_in(const desk *f, uint32_t which) { return (clocks){ packed_in(f, which), (node_at(f, which)->constant.size - 5) / 16 - 1 }; }
static inline int64_t since(const clocks *c, uint32_t k) { return (int64_t)load64(c->at + 16 * (size_t)k); }
static inline int64_t ahead(const clocks *c, uint32_t k) { return (int64_t)load64(c->at + 16 * (size_t)k + 8) >> 1; }
static inline int is_summer(const clocks *c, uint32_t k) { return c->at[16 * (size_t)k + 8] & 1; }

/* The last change before that. Mostly it is the same as for somebody who has just asked. */
static inline uint32_t change_at(const clocks *c, int64_t ms, uint32_t near) {
  if (ms >= since(c, near) && ms < since(c, near + 1)) return near;
  uint32_t k = 0;
  for (uint32_t left = c->count, half; left > 1; left -= half) {
    half = left / 2;
    k = ms >= since(c, k + half) ? k + half : k;
  }
  return k;
}

/* Calendar.global, from a date in summer or not. It has to be a day before the end. */
static int64_t global(const clocks *c, int64_t shown, int from_summer, uint32_t *near) {
  const uint32_t a = change_at(c, shown - A_DAY, *near), b = change_at(c, shown + A_DAY, a);
  const int64_t before = ahead(c, a), after = ahead(c, b);
  *near = b;
  if (before == after) return shown - before;
  const int64_t less = before < after ? before : after, more = before < after ? after : before, first = shown - more, second = shown - less;
  const uint32_t in_first = change_at(c, first, a), in_second = change_at(c, second, a);
  if (ahead(c, in_first) != more) return second;
  if (ahead(c, in_second) != less) return first;
  return (less >= 0 ? from_summer && !is_summer(c, in_second) : from_summer || !is_summer(c, in_first)) ? first : second;
}

#define DATES (ONE_TYPE(DATE) | ONE_TYPE(TIMESTAMP) | ONE_TYPE(OBJECT_ID))

/* Term.instant */
static inline int64_t instant(const slot *v) {
  if (v->type == DATE) return v->whole;
  if (v->type == TIMESTAMP) return (int64_t)load32(v->at + 4) * 1000;
  return (int64_t)(int32_t)__builtin_bswap32(load32(v->at)) * 1000;
}

static inline slot date(int64_t ms) { return (slot){ .type = DATE, .size = 8, .whole = ms }; }
static inline slot long_number(int64_t n) { return (slot){ .type = INT64, .size = 8, .whole = n }; }

static void clock_times(const clocks *c, const slot *v, uint64_t rows, slot *to) {
  const int64_t until = since(c, c->count);
  uint32_t k = 0;
  for_each_bit(i, rows) {
    const int64_t ms = instant(&v[i]);
    if (ms < -FURTHEST || ms >= until) { to[i] = odd_value; continue; }
    k = change_at(c, ms, k);
    to[i] = date(ms + ahead(c, k));
  }
}

/* ---- parts ------------------------------------------------------------------------------------------------------- */

static inline slot part_of(enum operator what, int64_t shown) {
  const moment m = moment_of(shown);
  switch (what) {
    case YEAR_OF: return small_number(day_of_calendar(m.days).year);
    case MONTH_OF: return small_number((int32_t)day_of_calendar(m.days).month);
    case DAY_OF: return small_number((int32_t)day_of_calendar(m.days).day);
    case HOUR_OF: return small_number((int32_t)(m.time / 3600000));
    case MINUTE_OF: return small_number((int32_t)(m.time / 60000 % 60));
    case SECOND_OF: return small_number((int32_t)(m.time / 1000 % 60));
    case MILLISECOND_OF: return small_number((int32_t)(m.time % 1000));
    case WEEKDAY_OF: return small_number((int32_t)weekday(m.days) + 1);
    case DAY_OF_YEAR: return small_number((int32_t)day_of_year(m.days));
    case WEEK_OF: return small_number((int32_t)week(m.days));
    case ISO_WEEKDAY_OF: return small_number((int32_t)iso_weekday(m.days));
    case ISO_WEEK_OF: return small_number((int32_t)iso_week(m.days));
    case ISO_YEAR_OF: return long_number(iso_year(m.days));
    default: return odd_value;
  }
}

/* ---- where a unit of time begins ------------------------------------------------------------------------------------ */

/* Formula.counted: units are counted by so many of these, since a moment or a day. */
typedef struct { enum { IN_MILLISECONDS, IN_DAYS, IN_MONTHS } kind; int64_t by, since; int from_summer; } units;

static units units_in(const desk *f, uint32_t which) {
  const bytes at = packed_in(f, which);
  return (units){ (int)load64(at), (int64_t)load64(at + 8), (int64_t)load64(at + 16), (int)load64(at + 24) };
}

/* Calendar.fdiv */
static inline int64_t rounded_down(int64_t n, int64_t by) { return n >= 0 ? n / by : (n + 1) / by - 1; }

/* how many there have been before this day */
static inline int64_t units_before(const units *u, uint32_t days) {
  if (u->kind == IN_DAYS) return rounded_down((int64_t)days - DAYS_BEFORE - u->since, u->by);
  const on d = day_of_calendar(days);
  return rounded_down(12 * ((int64_t)d.year - 2000) + d.month - 1, u->by);
}

/* the day with which that begins in which this one is */
static inline uint32_t first_day(const units *u, uint32_t days) {
  const int64_t n = units_before(u, days) * u->by;
  if (u->kind == IN_DAYS) return (uint32_t)(n + u->since + DAYS_BEFORE);
  const int64_t years = rounded_down(n, 12);
  return first_of_month(2000 + years, (uint32_t)(n - 12 * years) + 1);
}

static void starts_by_clock(const units *u, const slot *v, uint64_t rows, slot *to) {
  for_each_bit(i, rows) {
    const int64_t ms = instant(&v[i]);
    to[i] = ms < -FURTHEST || ms >= FURTHEST ? odd_value : date(u->since + rounded_down(ms - u->since, u->by) * u->by);
  }
}

static void starts(const units *u, const clocks *c, const slot *v, uint64_t rows, slot *to) {
  const int64_t until = since(c, c->count) - A_DAY;
  uint32_t k = 0;
  for_each_bit(i, rows) {
    const int64_t shown = start_of_day(first_day(u, moment_of(v[i].whole).days));
    to[i] = shown >= until ? odd_value : date(global(c, shown, u->from_summer, &k));
  }
}

/* Calendar.diff. Units begin where clocks show that, but those that were put forward make no hour more. */
static int units_between(desk *f, const node *n, uint64_t rows, slot *to) {
  const units u = units_in(f, n->parts[2]);
  const slot *a = known_at(f, n->parts[0]), *b = known_at(f, n->parts[1]);
  if (u.kind != IN_MILLISECONDS) {
    for_each_bit(i, rows) to[i] = long_number(units_before(&u, moment_of(b[i].whole).days) - units_before(&u, moment_of(a[i].whole).days));
    return 1;
  }
  const slot *from = values_of(f, n->parts[3], rows), *until = from ? values_of(f, n->parts[4], rows) : NULL;
  if (!until) return 0;
  for_each_bit(i, rows) {
    const int64_t start = instant(&from[i]), end = instant(&until[i]), ahead_a = a[i].whole - start, ahead_b = b[i].whole - end;
    const int64_t before_a = rounded_down(start, u.by), before_b = rounded_down(end, u.by);
    const int64_t more = rounded_down(end - before_b * u.by + ahead_b, u.by) - rounded_down(start - before_a * u.by + ahead_a, u.by);
    to[i] = long_number(before_b - before_a + more - (ahead_b - ahead_a) / u.by);
  }
  return 1;
}

/* ---- as a text ------------------------------------------------------------------------------------------------------- */

static const char months[12][10] = { "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December" };

static inline uint8_t *digits(uint8_t *to, uint32_t n, uint32_t width) {
  for (uint32_t i = width; i > 0; i--, n /= 10) to[i - 1] = (uint8_t)('0' + n % 10);
  return to + width;
}

/* A format, how much room a text needs at most, and for how long it stays the same. */
typedef struct { bytes at; uint32_t size, room, lasts; } format;

static format format_in(const slot *text) {
  format f = { text->at + 4, text->size - 5, 0, A_DAY };
  uint32_t lasts = A_DAY;
  for (uint32_t i = 0; i < f.size; i++) {
    if (f.at[i] != '%') { f.room++; continue; }
    f.room += 9;
    switch (f.at[++i]) {
      case 'H': lasts = 3600000; break;
      case 'M': lasts = 60000; break;
      case 'S': lasts = 1000; break;
      case 'L': case 'z': case 'Z': lasts = 1; break;
    }
    if (lasts < f.lasts) f.lasts = lasts;
  }
  return f;
}

/* by how many minutes clocks are ahead, as a number or as hours and minutes */
static uint8_t *offset(uint8_t *to, int32_t minutes, int is_number) {
  const uint32_t n = (uint32_t)(minutes < 0 ? -minutes : minutes);
  if (minutes < 0 || !is_number) *to++ = minutes < 0 ? '-' : '+';
  return is_number ? digits(to, n, n < 10 ? 1 : n < 100 ? 2 : n < 1000 ? 3 : 4) : digits(to, n / 60 * 100 + n % 60, 4);
}

/* Where it ends, or NULL for a year that does not have four digits. In all others the year of a week has four as well. */
static uint8_t *write_date(uint8_t *to, const format *f, int64_t shown, int32_t minutes) {
  const moment m = moment_of(shown);
  const on d = day_of_calendar(m.days);
  if (d.year < 1 || d.year > 9999) return NULL;
  for (uint32_t i = 0; i < f->size; i++) {
    const uint8_t c = f->at[i];
    if (c != '%') { *to++ = c; continue; }
    switch (f->at[++i]) {
      case 'Y': to = digits(to, (uint32_t)d.year, 4); break;
      case 'm': to = digits(to, d.month, 2); break;
      case 'd': to = digits(to, d.day, 2); break;
      case 'H': to = digits(to, m.time / 3600000, 2); break;
      case 'M': to = digits(to, m.time / 60000 % 60, 2); break;
      case 'S': to = digits(to, m.time / 1000 % 60, 2); break;
      case 'L': to = digits(to, m.time % 1000, 3); break;
      case 'j': to = digits(to, day_of_year(m.days), 3); break;
      case 'w': to = digits(to, weekday(m.days) + 1, 1); break;
      case 'u': to = digits(to, iso_weekday(m.days), 1); break;
      case 'U': to = digits(to, week(m.days), 2); break;
      case 'V': to = digits(to, iso_week(m.days), 2); break;
      case 'G': to = digits(to, (uint32_t)iso_year(m.days), 4); break;
      case 'b': to = (uint8_t *)memcpy(to, months[d.month - 1], 3) + 3; break;
      case 'B': { const size_t size = strlen(months[d.month - 1]); to = (uint8_t *)memcpy(to, months[d.month - 1], size) + size; break; }
      case 'Z': to = offset(to, minutes, 1); break;
      case 'z': to = offset(to, minutes, 0); break;
      default: *to++ = '%';
    }
  }
  return to;
}

/* How far clocks are ahead is asked for a whole second, which before 1970 is the next one: so that is not known here. */
static int minutes_ahead(const slot *shown, const slot *when, int32_t *minutes) {
  const int64_t ms = instant(when);
  *minutes = (int32_t)((shown->whole - ms) / 60000);
  return ms >= 0 || ms % 1000 == 0;
}

/* One that has the same text as the one before shares it, if all of that is in what clocks show. */
static int texts(desk *f, const node *n, state *s, uint64_t rows, const slot *v, slot *to) {
  const format spec = format_in(&node_at(f, n->parts[1])->constant);
  const slot *when = n->n_parts > 2 ? values_of(f, n->parts[2], rows) : NULL;
  slot last = odd_value;
  int64_t from = 0;
  if (n->n_parts > 2 && !when) return 0;
  for_each_bit(i, rows) {
    if (when || last.type == ODD || v[i].whole < from || v[i].whole - from >= spec.lasts) {
      int32_t minutes = 0;
      if (f->work > f->much_work) return stop(f, PAUSE);
      f->work += 8 + spec.size;
      last = odd_value;
      if (!when || minutes_ahead(&v[i], &when[i], &minutes)) {
        uint8_t *at = make_room_at(f, n->level, (size_t)spec.room + 5), *end;
        if (!at) return 0;
        if ((end = write_date(at + 4, &spec, v[i].whole, minutes))) {
          const uint32_t size = (uint32_t)(end - at) - 3;
          const uint32_t little = little32(size);
          memcpy(at, &little, 4);
          *end = 0;
          last = (slot){ .type = STRING, .size = 4 + size, .at = at };
          from = v[i].whole - (int64_t)moment_of(v[i].whole).time % spec.lasts;
        }
      }
    }
    to[i] = last;
    settle(s, 1ull << i, ONE_TYPE(last.type));
  }
  return 1;
}

/* ---- all of them ------------------------------------------------------------------------------------------------------ */

int compute_date(desk *f, const node *n, state *s, uint64_t rows) {
  node its = *n;
  arguments a;
  its.n_parts = n->operator == UNITS_BETWEEN ? 2 : 1; /* behind the dates there is what is constant, or the same dates once more */
  if (!have_arguments(f, &its, rows, DATES, 0, &a)) return 0;
  slot *to = room_of(f, s);
  if (!to) return 0;
  a.odd |= a.others;
  settle(s, a.nulls | a.odd, put_for(to, a.nulls, null_value) | put_for(to, a.odd, odd_value));
  if (!a.usual) return 1;
  const slot *v = known_at(f, n->parts[0]);
  f->work += 4 * (size_t)__builtin_popcountll(a.usual);
  switch (n->operator) {
    case CLOCK_TIME: { const clocks c = clocks_in(f, n->parts[1]); clock_times(&c, v, a.usual, to); break; }
    case START_OF: {
      const units u = units_in(f, n->parts[1]);
      if (u.kind == IN_MILLISECONDS) starts_by_clock(&u, v, a.usual, to);
      else { const clocks c = clocks_in(f, n->parts[2]); starts(&u, &c, v, a.usual, to); }
      break;
    }
    case TEXT_OF_DATE: return texts(f, n, s, a.usual, v, to);
    case UNITS_BETWEEN: if (!units_between(f, n, a.usual, to)) return 0; break;
    default: for_each_bit(i, a.usual) to[i] = part_of(n->operator, v[i].whole);
  }
  return settle(s, a.usual, types_among(to, a.usual));
}
