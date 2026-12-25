// Backtraces: what a program that fails prints after its message (see `backtrace.rs`, the
// program's side). It walks the chain of frame pointers from here up to `main`, naming each
// frame's function from the table the program carries, `ds_frames`.
//
// Only the program's own functions are named. A function that LLVM inlined has no frame of
// its own, so it shows as the function it was inlined into, except the one that failed:
// it gives its name.
//
// With debug info (on Linux), each frame also says where it was, and the functions inlined
// into it get frames of their own: the program reads its own DWARF as it fails (`dwarf_*`,
// below), its line table and the inlined functions in its debug info. Only Duckstruct's
// compile unit is read, which is DWARF 4. Anything it doesn't expect leaves the backtrace
// as names only.

#ifdef __linux__
#define _GNU_SOURCE
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// A function the program defines: where its code starts, its name in the source, or null
// for one the program has no name for (the runtime's, the last, which marks the end of the
// program's code), and whether it's the top of what failed: `main`, or the test runner.
//
// Or, with `top` IS_TABLE, `start` is a table of more of them: those of one unit of a program made in
// units (see `units.rs`). Its first row has how many follow it, in `top`.
#define IS_TABLE 2
typedef struct {
  const char *start;
  const char *name;
  int64_t top;
} Function;

extern const Function ds_frames[];
extern const int64_t ds_frames_len;

// The most lines printed: a recursion takes one, however deep.
#define MOST_LINES 64

// Of `found` and the `len` functions from `rows`, the one that starts nearest before `at`.
static const Function *nearest(const Function *found, const Function *rows, int64_t len,
                               const char *at) {
  for (int64_t i = 0; i < len; i++) {
    if (rows[i].top == IS_TABLE) {
      const Function *table = (const Function *)(const void *)rows[i].start;
      found = nearest(found, table + 1, table->top, at);
    } else if (rows[i].start <= at && (!found || rows[i].start > found->start)) {
      found = &rows[i];
    }
  }
  return found;
}

// The function whose code `at` is in, or null for none of the program's.
static const Function *function_at(const char *at) {
  return nearest(NULL, ds_frames, ds_frames_len, at);
}


// What a backtrace calls each source file, by its path in the line table, and each function
// by its name in the debug info (null for none), with whether it's the top of what failed.
// Empty without debug info.
typedef struct {
  const char *path;
  const char *label;
} DebugFile;
typedef struct {
  const char *debug_name;
  const char *name;
  int64_t top;
} DebugName;

extern const DebugFile ds_debug_files[];
extern const int64_t ds_debug_files_len;
extern const DebugName ds_debug_names[];
extern const int64_t ds_debug_names_len;

// Where a frame was, `src/main.ds:3:5`: empty for nowhere known.
#define PLACE_SIZE 256

// One of the functions a frame was in: its name, null for none to show, and where it was.
typedef struct {
  const char *name;
  int64_t top;
  char place[PLACE_SIZE];
} Inlined;

// The most functions one frame can be in, itself and those inlined into it.
#define MOST_INLINED 32

#ifdef __linux__

#include <elf.h>
#include <fcntl.h>
#include <link.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

// Bytes being read, which can't be read past: a read past the end gives 0 and marks it bad.
typedef struct {
  const uint8_t *at;
  const uint8_t *end;
  int bad;
} Cursor;

static int has(Cursor *c, uint64_t n) {
  if (c->bad || (uint64_t)(c->end - c->at) < n) {
    c->bad = 1;
    return 0;
  }
  return 1;
}

static uint64_t fixed(Cursor *c, int size) {
  if (!has(c, (uint64_t)size)) return 0;
  uint64_t v = 0;
  for (int i = 0; i < size; i++) v |= (uint64_t)c->at[i] << (8 * i);
  c->at += size;
  return v;
}

static void skip(Cursor *c, uint64_t n) {
  if (has(c, n)) c->at += n;
}

static uint64_t uleb(Cursor *c) {
  uint64_t v = 0;
  for (int shift = 0; has(c, 1); shift += 7) {
    uint8_t b = *c->at++;
    if (shift < 64) v |= (uint64_t)(b & 0x7f) << shift;
    if (!(b & 0x80)) return v;
  }
  return 0;
}

static int64_t sleb(Cursor *c) {
  int64_t v = 0;
  int shift = 0;
  while (has(c, 1)) {
    uint8_t b = *c->at++;
    if (shift < 64) v |= (int64_t)((uint64_t)(b & 0x7f) << shift);
    shift += 7;
    if (!(b & 0x80)) {
      if (shift < 64 && (b & 0x40)) v |= -((int64_t)1 << shift);
      return v;
    }
  }
  return 0;
}

// A NUL-terminated string where the cursor is, or null.
static const char *text(Cursor *c) {
  const uint8_t *nul = c->bad ? NULL : memchr(c->at, 0, (size_t)(c->end - c->at));
  if (!nul) {
    c->bad = 1;
    return NULL;
  }
  const char *t = (const char *)c->at;
  c->at = nul + 1;
  return t;
}

typedef struct {
  const uint8_t *start;
  uint64_t size;
} Section;

// A function's code, or an inlined call's: where it is, how deep in the tree, the function's
// name in the debug info, and for an inlined call, where the call is.
typedef struct {
  uint64_t low, high;
  int depth;
  const char *name;
  uint64_t call_file, call_line, call_column;
} Span;

// What's read of the program's debug info, once.
static struct {
  int tried;
  int ready;
  uintptr_t bias;
  Section info, abbrev, line, str, ranges;
  // Duckstruct's compile unit: where it starts and ends in `.debug_info`, its address size,
  // directory, line table and base address.
  const uint8_t *unit, *unit_end, *dies;
  int address_size;
  const char *comp_dir;
  uint64_t stmt_list, base;
  // Its abbreviations, by code.
  struct {
    uint64_t code, tag;
    int children;
    const uint8_t *specs;
  } *abbrevs;
  uint64_t abbrevs_len;
  // Its functions and inlined calls, in the order of the tree.
  Span *spans;
  uint64_t spans_len, spans_cap;
} dwarf;

static int found_bias(struct dl_phdr_info *info, size_t size, void *bias) {
  (void)size;
  // The first is the program itself.
  *(uintptr_t *)bias = (uintptr_t)info->dlpi_addr;
  return 1;
}

static int dwarf_sections(void) {
  int fd = open("/proc/self/exe", O_RDONLY | O_CLOEXEC);
  if (fd < 0) return 0;
  struct stat st;
  if (fstat(fd, &st) != 0 || st.st_size < (off_t)sizeof(Elf64_Ehdr)) {
    close(fd);
    return 0;
  }
  uint64_t size = (uint64_t)st.st_size;
  const uint8_t *file = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
  close(fd);
  if (file == MAP_FAILED) return 0;
  const Elf64_Ehdr *eh = (const Elf64_Ehdr *)file;
  if (memcmp(eh->e_ident, ELFMAG, SELFMAG) != 0 || eh->e_ident[EI_CLASS] != ELFCLASS64 ||
      eh->e_ident[EI_DATA] != ELFDATA2LSB || eh->e_shentsize != sizeof(Elf64_Shdr) ||
      eh->e_shoff > size || (uint64_t)eh->e_shnum * sizeof(Elf64_Shdr) > size - eh->e_shoff ||
      eh->e_shstrndx >= eh->e_shnum)
    return 0;
  const Elf64_Shdr *sections = (const Elf64_Shdr *)(file + eh->e_shoff);
  const Elf64_Shdr *names = &sections[eh->e_shstrndx];
  if (names->sh_offset > size || names->sh_size > size - names->sh_offset) return 0;
  for (int i = 0; i < eh->e_shnum; i++) {
    const Elf64_Shdr *sh = &sections[i];
    if (sh->sh_name >= names->sh_size || sh->sh_type == SHT_NOBITS ||
        (sh->sh_flags & SHF_COMPRESSED) || sh->sh_offset > size ||
        sh->sh_size > size - sh->sh_offset)
      continue;
    const char *name = (const char *)file + names->sh_offset + sh->sh_name;
    if (!memchr(name, 0, names->sh_size - sh->sh_name)) continue;
    Section section = {file + sh->sh_offset, sh->sh_size};
    if (strcmp(name, ".debug_info") == 0) dwarf.info = section;
    else if (strcmp(name, ".debug_abbrev") == 0) dwarf.abbrev = section;
    else if (strcmp(name, ".debug_line") == 0) dwarf.line = section;
    else if (strcmp(name, ".debug_str") == 0) dwarf.str = section;
    else if (strcmp(name, ".debug_ranges") == 0) dwarf.ranges = section;
  }
  return dwarf.info.start && dwarf.abbrev.start && dwarf.line.start;
}

// What a debug info entry says, of what's read here.
typedef struct {
  uint64_t tag;
  int children;
  const char *name, *producer, *comp_dir;
  uint64_t low, high, ranges, origin, call_file, call_line, call_column, stmt_list;
  int has_low, has_high, high_is_offset, has_ranges, has_origin, has_stmt_list;
} Die;

// Reads an attribute's value in `form`: a number into `value`, a string into `string`.
// 0 for a form it doesn't know.
static int dwarf_form(Cursor *c, uint64_t form, int64_t implicit, uint64_t *value,
                      const char **string) {
  *value = 0;
  *string = NULL;
  switch (form) {
  case 0x01: *value = fixed(c, dwarf.address_size); return 1; // addr
  case 0x03: skip(c, fixed(c, 2)); return 1; // block2
  case 0x04: skip(c, fixed(c, 4)); return 1; // block4
  case 0x05: *value = fixed(c, 2); return 1; // data2
  case 0x06: *value = fixed(c, 4); return 1; // data4
  case 0x07: *value = fixed(c, 8); return 1; // data8
  case 0x08: *string = text(c); return 1; // string
  case 0x09: case 0x18: skip(c, uleb(c)); return 1; // block, exprloc
  case 0x0a: skip(c, fixed(c, 1)); return 1; // block1
  case 0x0b: *value = fixed(c, 1); return 1; // data1
  case 0x0c: *value = fixed(c, 1); return 1; // flag
  case 0x0d: *value = (uint64_t)sleb(c); return 1; // sdata
  case 0x0e: { // strp
    uint64_t at = fixed(c, 4);
    if (dwarf.str.start && at < dwarf.str.size &&
        memchr(dwarf.str.start + at, 0, dwarf.str.size - at))
      *string = (const char *)dwarf.str.start + at;
    return 1;
  }
  case 0x0f: *value = uleb(c); return 1; // udata
  case 0x10: case 0x17: *value = fixed(c, 4); return 1; // ref_addr, sec_offset
  case 0x11: *value = fixed(c, 1); return 1; // ref1
  case 0x12: *value = fixed(c, 2); return 1; // ref2
  case 0x13: *value = fixed(c, 4); return 1; // ref4
  case 0x14: case 0x20: *value = fixed(c, 8); return 1; // ref8, ref_sig8
  case 0x15: *value = uleb(c); return 1; // ref_udata
  case 0x16: return dwarf_form(c, uleb(c), implicit, value, string); // indirect
  case 0x19: *value = 1; return 1; // flag_present
  case 0x21: *value = (uint64_t)implicit; return 1; // implicit_const
  default: return 0;
  }
}

// Reads the entry at `c`: 1, or 0 for the null entry that ends a list of children, or -1.
static int dwarf_die(Cursor *c, Die *d) {
  memset(d, 0, sizeof *d);
  uint64_t code = uleb(c);
  if (c->bad) return -1;
  if (code == 0) return 0;
  uint64_t i = code - 1;
  if (i >= dwarf.abbrevs_len || dwarf.abbrevs[i].code != code) {
    for (i = 0; i < dwarf.abbrevs_len && dwarf.abbrevs[i].code != code; i++) {}
    if (i == dwarf.abbrevs_len) return -1;
  }
  d->tag = dwarf.abbrevs[i].tag;
  d->children = dwarf.abbrevs[i].children;
  Cursor specs = {dwarf.abbrevs[i].specs, dwarf.abbrev.start + dwarf.abbrev.size, 0};
  for (;;) {
    uint64_t attr = uleb(&specs), form = uleb(&specs);
    int64_t implicit = form == 0x21 ? sleb(&specs) : 0;
    if (specs.bad) return -1;
    if (attr == 0 && form == 0) return c->bad ? -1 : 1;
    uint64_t v;
    const char *s;
    if (!dwarf_form(c, form, implicit, &v, &s)) return -1;
    switch (attr) {
    case 0x03: d->name = s; break;
    case 0x11: d->low = v; d->has_low = 1; break;
    case 0x12: d->high = v; d->has_high = 1; d->high_is_offset = form != 0x01; break;
    case 0x10: d->stmt_list = v; d->has_stmt_list = 1; break;
    case 0x1b: d->comp_dir = s; break;
    case 0x25: d->producer = s; break;
    case 0x55: d->ranges = v; d->has_ranges = 1; break;
    case 0x31: case 0x47: d->origin = v; d->has_origin = 1; break; // abstract origin, spec.
    case 0x58: d->call_file = v; break;
    case 0x59: d->call_line = v; break;
    case 0x57: d->call_column = v; break;
    }
  }
}

// The name of the function the entry at `offset` in the unit is, through what it's an
// instance of.
static const char *dwarf_name_at(uint64_t offset) {
  for (int hops = 0; hops < 8; hops++) {
    if (offset >= (uint64_t)(dwarf.unit_end - dwarf.unit)) return NULL;
    Cursor c = {dwarf.unit + offset, dwarf.unit_end, 0};
    Die d;
    if (dwarf_die(&c, &d) != 1) return NULL;
    if (d.name) return d.name;
    if (!d.has_origin) return NULL;
    offset = d.origin;
  }
  return NULL;
}

static void dwarf_span(uint64_t low, uint64_t high, int depth, const Die *d, const char *name) {
  if (high <= low) return;
  if (dwarf.spans_len == dwarf.spans_cap) {
    uint64_t cap = dwarf.spans_cap ? dwarf.spans_cap * 2 : 256;
    void *grown = realloc(dwarf.spans, cap * sizeof *dwarf.spans);
    if (!grown) return;
    dwarf.spans = grown;
    dwarf.spans_cap = cap;
  }
  dwarf.spans[dwarf.spans_len].low = low;
  dwarf.spans[dwarf.spans_len].high = high;
  dwarf.spans[dwarf.spans_len].depth = depth;
  dwarf.spans[dwarf.spans_len].name = name;
  dwarf.spans[dwarf.spans_len].call_file = d->call_file;
  dwarf.spans[dwarf.spans_len].call_line = d->call_line;
  dwarf.spans[dwarf.spans_len].call_column = d->call_column;
  dwarf.spans_len++;
}

// Notes where the code of `d`, a function or an inlined call, is.
static void dwarf_spans_of(const Die *d, int depth) {
  const char *name = d->name ? d->name : d->has_origin ? dwarf_name_at(d->origin) : NULL;
  if (d->has_low && d->has_high) {
    dwarf_span(d->low, d->high_is_offset ? d->low + d->high : d->high, depth, d, name);
  } else if (d->has_ranges && dwarf.ranges.start && d->ranges < dwarf.ranges.size) {
    Cursor c = {dwarf.ranges.start + d->ranges, dwarf.ranges.start + dwarf.ranges.size, 0};
    uint64_t base = dwarf.base;
    uint64_t most = dwarf.address_size == 8 ? UINT64_MAX : UINT32_MAX;
    for (int i = 0; i < 4096; i++) {
      uint64_t start = fixed(&c, dwarf.address_size), end = fixed(&c, dwarf.address_size);
      if (c.bad || (start == 0 && end == 0)) break;
      if (start == most) base = end;
      else dwarf_span(base + start, base + end, depth, d, name);
    }
  }
}

// Finds Duckstruct's compile unit, reads its abbreviations and notes where its functions and
// inlined calls are.
static int dwarf_unit(void) {
  Cursor units = {dwarf.info.start, dwarf.info.start + dwarf.info.size, 0};
  while (has(&units, 11)) {
    const uint8_t *start = units.at;
    uint64_t length = fixed(&units, 4);
    if (length >= 0xfffffff0 || !has(&units, length)) return 0;
    const uint8_t *end = units.at + length;
    uint64_t version = fixed(&units, 2);
    uint64_t abbrev_at = fixed(&units, 4);
    int address_size = (int)fixed(&units, 1);
    if (version != 4 || abbrev_at >= dwarf.abbrev.size ||
        (address_size != 4 && address_size != 8)) {
      units.at = end;
      continue;
    }
    // Its abbreviations.
    free(dwarf.abbrevs);
    dwarf.abbrevs = NULL;
    dwarf.abbrevs_len = 0;
    uint64_t cap = 0;
    Cursor a = {dwarf.abbrev.start + abbrev_at, dwarf.abbrev.start + dwarf.abbrev.size, 0};
    for (;;) {
      uint64_t code = uleb(&a);
      if (a.bad) return 0;
      if (code == 0) break;
      if (dwarf.abbrevs_len == cap) {
        cap = cap ? cap * 2 : 64;
        void *grown = realloc(dwarf.abbrevs, cap * sizeof *dwarf.abbrevs);
        if (!grown) return 0;
        dwarf.abbrevs = grown;
      }
      dwarf.abbrevs[dwarf.abbrevs_len].code = code;
      dwarf.abbrevs[dwarf.abbrevs_len].tag = uleb(&a);
      dwarf.abbrevs[dwarf.abbrevs_len].children = (int)fixed(&a, 1);
      dwarf.abbrevs[dwarf.abbrevs_len].specs = a.at;
      dwarf.abbrevs_len++;
      for (;;) {
        uint64_t attr = uleb(&a), form = uleb(&a);
        if (form == 0x21) sleb(&a);
        if (a.bad) return 0;
        if (attr == 0 && form == 0) break;
      }
    }
    dwarf.unit = start;
    dwarf.unit_end = end;
    dwarf.address_size = address_size;
    Die unit;
    if (dwarf_die(&units, &unit) != 1 || unit.tag != 0x11 || !unit.producer ||
        strcmp(unit.producer, "duckstruct") != 0 || !unit.has_stmt_list) {
      units.at = end;
      continue;
    }
    dwarf.dies = units.at;
    dwarf.comp_dir = unit.comp_dir ? unit.comp_dir : "";
    dwarf.stmt_list = unit.stmt_list;
    dwarf.base = unit.has_low ? unit.low : 0;
    // Its functions (0x2e) and inlined calls (0x1d), at each depth in the tree.
    int depth = 0;
    Cursor c = {units.at, end, 0};
    while (c.at < end) {
      Die d;
      int got = dwarf_die(&c, &d);
      if (got < 0) return 0;
      if (got == 0) {
        if (--depth < 0) break;
        continue;
      }
      if (d.tag == 0x2e || d.tag == 0x1d) dwarf_spans_of(&d, depth);
      if (d.children) depth++;
    }
    return 1;
  }
  return 0;
}

// Reads the debug info, the first time: whether there's what's needed.
static int dwarf_ready(void) {
  if (dwarf.tried) return dwarf.ready;
  dwarf.tried = 1;
  if (ds_debug_files_len == 0) return 0;
  dl_iterate_phdr(found_bias, &dwarf.bias);
  dwarf.ready = dwarf_sections() && dwarf_unit();
  return dwarf.ready;
}

// What a backtrace calls file `number` of the line table whose header `c` is at, after
// its version: written into `out`.
static void dwarf_file(Cursor c, int version, uint64_t number, char *out, size_t size) {
  out[0] = 0;
  // header_length, minimum_instruction_length, (maximum_operations_per_instruction),
  // default_is_stmt, line_base, line_range, opcode_base, standard_opcode_lengths.
  skip(&c, 4);
  skip(&c, version >= 4 ? 2 : 1);
  skip(&c, 3);
  uint64_t opcode_base = fixed(&c, 1);
  skip(&c, opcode_base ? opcode_base - 1 : 0);
  const char *dirs[256];
  int dirs_len = 0;
  for (;;) {
    const char *dir = text(&c);
    if (!dir || !*dir) break;
    if (dirs_len < 256) dirs[dirs_len++] = dir;
  }
  for (uint64_t n = 1;; n++) {
    const char *name = text(&c);
    if (!name || !*name) return;
    uint64_t dir = uleb(&c);
    uleb(&c);
    uleb(&c);
    if (c.bad) return;
    if (n != number) continue;
    const char *in = dir == 0 ? dwarf.comp_dir : dir <= (uint64_t)dirs_len ? dirs[dir - 1] : "";
    char path[PLACE_SIZE];
    if (name[0] == '/' || !*in) snprintf(path, sizeof path, "%s", name);
    else snprintf(path, sizeof path, "%s/%s", in, name);
    for (int64_t i = 0; i < ds_debug_files_len; i++) {
      if (strcmp(ds_debug_files[i].path, path) == 0) {
        snprintf(out, size, "%s", ds_debug_files[i].label);
        return;
      }
    }
    snprintf(out, size, "%s", path);
    return;
  }
}

// Where `file`, `line` and `column` are, as a backtrace says it: empty for line 0.
static void dwarf_place(uint64_t file, uint64_t line, uint64_t column, char *out) {
  out[0] = 0;
  if (line == 0 || dwarf.stmt_list >= dwarf.line.size) return;
  Cursor c = {dwarf.line.start + dwarf.stmt_list, dwarf.line.start + dwarf.line.size, 0};
  uint64_t length = fixed(&c, 4);
  if (length >= 0xfffffff0 || !has(&c, length)) return;
  c.end = c.at + length;
  int version = (int)fixed(&c, 2);
  if (version < 2 || version > 4) return;
  char label[PLACE_SIZE];
  dwarf_file(c, version, file, label, sizeof label);
  if (!label[0]) return;
  if (column) {
    snprintf(out, PLACE_SIZE, "%s:%llu:%llu", label, (unsigned long long)line,
             (unsigned long long)column);
  } else {
    snprintf(out, PLACE_SIZE, "%s:%llu", label, (unsigned long long)line);
  }
}

// The line table's row for `pc`: its file, line and column. 0 if there's none.
static int dwarf_row(uint64_t pc, uint64_t *file, uint64_t *line, uint64_t *column) {
  if (dwarf.stmt_list >= dwarf.line.size) return 0;
  Cursor c = {dwarf.line.start + dwarf.stmt_list, dwarf.line.start + dwarf.line.size, 0};
  uint64_t length = fixed(&c, 4);
  if (length >= 0xfffffff0 || !has(&c, length)) return 0;
  c.end = c.at + length;
  int version = (int)fixed(&c, 2);
  if (version < 2 || version > 4) return 0;
  uint64_t header_length = fixed(&c, 4);
  if (!has(&c, header_length)) return 0;
  const uint8_t *program = c.at + header_length;
  uint64_t min_length = fixed(&c, 1);
  if (version >= 4) fixed(&c, 1);
  fixed(&c, 1);
  int64_t line_base = (int8_t)fixed(&c, 1);
  uint64_t line_range = fixed(&c, 1);
  uint64_t opcode_base = fixed(&c, 1);
  const uint8_t *lengths = c.at;
  if (c.bad || line_range == 0 || opcode_base == 0) return 0;
  c.at = program;
  uint64_t address = 0, f = 1, l = 1, col = 0;
  int have_prev = 0;
  uint64_t prev_address = 0, prev_file = 0, prev_line = 0, prev_column = 0;
  while (c.at < c.end && !c.bad) {
    int row = 0, end_sequence = 0;
    uint64_t op = fixed(&c, 1);
    if (op >= opcode_base) {
      uint64_t adjusted = op - opcode_base;
      address += (adjusted / line_range) * min_length;
      l += (uint64_t)(line_base + (int64_t)(adjusted % line_range));
      row = 1;
    } else if (op == 0) {
      uint64_t len = uleb(&c);
      if (!has(&c, len) || len == 0) return 0;
      const uint8_t *next = c.at + len;
      uint64_t sub = fixed(&c, 1);
      if (sub == 1) row = end_sequence = 1;
      else if (sub == 2) address = fixed(&c, dwarf.address_size);
      c.at = next;
    } else {
      switch (op) {
      case 1: row = 1; break;
      case 2: address += uleb(&c) * min_length; break;
      case 3: l += (uint64_t)sleb(&c); break;
      case 4: f = uleb(&c); break;
      case 5: col = uleb(&c); break;
      case 8: address += ((255 - opcode_base) / line_range) * min_length; break;
      case 9: address += fixed(&c, 2); break;
      case 6: case 7: case 10: case 11: break;
      default:
        for (uint64_t i = 0; i < lengths[op - 1]; i++) uleb(&c);
      }
    }
    if (!row) continue;
    if (have_prev && prev_address <= pc && pc < address) {
      *file = prev_file;
      *line = prev_line;
      *column = prev_column;
      return 1;
    }
    have_prev = !end_sequence;
    prev_address = address;
    prev_file = f;
    prev_line = l;
    prev_column = col;
    if (end_sequence) {
      address = 0;
      f = 1;
      l = 1;
      col = 0;
    }
  }
  return 0;
}

// What a backtrace calls the function named `debug_name` in the debug info: 0 if it's none
// of the program's.
static int dwarf_named(const char *debug_name, const char **name, int64_t *top) {
  for (int64_t i = 0; debug_name && i < ds_debug_names_len; i++) {
    if (strcmp(ds_debug_names[i].debug_name, debug_name) == 0) {
      *name = ds_debug_names[i].name;
      *top = ds_debug_names[i].top;
      return 1;
    }
  }
  return 0;
}

// The functions the code at `pc` (an address in the running program) is in, innermost first,
// each with where it was: the function whose frame it is last. How many, 0 if it's not known.
static int dwarf_inlined(const char *pc, Inlined *out) {
  if (!dwarf_ready()) return 0;
  uint64_t at = (uint64_t)(uintptr_t)pc - dwarf.bias;
  // The spans `at` is in, outermost first: each in the one before, as they're in the order
  // of the tree.
  int chain[MOST_INLINED];
  int chain_len = 0;
  for (uint64_t i = 0; i < dwarf.spans_len; i++) {
    if (dwarf.spans[i].low > at || at >= dwarf.spans[i].high) continue;
    while (chain_len > 0 && dwarf.spans[chain[chain_len - 1]].depth >= dwarf.spans[i].depth)
      chain_len--;
    if (chain_len < MOST_INLINED) chain[chain_len++] = (int)i;
  }
  if (chain_len == 0) return 0;
  uint64_t file, line, column;
  char here[PLACE_SIZE] = "";
  if (dwarf_row(at, &file, &line, &column)) dwarf_place(file, line, column, here);
  for (int k = chain_len - 1, n = 0; k >= 0; k--, n++) {
    Inlined *f = &out[n];
    f->name = NULL;
    f->top = 0;
    dwarf_named(dwarf.spans[chain[k]].name, &f->name, &f->top);
    if (k == chain_len - 1) {
      memcpy(f->place, here, PLACE_SIZE);
    } else {
      const Span *inner = &dwarf.spans[chain[k + 1]];
      dwarf_place(inner->call_file, inner->call_line, inner->call_column, f->place);
    }
  }
  return chain_len;
}

#else

static int dwarf_inlined(const char *pc, Inlined *out) {
  (void)pc;
  (void)out;
  return 0;
}

#endif

// One line of a backtrace: a function, where it was, and how many calls in a row it was.
typedef struct {
  const char *name;
  char place[PLACE_SIZE];
  int64_t calls;
} Line;

// Adds a frame of `name` at `place` to `lines`: to the last line, if it's the same function at
// the same place (a recursion).
static void add_line(Line *lines, int *lines_len, int64_t *left_out, const char *name,
                     const char *place) {
  Line *last = *lines_len > 0 ? &lines[*lines_len - 1] : NULL;
  if (last && strcmp(last->name, name) == 0 && strcmp(last->place, place) == 0) {
    last->calls++;
  } else if (*lines_len < MOST_LINES) {
    lines[*lines_len].name = name;
    snprintf(lines[*lines_len].place, PLACE_SIZE, "%s", place);
    lines[*lines_len].calls = 1;
    (*lines_len)++;
  } else {
    (*left_out)++;
  }
}

// The backtrace of what called the function that calls this. `failed_in` is the name of the
// function that failed, or null for one without a name of its own to show.
//
// Where each frame was is where it called the next frame in. The first's is where it
// failed, which the line before the backtrace says (if it's in the program's own code).
void ds_backtrace(const char *failed_in) {
  static Line lines[MOST_LINES];
  int lines_len = 0;
  int64_t left_out = 0;
  if (failed_in) {
    // Its frame, if it has one, is the first the walk names, which counts it.
    lines[0].name = failed_in;
    lines[0].place[0] = 0;
    lines[0].calls = 0;
    lines_len = 1;
  }
  // Whether nothing's been named by the walk yet: the first it names has no place.
  int first = 1;
  // Whether the walk ended at a top that has a line of its own (`main`'s).
  int named_top = 0;
  int at_top = 0;
  void **frame = __builtin_frame_address(0);
  for (int64_t depth = 0; frame && depth < 1000000 && !at_top; depth++) {
    // What follows the call: the call itself is just before it.
    const char *returns_to = frame[1];
    const Function *f = function_at(returns_to - 1);
    const char *name = f ? f->name : NULL;
    Inlined in[MOST_INLINED];
    int in_len = f ? dwarf_inlined(returns_to - 1, in) : 0;
    // The functions inlined into this frame first, innermost first; then its own.
    for (int k = 0; k < in_len; k++) {
      int own = k == in_len - 1;
      const char *as = own ? name : in[k].name;
      if (!own && in[k].top) {
        // A test's body, inlined into the runner: the top of what failed, not named.
        at_top = 1;
        break;
      }
      if (!as) continue;
      add_line(lines, &lines_len, &left_out, as, first ? "" : in[k].place);
      first = 0;
    }
    if (in_len == 0 && name) {
      add_line(lines, &lines_len, &left_out, name, "");
      first = 0;
    }
    if (at_top) break;
    if (f && f->top) {
      named_top = name != NULL;
      break;
    }
    // Frames go up the stack, each a little above the last: anything else isn't one.
    void **next = frame[0];
    if (next <= frame || (char *)next - (char *)frame > (1 << 24)) break;
    frame = next;
  }
  if (failed_in && lines[0].calls == 0) lines[0].calls = 1;
  // What fails at its top has nothing to add to its message.
  if (lines_len == (named_top ? 1 : 0)) return;
  dprintf(2, "backtrace:\n");
  for (int i = 0; i < lines_len; i++) {
    dprintf(2, "  in %s", lines[i].name);
    if (lines[i].place[0]) dprintf(2, " at %s", lines[i].place);
    if (lines[i].calls > 1) dprintf(2, " (%lld calls)", (long long)lines[i].calls);
    dprintf(2, "\n");
  }
  if (left_out > 0) dprintf(2, "  and %lld more frames\n", (long long)left_out);
}
