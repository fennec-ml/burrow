// What this package has instead of parts of js_of_ocaml's runtime. That one brings a file system and the arrays of Bigarray
// along, and puts its own handler on every uncaught error of the program that it is in.

//Provides: caml_custom_ops
//Requires: caml_int64_compare, caml_int64_hash
var caml_custom_ops = { _j: { compare: caml_int64_compare, hash: caml_int64_hash } };

//Provides: caml_maybe_attach_backtrace const
function caml_maybe_attach_backtrace(exn, force) {
  return exn;
}

//Provides: burrow_hash
//Requires: caml_int64_hash
function burrow_hash(v) {
  if (typeof v === "string") {
    var h = 0;
    for (var i = 0; i < v.length; i++) h = (Math.imul(h, 31) + v.charCodeAt(i)) | 0;
    return h;
  }
  if (typeof v === "number") return (v * 2654435761) | 0;
  if (Array.isArray(v)) return v.reduce((h, x) => (Math.imul(h, 31) + burrow_hash(x)) | 0, 1);
  return caml_int64_hash(v);
}

// MongoDB's patterns have no \u. Some minifiers write every letter so that is not ASCII, and bun always does.

//Provides: burrow_pattern
function burrow_pattern(regex) {
  return regex.source.replace(/\\(?:u([\da-f]{4})|u\{([\da-f]+)\}|[^])/gi, function (all, unit, point) {
    if (!unit && !(point && (regex.unicode || regex.unicodeSets))) return all;
    var c = String.fromCodePoint(parseInt(unit || point, 16));
    return c < "\x80" && /\W/.test(c) ? "\\" + c : c;
  });
}

// Which characters have a property of Unicode, from which to which. JavaScript has tables of them for its own patterns, but only
// answers for one character after the other. Behind the third plane nearly all blocks are the same throughout. For MongoDB the name
// of a script means all that is written with it, categories have no long names, and any case will do.

//Provides: burrow_properties
var burrow_properties = Object.create(null);

//Provides: burrow_property
//Requires: burrow_properties
function burrow_property(name) {
  if (name in burrow_properties) return burrow_properties[name];
  var pattern = function (property) {
    try {
      return new RegExp("\\p{" + property + "}", "u");
    } catch (_) {}
  };
  var words = name.replace(/[ -]/g, "_").replace(/[a-z]+/gi, function (word) {
    return word.charAt(0).toUpperCase() + word.slice(1).toLowerCase();
  });
  var script = /^Sc(ript|x|ript_?Extensions)?[=:](.*)/.exec(words);
  var category = pattern("gc=" + words);
  if (/^(Gc|General_?Category)[=:]|^Assigned$/.test(words) || (category && name.length > 2)) return 0;
  var inside = script ? pattern((/^(ript)?$/.test(script[1] || "") ? "sc=" : "scx=") + script[2]) : category || pattern("scx=" + words) || pattern(name) || pattern(words);
  if (!inside) return 0;
  var ranges = 0;
  var end = -1;
  for (var c = 0x110000; c > 0; ) {
    var block = (c - 1) >> 12;
    var size = block < 0x40 || block === 0xe0 || block % 16 === 15 ? 1 : 0x1000;
    c -= size;
    if (!inside.test(String.fromCodePoint(c))) {
      if (end >= 0) ranges = [0, [0, c + size, end], ranges];
      end = -1;
    } else if (end < 0) end = c + size - 1;
  }
  if (end >= 0) ranges = [0, [0, 0, end], ranges];
  return (burrow_properties[name] = [0, ranges]);
}

// The table of capital letters, for each that has a small one: from where to where, and how far that is. Few blocks have any.

//Provides: burrow_capitals
function burrow_capitals() {
  var table = [0];
  var alone = function (text, otherwise) {
    return text.length === (text.codePointAt(0) > 0xffff ? 2 : 1) ? text : otherwise;
  };
  for (var c = 0; c < 0x1f000; c++) {
    if (c % 64 === 0) {
      var block = "";
      for (var i = 0; i < 64; i++) block += String.fromCodePoint(c + i);
      if (block.toLowerCase() === block.toUpperCase()) {
        c += 63;
        continue;
      }
    }
    var letter = String.fromCodePoint(c);
    var large = alone(letter.toUpperCase(), letter);
    var distance = alone(large.toLowerCase(), large).codePointAt(0) - c;
    // the capital letter of the one without a dot, which Turkish has, is that of another
    if (!distance || c === 0x131) continue;
    var last = table.length - 1;
    if (distance === table[last] && table[last - 1] === c - (distance === 1 ? 2 : 1)) table[last - 1] = c;
    else table.push(c, c, distance);
  }
  return table;
}

// An OCaml string is UTF-8 with a byte to each unit. The encoders of the platform are good at long texts, and take most of their
// time only to begin, which a name or a word is not worth.

//Provides: burrow_encode const
//Requires: jsoo_text_encoder, caml_string_of_array
function burrow_encode(s) {
  return caml_string_of_array(jsoo_text_encoder.encode(s));
}

//Provides: caml_string_of_jsstring const
//Requires: jsoo_is_ascii, burrow_encode
function caml_string_of_jsstring(s) {
  if (jsoo_is_ascii(s)) return s;
  if (s.length > 80) return burrow_encode(s);
  var bytes = [];
  for (var i = 0; i < s.length; i++) {
    var c = s.charCodeAt(i);
    if (c < 0x80) bytes.push(c);
    else if (c < 0x800) bytes.push(0xc0 | (c >> 6), 0x80 | (c & 63));
    else if (c >= 0xd800 && c < 0xe000) return burrow_encode(s); // one half of a character
    else bytes.push(0xe0 | (c >> 12), 0x80 | ((c >> 6) & 63), 0x80 | (c & 63));
  }
  return String.fromCharCode.apply(null, bytes);
}

//Provides: burrow_decode const
//Requires: jsoo_text_decoder
function burrow_decode(s) {
  var bytes = new Uint8Array(s.length);
  for (var i = 0; i < s.length; i++) bytes[i] = s.charCodeAt(i);
  return jsoo_text_decoder.decode(bytes);
}

//Provides: caml_jsstring_of_string const
//Requires: jsoo_is_ascii, burrow_decode
function caml_jsstring_of_string(s) {
  if (jsoo_is_ascii(s)) return s;
  if (s.length > 160) return burrow_decode(s);
  var units = [];
  for (var i = 0; i < s.length; i++) {
    var c = s.charCodeAt(i);
    if (c < 0x80) units.push(c);
    else if (c < 0xe0) units.push(((c & 31) << 6) | (s.charCodeAt(++i) & 63));
    else if (c < 0xf0) units.push(((c & 15) << 12) | ((s.charCodeAt(++i) & 63) << 6) | (s.charCodeAt(++i) & 63));
    else return burrow_decode(s);
  }
  return String.fromCharCode.apply(null, units);
}

// The standard library reads these as it starts.

//Provides: caml_fs_init const
function caml_fs_init() {
  return 0;
}

//Provides: caml_sys_const_max_wosize const
function caml_sys_const_max_wosize() {
  return 0x1fffffff;
}

//Provides: caml_sys_const_ostype_unix const
function caml_sys_const_ostype_unix() {
  return 1;
}

//Provides: caml_sys_const_ostype_win32 const
function caml_sys_const_ostype_win32() {
  return 0;
}

//Provides: caml_sys_const_ostype_cygwin const
function caml_sys_const_ostype_cygwin() {
  return 0;
}

//Provides: caml_sys_executable_name const
function caml_sys_executable_name() {
  return "";
}

//Provides: caml_sys_proc_self_exe const
function caml_sys_proc_self_exe() {
  return 0;
}

//Provides: caml_sys_get_config const
function caml_sys_get_config() {
  return [0, "Unix", 32, 0];
}

//Provides: caml_sys_io_buffer_size const
function caml_sys_io_buffer_size() {
  return 65536;
}

//Provides: caml_ml_open_descriptor_in const
function caml_ml_open_descriptor_in(_) {
  return 0;
}

//Provides: caml_ml_open_descriptor_out const
function caml_ml_open_descriptor_out(_) {
  return 0;
}

//Provides: caml_ml_out_channels_list const
function caml_ml_out_channels_list(_) {
  return 0;
}

//Provides: caml_ml_flush const
function caml_ml_flush(_) {
  return 0;
}
