/* GHC's JavaScript backend calls C FFI imports as global h$NAME functions and
   does not emit wrappers for library cbits.

   On GHC 9.12, boot bytestring is pure Haskell for arch(javascript), so the
   bytestring_* shims below are usually unused. text's pure-haskell path is
   still incomplete, and hashable/half still ship C FFI, so keep those shims.

   Concatenate this file in front of all.js (see nix/javascript.nix). Idempotent
   if applied twice (defines only when missing). */

(function (g) {
  "use strict";

  function byteArray(arr) {
    return arr.u8;
  }

  if (typeof g.h$bytestring_is_valid_utf8 !== "function") {
    g.h$bytestring_is_valid_utf8 = function (arr, off, len) {
      if (arguments.length === 2) {
        len = off;
        off = 0;
      }
      if (len === 0) {
        return 1;
      }
      var u8 = byteArray(arr);
      try {
        new TextDecoder("utf-8", { fatal: true }).decode(
          u8.subarray(off, off + len)
        );
        return 1;
      } catch (e) {
        return 0;
      }
    };
  }

  if (typeof g.h$_hs_bytestring_int_dec !== "function") {
    g.h$_hs_bytestring_int_dec = function (x, arr, off) {
      x = x | 0;
      var u8 = byteArray(arr);
      var start = off;
      var p = off;
      if (x < 0) {
        u8[p++] = 45;
        start = p;
        var xt = x;
        x = (x / 10) | 0;
        u8[p++] = 48 + ((x * 10 - xt) | 0);
        if (x === 0) {
          g.h$ret1 = p;
          return arr;
        }
        x = (-x) | 0;
      }
      do {
        xt = x;
        x = (x / 10) | 0;
        u8[p++] = 48 + ((xt - x * 10) | 0);
      } while (x);
      var i = start;
      var j = p - 1;
      while (i < j) {
        var c = u8[i];
        u8[i] = u8[j];
        u8[j] = c;
        i++;
        j--;
      }
      g.h$ret1 = p;
      return arr;
    };
  }

  if (typeof g.h$_hs_bytestring_int_dec_padded9 !== "function") {
    g.h$_hs_bytestring_int_dec_padded9 = function (x, arr, off) {
      x = x | 0;
      var u8 = byteArray(arr);
      var p = off + 9;
      do {
        var xt = x;
        x = (x / 10) | 0;
        u8[--p] = 48 + ((xt - x * 10) | 0);
      } while (x);
      while (p > off) {
        u8[--p] = 48;
      }
    };
  }

  /* _hs_text_memchr(p, off, len, c) -> offset from p, or -1.
     Ptr is (arr, arrOff). */
  if (typeof g.h$_hs_text_memchr !== "function") {
    g.h$_hs_text_memchr = function (arr, arrOff, off, len, c) {
      var u8 = byteArray(arr);
      var start = arrOff + off;
      var end = start + len;
      for (var i = start; i < end; i++) {
        if (u8[i] === c) {
          return i - arrOff;
        }
      }
      return -1;
    };
  }

  /* _hs_text_measure_off(src, off, len, cnt):
     bytes used by cnt UTF-8 characters, or -N if only N characters exist. */
  if (typeof g.h$_hs_text_measure_off !== "function") {
    g.h$_hs_text_measure_off = function (arr, arrOff, off, len, cnt) {
      var u8 = byteArray(arr);
      var start = arrOff + off;
      var i = start;
      var end = start + len;
      var remaining = cnt >>> 0;
      var seen = 0;
      while (i < end && remaining > 0) {
        var b = u8[i];
        if ((b & 0xc0) === 0x80) {
          i++;
          continue;
        }
        remaining--;
        seen++;
        i += 1 + (b >= 0xc0) + (b >= 0xe0) + (b >= 0xf0);
      }
      if (remaining === 0) {
        return (i - start) | 0;
      }
      return (-seen) | 0;
    };
  }

  /* HashMap only needs a stable mix, not native XXH3. */
  if (typeof g.h$hs_XXH3_64bits_withSeed_offset !== "function") {
    g.h$hs_XXH3_64bits_withSeed_offset = function (
      arr,
      arrOff,
      off,
      len,
      seedLo,
      seedHi
    ) {
      var u8 = byteArray(arr);
      var i = arrOff + off;
      var end = i + len;
      var lo = (seedLo >>> 0) ^ 0x811c9dc5;
      var hi = (seedHi >>> 0) ^ 0x01000193;
      while (i < end) {
        lo = Math.imul(lo ^ u8[i], 16777619) >>> 0;
        hi = Math.imul(hi ^ u8[i], 16777619) >>> 0;
        i++;
      }
      g.h$ret1 = hi;
      return lo;
    };
  }

  if (typeof g.h$hs_floatToHalf !== "function") {
    g.h$hs_floatToHalf = function (val) {
      var f32 = new Float32Array(1);
      var u32 = new Uint32Array(f32.buffer);
      f32[0] = val;
      var x = u32[0];
      var sign = (x >>> 16) & 0x8000;
      var exp = (x >>> 23) & 0xff;
      var mant = x & 0x7fffff;
      if (exp === 0xff) {
        return (sign | 0x7c00 | (mant ? 0x200 : 0) | (mant >>> 13)) & 0xffff;
      }
      var newExp = exp - 127 + 15;
      if (newExp >= 0x1f) {
        return (sign | 0x7c00) & 0xffff;
      }
      if (newExp <= 0) {
        if (newExp < -10) {
          return sign;
        }
        mant = (mant | 0x800000) >>> (1 - newExp);
        return (sign | (mant >>> 13)) & 0xffff;
      }
      return (sign | (newExp << 10) | (mant >>> 13)) & 0xffff;
    };
  }

  if (typeof g.h$hs_halfToFloat !== "function") {
    g.h$hs_halfToFloat = function (h) {
      h = h & 0xffff;
      var sign = (h & 0x8000) << 16;
      var exp = (h >>> 10) & 0x1f;
      var mant = h & 0x3ff;
      var u32 = new Uint32Array(1);
      var f32 = new Float32Array(u32.buffer);
      if (exp === 0) {
        if (mant === 0) {
          u32[0] = sign;
          return f32[0];
        }
        exp = 1;
        while ((mant & 0x400) === 0) {
          mant <<= 1;
          exp--;
        }
        mant &= 0x3ff;
        u32[0] = sign | ((exp + 127 - 15) << 23) | (mant << 13);
        return f32[0];
      }
      if (exp === 0x1f) {
        u32[0] = sign | 0x7f800000 | (mant << 13);
        return f32[0];
      }
      u32[0] = sign | ((exp + 127 - 15) << 23) | (mant << 13);
      return f32[0];
    };
  }
})(typeof globalThis !== "undefined" ? globalThis : this);
