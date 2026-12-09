"use strict";

/*
 * Decimal floating-point library for JavaScript.
 *
 * Numbers use radix 10000, with each Uint32Array limb representing four
 * decimal digits.  A value is sign * mantissa * radix^scale, and mantissa
 * limbs are stored least significant first.
 *
 * The implementation follows IEEE 854-1987 conventions as closely as this
 * radix allows, including rounding modes and sticky exception flags.
 */
const RADIX = 10000;

class dfp {
  constructor(value) {
    // DIGITS limb storage is deliberately larger than the minimum needed:
    // operating on four decimal digits at once improves performance.
    this.mant = new Uint32Array(dfp.DIGITS);
    this.coeff = this.mant;
    this.scale = 0;
    this.sign = 1;
    this.nans = dfp.FINITE;
    this.exp = 0;
    if (value instanceof dfp) {
      this.mant = new Uint32Array(value.mant);
      this.coeff = this.mant;
      this.scale = value.scale;
      this.sign = value.sign;
      this.nans = value.nans;
    } else if (value != null) {
      this.fromString(String(value));
    }
  }

  fromString(value) {
    let s = value.trim();
    // Handle the non-finite values before parsing decimal digits.
    if (s === "Infinity" || s === "+Infinity" || s === "Infinite") {
      this.nans = dfp.INFINITE;
      return;
    }
    if (s === "-Infinity" || s === "-Infinite") {
      this.sign = -1;
      this.nans = dfp.INFINITE;
      return;
    }
    if (/^(NaN|QNaN)$/i.test(s)) {
      this.nans = dfp.QNAN;
      return;
    }
    if (/^SNaN$/i.test(s)) {
      this.nans = dfp.SNAN;
      return;
    }

    let sign = 1;
    if (s[0] === "+" || s[0] === "-") {
      sign = s[0] === "-" ? -1 : 1;
      s = s.slice(1);
    }
    const match = s.match(/^(\d*)(?:\.(\d*))?(?:[eE]([+-]?\d+))?$/);
    if (!match) {
      this.nans = dfp.QNAN;
      return;
    }

    const integer = match[1] || "";
    const fraction = match[2] || "";
    const exponent = match[3] ? Number(match[3]) : 0;
    let digits = (integer + fraction).replace(/^0+/, "");
    this.sign = sign;
    if (!digits) {
      this.mant.fill(0);
      this.scale = 0;
      return;
    }

    let scale = exponent - fraction.length;
    const rounded = roundToPrecision(digits, scale, sign);
    digits = rounded.digits;
    scale = rounded.scale;
    this.setDigits(digits);
    this.scale = scale;
    this.normalize();
  }

  setDigits(digits) {
    const padded = digits.padStart(dfp.PRECISION, "0");
    const groups = new Uint32Array(dfp.DIGITS);
    let end = padded.length;
    for (let i = 0; i < groups.length; i++) {
      const start = Math.max(0, end - 4);
      groups[i] = Number(padded.slice(start, end));
      end = start;
    }
    this.mant = groups;
    this.coeff = this.mant;
  }

  getDigits() {
    let s = String(this.mant[this.mant.length - 1]);
    for (let i = this.mant.length - 2; i >= 0; i--) {
      s += String(this.mant[i]).padStart(4, "0");
    }
    return s.padStart(dfp.PRECISION, "0");
  }

  normalize() {
    // Non-zero mantissas are kept in radix-10000 form.  The final radix
    // digit is partially populated for precisions that are not multiples of
    // four, which requires an additional decimal rounding step.
    if (isZero(this.mant)) {
      this.mant.fill(0);
      this.scale = 0;
      this.exp = 0;
      return;
    }
    let digits = this.getDigits();
    const decimalExponent = this.scale + dfp.PRECISION - 1;
    const precision = Math.min(dfp.PRECISION, radixSignificantDigits(decimalExponent));
    let inexact = false;
    if (precision < dfp.PRECISION) {
      const retained = digits.slice(0, precision);
      const discarded = digits.slice(precision);
      digits = shouldRoundUp(retained, discarded, this.sign)
        ? incrementDigits(retained)
        : retained;
      inexact = /[1-9]/.test(discarded);
      if (digits.length > precision) {
        digits = digits.slice(0, precision);
        this.scale++;
      }
      digits = digits.padEnd(dfp.PRECISION, "0");
      this.setDigits(digits);
    }
    this.exp = Math.floor((this.scale + dfp.PRECISION - 1) / 4) + 1;
    if (this.exp > dfp.maxExp) {
      dfp.ieeeFlags |= dfp.FLAG_OVERFLOW;
      this.nans = dfp.INFINITE;
      this.mant.fill(0);
      this.scale = 0;
      return;
    }
    if (this.exp < dfp.minExp) {
      dfp.ieeeFlags |= dfp.FLAG_UNDERFLOW;
      const quantumScale = 4 * (dfp.minExp - dfp.DIGITS + 1);
      const shift = quantumScale - this.scale;
      if (shift > 0) {
        const digits = this.getDigits();
        if (shift > digits.length) {
          this.mant.fill(0);
          this.scale = 0;
          this.exp = 0;
          return;
        }
        const retainedLength = digits.length - shift;
        const retained = retainedLength > 0 ? digits.slice(0, retainedLength) : "0";
        const discarded = digits.slice(Math.max(0, retainedLength));
        const quantized = shouldRoundUp(retained, discarded, this.sign)
          ? incrementDigits(retained)
          : retained;
        if (!/[1-9]/.test(quantized)) {
          this.mant.fill(0);
          this.scale = 0;
          this.exp = 0;
          return;
        }
        const rounded = roundToPrecision(quantized, quantumScale, this.sign);
        this.setDigits(rounded.digits);
        this.scale = rounded.scale;
        this.exp = Math.floor((this.scale + dfp.PRECISION - 1) / 4) + 1;
      }
      return;
    }
    if (inexact) dfp.ieeeFlags |= dfp.FLAG_INEXACT;
  }

  newInstance(value) { return new dfp(value); }
  classify() { return this.nans; }
  copy() { return new dfp(this); }
  negate() { const r = new dfp(this); r.sign = -r.sign; return r; }

  static create(sign, nans) {
    const r = new dfp();
    r.sign = sign;
    r.nans = nans;
    return r;
  }
  static copysign(x, y) { const r = new dfp(x); r.sign = y.sign; return r; }
  static setRoundingMode(mode) { dfp.rMode = mode; }
  static getRoundingMode() { return dfp.rMode; }
  static getIEEEFlags() { return dfp.ieeeFlags; }
  static clearIEEEFlags() { dfp.ieeeFlags = 0; }
  static setIEEEFlags(flags) { dfp.ieeeFlags = flags; }
  static power10(exponent) { return new dfp("1e" + exponent); }
  static setPrecision(digits) {
    if (!Number.isInteger(digits) || digits < 1) {
      throw new RangeError("Precision must be a positive integer number of decimal digits");
    }
    dfp.PRECISION = digits;
    dfp.DIGITS = Math.ceil(digits / 4);
    dfp.zero = new dfp("0");
    dfp.one = new dfp("1");
    dfp.two = new dfp("2");
  }
  static setDigits(digits) {
    if (!Number.isInteger(digits) || digits < 1) {
      throw new RangeError("Digits must be a positive integer");
    }
    dfp.setPrecision(digits * 4);
  }

  lessThan(x) {
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN ||
        x.nans === dfp.SNAN || x.nans === dfp.QNAN) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return false;
    }
    return compare(this, x) < 0;
  }
  greaterThan(x) {
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN ||
        x.nans === dfp.SNAN || x.nans === dfp.QNAN) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return false;
    }
    return compare(this, x) > 0;
  }
  equal(x) {
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN ||
        x.nans === dfp.SNAN || x.nans === dfp.QNAN) return false;
    return compare(this, x) === 0;
  }
  unequal(x) {
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN ||
        x.nans === dfp.SNAN || x.nans === dfp.QNAN) return false;
    return compare(this, x) !== 0;
  }

  add(x) {
    // Special values and infinities are handled before aligning finite
    // significands, since +Infinity + -Infinity is invalid.
    if (this.nans === dfp.SNAN || x.nans === dfp.SNAN) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.QNAN) return new dfp(this);
    if (x.nans === dfp.QNAN) return new dfp(x);
    if (this.nans === dfp.INFINITE || x.nans === dfp.INFINITE) {
      if (this.nans === dfp.INFINITE && x.nans === dfp.INFINITE && this.sign !== x.sign) {
        dfp.ieeeFlags |= dfp.FLAG_INVALID;
        return dfp.create(1, dfp.QNAN);
      }
      return this.nans === dfp.INFINITE ? new dfp(this) : new dfp(x);
    }
    if (isZero(this.mant) && isZero(x.mant)) {
      const result = new dfp("0");
      if (this.sign < 0 && x.sign < 0) result.sign = -1;
      return result;
    }
    if (isZero(this.mant)) return new dfp(x);
    if (isZero(x.mant)) return new dfp(this);

    const scale = Math.min(this.scale, x.scale);
    const leftShift = this.scale - scale;
    const rightShift = x.scale - scale;
    if (Math.max(leftShift, rightShift) > dfp.PRECISION + 1) {
      dfp.ieeeFlags |= dfp.FLAG_INEXACT;
      return new dfp(this.scale > x.scale ? this : x);
    }
    const a = shiftDecimal(this.mant, leftShift);
    const b = shiftDecimal(x.mant, rightShift);
    let digits;
    let sign;
    if (this.sign === x.sign) {
      digits = addMagnitude(a, b);
      sign = this.sign;
    } else {
      const cmp = compareMagnitude(a, b);
      if (cmp === 0) return new dfp("0");
      if (cmp > 0) {
        digits = subtractMagnitude(a, b);
        sign = this.sign;
      } else {
        digits = subtractMagnitude(b, a);
        sign = x.sign;
      }
    }
    const rounded = roundToPrecision(magnitudeToString(digits), scale, sign);
    const result = new dfp();
    result.setDigits(rounded.digits);
    result.scale = rounded.scale;
    result.sign = sign;
    result.normalize();
    return result;
  }
  subtract(x) { return this.add(x.negate()); }

  multiply(x) {
    if (this.nans === dfp.SNAN || x.nans === dfp.SNAN) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.QNAN) return new dfp(this);
    if (x.nans === dfp.QNAN) return new dfp(x);
    if (this.nans === dfp.INFINITE || x.nans === dfp.INFINITE) {
      if ((this.nans === dfp.INFINITE && x.nans === dfp.FINITE && isZero(x.mant)) ||
          (x.nans === dfp.INFINITE && this.nans === dfp.FINITE && isZero(this.mant))) {
        dfp.ieeeFlags |= dfp.FLAG_INVALID;
        return dfp.create(1, dfp.QNAN);
      }
      return dfp.create(this.sign * x.sign, dfp.INFINITE);
    }
    if (isZero(this.mant) || isZero(x.mant)) {
      const result = new dfp("0");
      result.sign = this.sign * x.sign;
      return result;
    }
    const product = multiplyMagnitude(this.mant, x.mant);
    const rounded = roundToPrecision(magnitudeToString(product), this.scale + x.scale, this.sign * x.sign);
    const result = new dfp();
    result.setDigits(rounded.digits);
    result.scale = rounded.scale;
    result.sign = this.sign * x.sign;
    result.normalize();
    return result;
  }
  multiplyInt(value) {
    if (!Number.isInteger(value)) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN) return new dfp(this);
    if (this.nans === dfp.INFINITE) {
      if (value !== 0) return new dfp(this);
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (value < 0 || value >= RADIX) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    return this.multiply(new dfp(String(value)));
  }

  divide(x) {
    // Division uses extra guard limbs, then applies the configured rounding
    // mode just once.  A non-zero remainder raises the inexact flag.
    if (this.nans === dfp.SNAN || x.nans === dfp.SNAN) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.QNAN) return new dfp(this);
    if (x.nans === dfp.QNAN) return new dfp(x);
    if (this.nans === dfp.INFINITE && x.nans === dfp.INFINITE) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (x.nans === dfp.INFINITE) {
      const result = new dfp("0");
      result.sign = this.sign * x.sign;
      return result;
    }
    if (this.nans === dfp.INFINITE) return dfp.create(this.sign * x.sign, dfp.INFINITE);
    if (isZero(x.mant)) {
      dfp.ieeeFlags |= dfp.FLAG_DIV_ZERO;
      if (isZero(this.mant)) return dfp.create(1, dfp.QNAN);
      return dfp.create(this.sign * x.sign, dfp.INFINITE);
    }
    if (isZero(this.mant)) return new dfp("0");

    const guardGroups = Math.ceil(dfp.PRECISION / 4) + 2;
    const numerator = multiplyRadixPower(this.mant, guardGroups);
    const division = divideMagnitude(numerator, x.mant);
    const scale = this.scale - x.scale - guardGroups * 4;
    const rounded = roundToPrecision(magnitudeToString(division.quotient), scale, this.sign * x.sign);
    if (!isZero(division.remainder)) dfp.ieeeFlags |= dfp.FLAG_INEXACT;
    const result = new dfp();
    result.setDigits(rounded.digits);
    result.scale = rounded.scale;
    result.sign = this.sign * x.sign;
    result.normalize();
    return result;
  }
  divideInt(value) {
    if (!Number.isInteger(value)) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.SNAN || this.nans === dfp.QNAN) return new dfp(this);
    if (this.nans === dfp.INFINITE) return new dfp(this);
    if (value === 0) {
      dfp.ieeeFlags |= dfp.FLAG_DIV_ZERO;
      if (isZero(this.mant)) return dfp.create(1, dfp.QNAN);
      return dfp.create(this.sign, dfp.INFINITE);
    }
    if (value < 0 || value >= RADIX) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    return this.divide(new dfp(String(value)));
  }

  sqrt() {
    // Newton iteration converges quadratically.  The starting power of ten
    // keeps the first correction in the same general magnitude as the result.
    if (this.lessThan(new dfp("0"))) {
      dfp.ieeeFlags |= dfp.FLAG_INVALID;
      return dfp.create(1, dfp.QNAN);
    }
    if (this.nans === dfp.INFINITE) return new dfp(this);
    if (isZero(this.mant)) return new dfp("0");
    const decimalExponent = this.log10();
    let result = dfp.power10(Math.floor(decimalExponent / 2));
    if (decimalExponent % 2 !== 0) result = result.multiplyInt(3);
    let maxIterations = 8;
    for (let bits = 1; bits < dfp.PRECISION; bits *= 2) maxIterations++;
    let previous = new dfp("0");
    for (let i = 0; i < maxIterations; i++) {
      if (result.equal(previous)) break;
      const correction = result.negate().add(this.divide(result)).divide(dfp.two);
      previous = result;
      result = result.add(correction);
      if (isZero(correction.mant)) break;
    }
    return result;
  }

  rint() { return truncate(this, dfp.ROUND_HALF_EVEN); }
  floor() { return truncate(this, dfp.ROUND_FLOOR); }
  ceil() { return truncate(this, dfp.ROUND_CEIL); }
  remainder(divisor) {
    // IEEE remainder uses the integer nearest to this/divisor.  Preserve
    // the sign of zero for exact quotient/remainder cases.
    const result = this.subtract(this.divide(divisor).rint().multiply(divisor));
    if (isZero(result.mant)) result.sign = this.sign;
    return result;
  }
  intValue() {
    if (this.nans !== dfp.FINITE) return 0;
    const integer = this.toFixedString().split(".")[0];
    const value = Number(integer);
    if (Number.isSafeInteger(value)) return value;
    return value < 0 ? -2147483647 : 2147483647;
  }
  log10K() { return Math.floor(this.log10() / 4); }
  log10() {
    return isZero(this.mant) ? 0 : this.scale + dfp.PRECISION - 1;
  }
  power10(exponent) { return dfp.power10(exponent); }
  power10K(exponent) { return dfp.power10(4 * exponent); }

  toNumber() {
    if (this.nans === dfp.INFINITE) return this.sign * Infinity;
    if (this.nans !== dfp.FINITE) return NaN;
    if (isZero(this.mant)) return this.sign < 0 ? -0 : 0;
    return this.sign * Number(this.getDigits() + "e" + this.scale);
  }

  toFixedString() {
    if (this.nans === dfp.INFINITE) return this.sign < 0 ? "-Infinity" : "Infinity";
    if (this.nans !== dfp.FINITE) return "NaN";
    if (isZero(this.mant)) return this.sign < 0 ? "-0" : "0";
    const digits = this.getDigits();
    const decimalPoint = digits.length + this.scale;
    let result;
    if (decimalPoint <= 0) {
      result = "0." + "0".repeat(-decimalPoint) + digits;
    } else if (decimalPoint >= digits.length) {
      result = digits + "0".repeat(decimalPoint - digits.length);
    } else {
      result = digits.slice(0, decimalPoint) + "." + digits.slice(decimalPoint);
    }
    result = result.replace(/(\.\d*?)0+$/, "$1").replace(/\.$/, "");
    return (this.sign < 0 ? "-" : "") + result;
  }

  toString() {
    if (this.nans === dfp.INFINITE) return this.sign < 0 ? "-Infinity" : "Infinity";
    if (this.nans === dfp.QNAN || this.nans === dfp.SNAN) return "NaN";
    if (isZero(this.mant)) return this.sign < 0 ? "-0" : "0";
    const decimalExponent = this.log10();
    if (this.exp > dfp.DIGITS || this.exp < -1) {
      const digits = this.getDigits().replace(/0+$/, "");
      const significand = digits.length > 1 ? digits[0] + "." + digits.slice(1) : digits;
      return (this.sign < 0 ? "-" : "") + significand + "e" + decimalExponent;
    }
    return this.toFixedString();
  }

  dotrap(type, what, oper, result) { return result; }
  clearIEEEFlags() { dfp.clearIEEEFlags(); }
  getIEEEFlags() { return dfp.getIEEEFlags(); }
  clear() { dfp.clearIEEEFlags(); }
}

Object.assign(dfp, {
  PRECISION: 20,
  DIGITS: 5,
  radix: RADIX,
  minExp: -32767,
  maxExp: 32768,
  errScale: 32760,
  ROUND_DOWN: 0,
  ROUND_UP: 1,
  ROUND_HALF_UP: 2,
  ROUND_HALF_DOWN: 3,
  ROUND_HALF_EVEN: 4,
  ROUND_HALF_ODD: 5,
  ROUND_CEIL: 6,
  ROUND_FLOOR: 7,
  FINITE: 0,
  INFINITE: 1,
  SNAN: 2,
  QNAN: 3,
  FLAG_INVALID: 1,
  FLAG_DIV_ZERO: 2,
  FLAG_OVERFLOW: 4,
  FLAG_UNDERFLOW: 8,
  FLAG_INEXACT: 16,
  rMode: 4,
  ieeeFlags: 0
});
dfp.zero = new dfp("0");
dfp.one = new dfp("1");
dfp.two = new dfp("2");

// All magnitude routines operate on least-significant limbs first.  This
// mirrors the Java implementation's mant[0] convention.
function isZero(value) {
  for (let i = 0; i < value.length; i++) if (value[i] !== 0) return false;
  return true;
}

function trimMagnitude(value) {
  let length = value.length;
  while (length > 1 && value[length - 1] === 0) length--;
  return value.slice(0, length);
}

function compareMagnitude(a, b) {
  a = trimMagnitude(a);
  b = trimMagnitude(b);
  if (a.length !== b.length) return a.length < b.length ? -1 : 1;
  for (let i = a.length - 1; i >= 0; i--) {
    if (a[i] !== b[i]) return a[i] < b[i] ? -1 : 1;
  }
  return 0;
}

function addMagnitude(a, b) {
  const length = Math.max(a.length, b.length);
  const result = new Array(length + 1).fill(0);
  let carry = 0;
  for (let i = 0; i < length; i++) {
    const sum = (a[i] || 0) + (b[i] || 0) + carry;
    result[i] = sum % RADIX;
    carry = Math.floor(sum / RADIX);
  }
  result[length] = carry;
  return trimMagnitude(result);
}

function subtractMagnitude(a, b) {
  const result = new Array(a.length).fill(0);
  let borrow = 0;
  for (let i = 0; i < a.length; i++) {
    let difference = a[i] - (b[i] || 0) - borrow;
    borrow = difference < 0 ? 1 : 0;
    if (borrow) difference += RADIX;
    result[i] = difference;
  }
  return trimMagnitude(result);
}

function multiplyMagnitude(a, b) {
  const result = new Array(a.length + b.length).fill(0);
  for (let i = 0; i < a.length; i++) {
    let carry = 0;
    for (let j = 0; j < b.length; j++) {
      const product = a[i] * b[j] + result[i + j] + carry;
      result[i + j] = product % RADIX;
      carry = Math.floor(product / RADIX);
    }
    let index = i + b.length;
    while (carry > 0) {
      const sum = result[index] + carry;
      result[index] = sum % RADIX;
      carry = Math.floor(sum / RADIX);
      index++;
    }
  }
  return trimMagnitude(result);
}

function multiplySmall(value, multiplier) {
  const result = new Array(value.length + 1).fill(0);
  let carry = 0;
  for (let i = 0; i < value.length; i++) {
    const product = value[i] * multiplier + carry;
    result[i] = product % RADIX;
    carry = Math.floor(product / RADIX);
  }
  result[value.length] = carry;
  return trimMagnitude(result);
}

function shiftDecimal(value, places) {
  if (places === 0) return Array.from(value);
  return digitsToMagnitude(magnitudeToString(value) + "0".repeat(places));
}

function multiplyRadixPower(value, places) {
  return new Array(places).fill(0).concat(Array.from(value));
}

function magnitudeToString(value) {
  value = trimMagnitude(value);
  let result = String(value[value.length - 1]);
  for (let i = value.length - 2; i >= 0; i--) {
    result += String(value[i]).padStart(4, "0");
  }
  return result;
}

function digitsToMagnitude(digits) {
  const value = [];
  for (let end = digits.length; end > 0; end -= 4) {
    value.push(Number(digits.slice(Math.max(0, end - 4), end)));
  }
  return trimMagnitude(value.length ? value : [0]);
}

function divideMagnitude(numerator, denominator) {
  const quotient = new Array(numerator.length).fill(0);
  let remainder = [0];
  // Process one radix-10000 quotient digit at a time.  The binary search
  // finds the largest digit that does not exceed the current remainder.
  for (let i = numerator.length - 1; i >= 0; i--) {
    remainder = trimMagnitude([numerator[i], ...remainder]);
    let low = 0;
    let high = RADIX - 1;
    while (low <= high) {
      const middle = Math.floor((low + high) / 2);
      const cmp = compareMagnitude(multiplySmall(denominator, middle), remainder);
      if (cmp <= 0) low = middle + 1;
      else high = middle - 1;
    }
    quotient[i] = high;
    if (high > 0) {
      remainder = subtractMagnitude(remainder, multiplySmall(denominator, high));
    }
  }
  return { quotient: trimMagnitude(quotient), remainder: trimMagnitude(remainder) };
}

function incrementDigits(digits) {
  const result = digits.split("");
  for (let i = result.length - 1; i >= 0; i--) {
    if (result[i] !== "9") {
      result[i] = String(Number(result[i]) + 1);
      return result.join("");
    }
    result[i] = "0";
  }
  return "1" + result.join("");
}

function roundToPrecision(digits, scale, sign) {
  digits = digits.replace(/^0+/, "") || "0";
  if (digits === "0") return { digits: "0".repeat(dfp.PRECISION), scale: 0 };

  const decimalExponent = digits.length + scale - 1;
  const precision = Math.min(dfp.PRECISION, radixSignificantDigits(decimalExponent));
  let inexact = false;
  if (digits.length > precision) {
    const discarded = digits.slice(precision);
    const retained = digits.slice(0, precision);
    if (shouldRoundUp(retained, discarded, sign)) digits = incrementDigits(retained);
    else digits = retained;
    if (digits.length > precision) {
      digits = digits.slice(0, precision);
      scale++;
    }
    scale += discarded.length;
    inexact = /[1-9]/.test(discarded);
  }
  if (digits.length < dfp.PRECISION) {
    const padding = dfp.PRECISION - digits.length;
    digits += "0".repeat(padding);
    scale -= padding;
  }
  const exponent = Math.floor((scale + dfp.PRECISION - 1) / 4) + 1;
  if (exponent < dfp.minExp) dfp.ieeeFlags |= dfp.FLAG_UNDERFLOW;
  else if (exponent > dfp.maxExp) dfp.ieeeFlags |= dfp.FLAG_OVERFLOW;
  else if (inexact) dfp.ieeeFlags |= dfp.FLAG_INEXACT;
  return { digits, scale };
}

function radixSignificantDigits(decimalExponent) {
  const radixOffset = ((decimalExponent % 4) + 4) % 4;
  return 4 * (dfp.DIGITS - 1) + radixOffset + 1;
}

function shouldRoundUp(retained, discarded, sign) {
  if (!/[1-9]/.test(discarded)) return false;
  const first = discarded[0];
  const tailNonzero = /[1-9]/.test(discarded.slice(1));
  const tie = first === "5" && !tailNonzero;
  const greaterThanHalf = first > "5" || (first === "5" && tailNonzero);
  switch (dfp.rMode) {
    case dfp.ROUND_DOWN: return false;
    case dfp.ROUND_UP: return true;
    case dfp.ROUND_CEIL: return sign > 0;
    case dfp.ROUND_FLOOR: return sign < 0;
    case dfp.ROUND_HALF_UP: return greaterThanHalf || tie;
    case dfp.ROUND_HALF_DOWN: return greaterThanHalf;
    case dfp.ROUND_HALF_EVEN:
      return greaterThanHalf || (tie && Number(retained[retained.length - 1]) % 2 === 1);
    case dfp.ROUND_HALF_ODD:
      return greaterThanHalf || (tie && Number(retained[retained.length - 1]) % 2 === 0);
    default: return false;
  }
}

function compare(a, b) {
  if (a.nans !== dfp.FINITE || b.nans !== dfp.FINITE) {
    if (a.nans === dfp.INFINITE && b.nans === dfp.INFINITE) {
      return a.sign === b.sign ? 0 : a.sign;
    }
    if (a.nans === b.nans) return 0;
    if (a.nans === dfp.INFINITE) return a.sign;
    if (b.nans === dfp.INFINITE) return -b.sign;
    return 0;
  }
  const aZero = isZero(a.mant);
  const bZero = isZero(b.mant);
  if (aZero && bZero) return 0;
  if (a.sign !== b.sign) return a.sign < b.sign ? -1 : 1;
  if (aZero) return -b.sign;
  if (bZero) return a.sign;
  const scaleCompare = a.scale === b.scale ? 0 : (a.scale < b.scale ? -1 : 1);
  const magnitudeCompare = scaleCompare || compareMagnitude(a.mant, b.mant);
  return a.sign < 0 ? -magnitudeCompare : magnitudeCompare;
}

function truncate(value, mode) {
  if (value.nans !== dfp.FINITE || isZero(value.mant)) return new dfp(value);
  const fixed = value.toFixedString();
  const negative = fixed[0] === "-";
  const unsigned = negative ? fixed.slice(1) : fixed;
  const point = unsigned.indexOf(".");
  let integer = point < 0 ? unsigned : unsigned.slice(0, point);
  const fraction = point < 0 ? "" : unsigned.slice(point + 1);
  const hasFraction = /[1-9]/.test(fraction);
  if (!hasFraction) return new dfp((negative ? "-" : "") + integer);

  dfp.ieeeFlags |= dfp.FLAG_INEXACT;
  let increment = false;
  if (mode === dfp.ROUND_CEIL) increment = !negative;
  else if (mode === dfp.ROUND_FLOOR) increment = negative;
  else if (mode === dfp.ROUND_HALF_EVEN) {
    const first = fraction[0];
    const tailNonzero = /[1-9]/.test(fraction.slice(1));
    increment = first > "5" || (first === "5" &&
      (tailNonzero || Number(integer[integer.length - 1] || 0) % 2 === 1));
  }
  if (increment) integer = incrementDigits(integer);
  return new dfp((negative ? "-" : "") + integer);
}

if (typeof module !== "undefined" && module.exports) {
  module.exports = dfp;
  module.exports.dfp = dfp;
}
if (typeof globalThis !== "undefined") globalThis.dfp = dfp;
