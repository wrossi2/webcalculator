"use strict";

/*
 * Mathematical routines and constants for decimal floating-point values.
 *
 * Critical operations split constants and variables into two pieces.  The
 * sum of the pieces has more useful precision than a normal dfp value and
 * reduces cancellation in exponentiation and the transcendental series.
 */
(() => {
  const dfp = typeof module !== "undefined" && module.exports ? require("./dfp") : globalThis.dfp;
  const c = typeof module !== "undefined" && module.exports ? require("./dfpconstants") : globalThis.dfpconstants;
  const dfpmath = {
    SQR2: new dfp(c.STR_SQR2),
    SQR2_2: new dfp(c.STR_SQR2_2),
    SQR3: new dfp(c.STR_SQR3),
    SQR3_3: new dfp(c.STR_SQR3_3),
    PI: new dfp(c.STR_PI),
    E: new dfp(c.STR_E),
    LN2: new dfp(c.STR_LN2),
    LN5: new dfp(c.STR_LN5),
    LN10: new dfp(c.STR_LN10)
  };

  function split(value) {
    // Break a decimal string or dfp at a radix-aligned midpoint.  The two
    // pieces are intended to be added together and improve critical accuracy.
    if (typeof value === "string") {
      let leading = true;
      let significantDigits = 0;
      let splitAt = 0;
      const target = Math.floor(dfp.DIGITS / 2) * 4;
      for (let i = 0; i < value.length; i++) {
        const char = value[i];
        if (char >= "1" && char <= "9") leading = false;
        if (char === ".") {
          significantDigits += (400 - significantDigits) % 4;
          leading = false;
        }
        if (significantDigits === target) {
          splitAt = i;
          break;
        }
        if (char >= "0" && char <= "9" && !leading) significantDigits++;
      }
      const high = new dfp(value.slice(0, splitAt));
      const low = value.split("").map((char, index) =>
        char >= "0" && char <= "9" && index < splitAt ? "0" : char).join("");
      return [high, new dfp(low)];
    }

    const digits = value.getDigits();
    if (value.equal(dfp.zero)) return [new dfp(value), new dfp("0")];
    const exponent = value.log10K();
    const shift = value.power10K(Math.floor(dfp.DIGITS / 2) - exponent - 1);
    const high = value.multiply(shift).rint().divide(shift);
    return [high, value.subtract(high)];
  }

  function splitMultiply(a, b) {
    // Binomial product: ab = a0*b0 + a0*b1 + a1*b0 + a1*b1.
    // Store the large term first and all remaining terms in the low piece.
    const high = a[0].multiply(b[0]);
    if (high.classify() === dfp.INFINITE || high.equal(dfp.zero)) return [high, dfp.zero];
    const low = a[0].multiply(b[1]).add(a[1].multiply(b[0])).add(a[1].multiply(b[1]));
    return [high, low];
  }

  function splitDivide(a, b) {
    // (a+b)/(c+d) = a/c + (bc-ad)/(c*c+c*d).
    const high = a[0].divide(b[0]);
    const numerator = a[1].multiply(b[0]).subtract(a[0].multiply(b[1]));
    const denominator = b[0].multiply(b[0]).add(b[0].multiply(b[1]));
    return [high, numerator.divide(denominator)];
  }

  function splitPower(base, exponent) {
    // Integer exponentiation by successive squaring of split values.
    if (exponent === 0) return new dfp("1");
    const invert = exponent < 0;
    let remaining = Math.abs(exponent);
    let factor = [new dfp(base[0]), new dfp(base[1])];
    let result = [new dfp("1"), new dfp("0")];
    while (remaining > 0) {
      if (remaining % 2 === 1) result = splitMultiply(result, factor);
      remaining = Math.floor(remaining / 2);
      if (remaining > 0) factor = splitMultiply(factor, factor);
    }
    let value = result[0].add(result[1]);
    if (invert) value = dfp.one.divide(value);
    return value;
  }

  function expInternal(value) {
    // Classic Taylor series for exp(value), where value has small magnitude.
    let sum = new dfp("1");
    let term = new dfp("1");
    for (let i = 1; i < dfp.PRECISION * 4 + 20; i++) {
      term = term.multiply(value).divide(new dfp(String(i)));
      const next = sum.add(term);
      if (next.equal(sum)) break;
      sum = next;
    }
    return sum;
  }

  function lnInternal(parts) {
    // Rapidly convergent logarithm series.  The transform
    // x = (t-1/4)/(t+1/4) puts arguments in a favorable range.
    const t = parts[0].divideInt(4).add(parts[1].divideInt(4));
    const x = t.add(new dfp("-0.25")).divide(t.add(new dfp("0.25")));
    let sum = new dfp(x);
    let numerator = new dfp(x);
    for (let denominator = 3; denominator < dfp.PRECISION * 8 + 40; denominator += 2) {
      numerator = numerator.multiply(x).multiply(x);
      const next = sum.add(numerator.divideInt(denominator));
      if (next.equal(sum)) break;
      sum = next;
    }
    return split(sum.multiply(dfp.two));
  }

  function sinInternal(parts) {
    // Sine Taylor series: sin(x) = x - x^3/3! + x^5/5! - ...
    let value = parts[0].add(parts[1]);
    let sum = new dfp(value);
    const square = value.multiply(value);
    let term = new dfp(value);
    let factorialReciprocal = new dfp("1");
    for (let i = 3; i < dfp.PRECISION * 4 + 40; i += 2) {
      term = term.multiply(square).negate();
      factorialReciprocal = factorialReciprocal.divideInt((i - 1) * i);
      const next = sum.add(term.multiply(factorialReciprocal));
      if (next.equal(sum)) break;
      sum = next;
    }
    return sum;
  }

  function cosInternal(parts) {
    // Cosine Taylor series: cos(x) = 1 - x^2/2! + x^4/4! - ...
    const value = parts[0].add(parts[1]);
    const square = value.multiply(value);
    let term = new dfp("1");
    let sum = new dfp("1");
    let factorialReciprocal = new dfp("1");
    for (let i = 2; i < dfp.PRECISION * 4 + 40; i += 2) {
      term = term.multiply(square).negate();
      factorialReciprocal = factorialReciprocal.divideInt((i - 1) * i);
      const next = sum.add(term.multiply(factorialReciprocal));
      if (next.equal(sum)) break;
      sum = next;
    }
    return sum;
  }

  function atanInternal(value) {
    // Arctangent series for arguments in the reduced interval.
    const square = value.multiply(value).negate();
    let term = new dfp(value);
    let sum = new dfp(value);
    for (let denominator = 3; denominator < dfp.PRECISION * 8 + 40; denominator += 2) {
      term = term.multiply(square);
      const next = sum.add(term.divideInt(denominator));
      if (next.equal(sum)) break;
      sum = next;
    }
    return sum;
  }

  dfpmath.SQR2_SPLIT = split(c.STR_SQR2);
  dfpmath.PI_SPLIT = split(c.STR_PI);
  dfpmath.E_SPLIT = split(c.STR_E);
  dfpmath.LN2_SPLIT = split(c.STR_LN2);
  dfpmath.LN5_SPLIT = split(c.STR_LN5);
  dfpmath.split = split;
  dfpmath.splitMult = splitMultiply;
  dfpmath.splitDiv = splitDivide;
  dfpmath.splitPow = splitPower;

  dfpmath.pow = function (base, exponent) {
    // Handle integer exponents directly by successive squaring.  The dfp
    // exponent path also follows the C/IEEE special cases below.
    if (!(exponent instanceof dfp)) {
      let n = exponent < 0 ? Math.ceil(exponent) : Math.floor(exponent);
      if (n === 0) return new dfp("1");
      const invert = n < 0;
      if (invert) n = -n;
      let result = new dfp("1");
      let factor = new dfp(base);
      while (n > 0) {
        if (n % 2 === 1) result = result.multiply(factor);
        n = Math.floor(n / 2);
        if (n > 0) factor = factor.multiply(factor);
      }
      return invert ? dfp.one.divide(result) : result;
    }

    if (exponent.equal(dfp.zero)) return new dfp("1");
    if (exponent.equal(dfp.one)) {
      if (!base.equal(base)) {
        dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
        return new dfp(base);
      }
      return new dfp(base);
    }
    if (!base.equal(base) || !exponent.equal(exponent)) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }

    if (base.equal(dfp.zero)) {
      const positiveZero = dfp.copysign(dfp.one, base).greaterThan(dfp.zero);
      if (positiveZero) {
        return exponent.greaterThan(dfp.zero) ? new dfp("0") : dfp.create(1, dfp.INFINITE);
      }
      const oddInteger = exponent.classify() === dfp.FINITE &&
        exponent.rint().equal(exponent) &&
        !exponent.remainder(dfp.two).equal(dfp.zero);
      if (oddInteger) {
        return exponent.greaterThan(dfp.zero)
          ? dfp.zero.negate()
          : dfp.create(-1, dfp.INFINITE);
      }
      return exponent.greaterThan(dfp.zero) ? new dfp("0") : dfp.create(1, dfp.INFINITE);
    }

    let negativeBase = false;
    if (base.lessThan(dfp.zero)) {
      negativeBase = true;
      base = base.negate();
    }

    if (base.greaterThan(dfp.one) && exponent.classify() === dfp.INFINITE) {
      return exponent.greaterThan(dfp.zero) ? new dfp(exponent) : new dfp("0");
    }
    if (base.lessThan(dfp.one) && exponent.classify() === dfp.INFINITE) {
      return exponent.greaterThan(dfp.zero)
        ? new dfp("0")
        : dfp.copysign(exponent, dfp.one);
    }
    if (base.equal(dfp.one) && exponent.classify() === dfp.INFINITE) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }

    if (base.classify() === dfp.INFINITE) {
      if (negativeBase) {
        const oddInteger = exponent.classify() === dfp.FINITE &&
          exponent.rint().equal(exponent) &&
          !exponent.remainder(dfp.two).equal(dfp.zero);
        if (oddInteger) {
          return exponent.greaterThan(dfp.zero)
            ? dfp.create(-1, dfp.INFINITE)
            : dfp.zero.negate();
        }
        return exponent.greaterThan(dfp.zero)
          ? dfp.create(1, dfp.INFINITE)
          : new dfp("0");
      }
      return exponent.greaterThan(dfp.zero) ? new dfp(base) : new dfp("0");
    }

    if (negativeBase && !exponent.rint().equal(exponent)) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }

    let result;
    if (exponent.greaterThan(new dfp("-1e8")) && exponent.lessThan(new dfp("1e8"))) {
      const integerPart = exponent.rint();
      const integerExponent = integerPart.intValue();
      const fractionalPart = exponent.subtract(integerPart);
      if (fractionalPart.unequal(dfp.zero)) {
        const a = fractionalPart.multiply(dfpmath.ln(base));
        const b = a.divide(dfpmath.LN2).rint();
        const c = a.subtract(b.multiply(dfpmath.LN2));
        result = splitPower(split(base), integerExponent)
          .multiply(dfpmath.pow(dfp.two, b.intValue()))
          .multiply(dfpmath.exp(c));
      } else {
        result = splitPower(split(base), integerExponent);
      }
    } else {
      result = dfpmath.exp(dfpmath.ln(base).multiply(exponent));
    }
    if (negativeBase && exponent.rint().equal(exponent) &&
        exponent.remainder(dfp.two).unequal(dfp.zero)) result = result.negate();
    return result;
  };

  dfpmath.exp = function (value) {
    // Separate an integer power of e from a small fractional remainder.
    if (value.nans === dfp.INFINITE) return value.sign < 0 ? new dfp("0") : new dfp(value);
    if (value.nans !== dfp.FINITE) return new dfp(value);
    const integer = value.rint();
    if (integer.greaterThan(new dfp("2147483646"))) return dfp.create(1, dfp.INFINITE);
    if (integer.lessThan(new dfp("-2147483646"))) return new dfp("0");
    const fractional = value.subtract(integer);
    return splitPower(dfpmath.E_SPLIT, integer.intValue()).multiply(expInternal(fractional));
  };

  dfpmath.ln = function (value) {
    // Scale the value to a small radix-aligned range before applying the
    // logarithm series.  Reassemble the answer using ln(2), ln(5), and ln(10).
    if (value.nans === dfp.INFINITE && value.sign > 0) return new dfp(value);
    if (value.nans !== dfp.FINITE || value.lessThan(dfp.zero) || value.equal(dfp.zero)) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }
    const radixExponent = value.log10K();
    let x = value.divide(dfpmath.pow(new dfp("10000"), radixExponent));
    let integerPart = x.floor().intValue();
    let powersOfTwo = 0;
    while (integerPart > 2) {
      integerPart = Math.floor(integerPart / 2);
      powersOfTwo++;
    }

    let splitX = split(x);
    const divisor = dfpmath.pow(dfp.two, powersOfTwo);
    splitX = [splitX[0].divide(divisor), splitX[1].divide(divisor)];
    const upperBound = new dfp("1.33333");
    while (splitX[0].add(splitX[1]).greaterThan(upperBound)) {
      splitX = [splitX[0].divideInt(2), splitX[1].divideInt(2)];
      powersOfTwo++;
    }

    let result = lnInternal(splitX);
    const ln2Scale = new dfp(String(powersOfTwo + 4 * radixExponent));
    let terms = splitMultiply(dfpmath.LN2_SPLIT, [ln2Scale, dfp.zero]);
    result = [result[0].add(terms[0]), result[1].add(terms[1])];
    const ln5Scale = new dfp(String(4 * radixExponent));
    terms = splitMultiply(dfpmath.LN5_SPLIT, [ln5Scale, dfp.zero]);
    result = [result[0].add(terms[0]), result[1].add(terms[1])];
    return result[0].add(result[1]);
  };

  dfpmath.sin = function (value) {
    if (value.nans !== dfp.FINITE) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID | dfp.FLAG_INEXACT);
      return dfp.create(1, dfp.QNAN);
    }
    dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INEXACT);
    if (value.equal(dfp.zero)) return new dfp(value);
    // Reduce modulo 2*pi and then by quadrants so series inputs stay below pi/4.
    let x = value.remainder(dfpmath.PI.multiply(dfp.two));
    let negative = x.lessThan(dfp.zero);
    if (negative) x = x.negate();
    if (x.greaterThan(dfpmath.PI.divide(dfp.two))) x = dfpmath.PI.subtract(x);
    let result;
    if (x.lessThan(dfpmath.PI.divide(new dfp("4")))) {
      result = sinInternal(split(x));
    } else {
      result = cosInternal([
        dfpmath.PI_SPLIT[0].divideInt(2).subtract(x),
        dfpmath.PI_SPLIT[1].divideInt(2)
      ]);
    }
    return negative ? result.negate() : result;
  };

  dfpmath.cos = function (value) {
    if (value.nans !== dfp.FINITE) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID | dfp.FLAG_INEXACT);
      return dfp.create(1, dfp.QNAN);
    }
    dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INEXACT);
    // Reduce modulo 2*pi and reflect across pi/2 for the small-angle series.
    let x = value.remainder(dfpmath.PI.multiply(dfp.two));
    if (x.lessThan(dfp.zero)) x = x.negate();
    let negative = false;
    if (x.greaterThan(dfpmath.PI.divide(dfp.two))) {
      x = dfpmath.PI.subtract(x);
      negative = true;
    }
    const result = x.lessThan(dfpmath.PI.divide(new dfp("4")))
      ? cosInternal([x, dfp.zero])
      : sinInternal([
        dfpmath.PI_SPLIT[0].divideInt(2).subtract(x),
        dfpmath.PI_SPLIT[1].divideInt(2)
      ]);
    return negative ? result.negate() : result;
  };

  dfpmath.tan = function (value) { return dfpmath.sin(value).divide(dfpmath.cos(value)); };

  dfpmath.atan = function (value) {
    if (value.nans === dfp.INFINITE) return dfpmath.PI.divide(dfp.two).multiply(new dfp(String(value.sign)));
    if (value.nans !== dfp.FINITE) return new dfp(value);
    let x = new dfp(value);
    let negative = false;
    let reciprocal = false;
    let offset = false;
    // Reduce arguments by reciprocal and tan(pi/8) transformations so the
    // alternating series is accurate and converges quickly.
    const tanPiOver8 = dfpmath.SQR2_SPLIT[0].subtract(dfp.one).add(dfpmath.SQR2_SPLIT[1]);
    if (x.lessThan(dfp.zero)) {
      negative = true;
      x = x.negate();
    }
    if (x.greaterThan(dfp.one)) {
      reciprocal = true;
      x = dfp.one.divide(x);
    }
    if (x.greaterThan(tanPiOver8)) {
      offset = true;
      const splitTan = [
        dfpmath.SQR2_SPLIT[0].subtract(dfp.one),
        dfpmath.SQR2_SPLIT[1]
      ];
      let splitX = split(x);
      const denominator = splitMultiply(splitX, splitTan);
      denominator[0] = denominator[0].add(dfp.one);
      splitX[0] = splitX[0].subtract(splitTan[0]);
      splitX[1] = splitX[1].subtract(splitTan[1]);
      splitX = splitDivide(splitX, denominator);
      x = splitX[0].add(splitX[1]);
    }
    let result = atanInternal(x);
    if (offset) result = result.add(dfpmath.PI_SPLIT[0].divideInt(8))
      .add(dfpmath.PI_SPLIT[1].divideInt(8));
    if (reciprocal) result = dfpmath.PI_SPLIT[0].divide(dfp.two).subtract(result)
      .add(dfpmath.PI_SPLIT[1].divide(dfp.two));
    return negative ? result.negate() : result;
  };

  dfpmath.asin = function (value) {
    if (value.greaterThan(dfp.one) || value.lessThan(dfp.one.negate())) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }
    return dfpmath.atan(value.divide(dfp.one.subtract(value.multiply(value)).sqrt()));
  };

  dfpmath.acos = function (value) {
    if (value.greaterThan(dfp.one) || value.lessThan(dfp.one.negate())) {
      dfp.setIEEEFlags(dfp.getIEEEFlags() | dfp.FLAG_INVALID);
      return dfp.create(1, dfp.QNAN);
    }
    return dfpmath.PI.divide(dfp.two).subtract(dfpmath.asin(value));
  };

  if (typeof module !== "undefined" && module.exports) {
    module.exports = dfpmath;
    module.exports.dfpmath = dfpmath;
  }
  if (typeof globalThis !== "undefined") globalThis.dfpmath = dfpmath;
})();
