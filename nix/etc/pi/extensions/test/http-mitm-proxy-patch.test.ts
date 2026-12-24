import assert from "node:assert/strict";
import test from "node:test";
import { CA } from "http-mitm-proxy/dist/lib/ca.js";

test("certificate serial numbers remain positive DER integers", () => {
	const originalRandom = Math.random;
	try {
		Math.random = () => 0.5;
		const highBitSerial = CA.prototype.randomSerialNumber();
		assert.match(highBitSerial, /^0080/);
		assert.equal(highBitSerial.length, 34);

		Math.random = () => 0.25;
		const positiveSerial = CA.prototype.randomSerialNumber();
		assert.match(positiveSerial, /^40/);
		assert.equal(positiveSerial.length, 32);
	} finally {
		Math.random = originalRandom;
	}
});
