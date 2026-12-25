import "reflect-metadata";
import { createPrivateKey, randomBytes, webcrypto } from "node:crypto";
import { createSecureContext, type SecureContext } from "node:tls";
import * as x509 from "@peculiar/x509";

const SIGNING_ALG = { name: "ECDSA", namedCurve: "P-256", hash: "SHA-256" };
const SERVER_AUTH_OID = "1.3.6.1.5.5.7.3.1";
const CA_COMMON_NAME = "pi-sandbox-proxy-ca";
const CERT_VALIDITY_MS = 7 * 24 * 60 * 60 * 1000;
const CLOCK_SKEW_MS = 60 * 60 * 1000;

/** Positive 16-byte hex serial number (top bit cleared so DER INTEGER stays positive). */
export function randomSerialNumber(): string {
	const bytes = randomBytes(16);
	bytes[0] &= 0x7f;
	return bytes.toString("hex");
}

/** Ephemeral in-memory CA that signs per-hostname leaf certificates for TLS interception. */
export class MitmCa {
	private readonly contexts = new Map<string, Promise<SecureContext>>();

	private constructor(
		readonly caCertPem: string,
		private readonly caCert: x509.X509Certificate,
		private readonly caKeys: webcrypto.CryptoKeyPair,
		private readonly notBefore: Date,
		private readonly notAfter: Date,
	) {}

	static async create(): Promise<MitmCa> {
		const notBefore = new Date(Date.now() - CLOCK_SKEW_MS);
		const notAfter = new Date(Date.now() + CERT_VALIDITY_MS);
		const caKeys = await webcrypto.subtle.generateKey(SIGNING_ALG, true, ["sign", "verify"]);
		const caCert = await x509.X509CertificateGenerator.createSelfSigned({
			serialNumber: randomSerialNumber(),
			name: `CN=${CA_COMMON_NAME}`,
			notBefore,
			notAfter,
			keys: caKeys,
			signingAlgorithm: SIGNING_ALG,
			extensions: [
				new x509.BasicConstraintsExtension(true, undefined, true),
				new x509.KeyUsagesExtension(
					x509.KeyUsageFlags.keyCertSign | x509.KeyUsageFlags.digitalSignature,
					true,
				),
			],
		});
		return new MitmCa(`${caCert.toString("pem").trim()}\n`, caCert, caKeys, notBefore, notAfter);
	}

	/** Returns a cached TLS SecureContext for a validated ASCII DNS hostname. */
	getSecureContext(hostname: string): Promise<SecureContext> {
		let pending = this.contexts.get(hostname);
		if (!pending) {
			pending = this.signLeaf(hostname).catch((error) => {
				this.contexts.delete(hostname);
				throw error;
			});
			this.contexts.set(hostname, pending);
		}
		return pending;
	}

	private async signLeaf(hostname: string): Promise<SecureContext> {
		const keys = await webcrypto.subtle.generateKey(SIGNING_ALG, true, ["sign", "verify"]);
		const cert = await x509.X509CertificateGenerator.create({
			serialNumber: randomSerialNumber(),
			subject: `CN=${hostname}`,
			issuer: this.caCert.subject,
			notBefore: this.notBefore,
			notAfter: this.notAfter,
			publicKey: keys.publicKey,
			signingKey: this.caKeys.privateKey,
			signingAlgorithm: SIGNING_ALG,
			extensions: [
				new x509.BasicConstraintsExtension(false, undefined, true),
				new x509.KeyUsagesExtension(x509.KeyUsageFlags.digitalSignature, true),
				new x509.ExtendedKeyUsageExtension([SERVER_AUTH_OID]),
				new x509.SubjectAlternativeNameExtension([{ type: "dns", value: hostname }]),
			],
		});
		const pkcs8 = await webcrypto.subtle.exportKey("pkcs8", keys.privateKey);
		const keyPem = createPrivateKey({ key: Buffer.from(pkcs8), format: "der", type: "pkcs8" })
			.export({ type: "pkcs8", format: "pem" });
		return createSecureContext({
			key: keyPem,
			cert: `${cert.toString("pem").trim()}\n${this.caCertPem}`,
		});
	}
}
