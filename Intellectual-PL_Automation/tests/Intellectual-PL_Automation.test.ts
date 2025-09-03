import { describe, it, expect, beforeEach } from 'vitest';

// Mock Clarity contract functions for testing
class MockIPLicensingContract {
  constructor() {
    this.nextIpId = 1;
    this.nextLicenseId = 1;
    this.sequenceCounter = 0;
    this.totalRoyaltiesCollected = 0;
    this.intellectualProperties = new Map();
    this.licenses = new Map();
    this.licenseAgreements = new Map();
    this.usageLogs = new Map();
    this.royaltyBalances = new Map();
  }

  // Helper to increment sequence
  incrementSequence() {
    this.sequenceCounter += 1;
    return this.sequenceCounter;
  }

  // Register IP
  registerIp(title, description, ipType, registrationHash, royaltyRate, baseLicenseFee, sender) {
    if (royaltyRate > 10000) throw new Error('ERR_INVALID_ROYALTY_RATE');
    if (baseLicenseFee <= 0) throw new Error('ERR_INVALID_AMOUNT');
    
    // Check for duplicate hash
    for (const [, ip] of this.intellectualProperties) {
      if (ip.registrationHash === registrationHash) {
        throw new Error('ERR_IP_ALREADY_EXISTS');
      }
    }

    const ipId = this.nextIpId;
    const currentSequence = this.incrementSequence();

    this.intellectualProperties.set(ipId, {
      title,
      description,
      ipType,
      owner: sender,
      registrationHash,
      royaltyRate,
      baseLicenseFee,
      active: true,
      createdSequence: currentSequence,
      totalLicensesIssued: 0,
      totalRoyaltiesEarned: 0
    });

    this.nextIpId += 1;
    return { ok: ipId };
  }

  // Purchase license
  purchaseLicense(ipId, licenseType, durationBlocks, usageLimit, autoRenew, termsHash, licensee) {
    const ip = this.intellectualProperties.get(ipId);
    if (!ip || !ip.active) throw new Error('ERR_IP_NOT_FOUND');
    if (durationBlocks <= 0) throw new Error('ERR_INVALID_DURATION');

    // Check if license already exists
    const agreementKey = `${ipId}-${licensee}`;
    if (this.licenseAgreements.has(agreementKey)) {
      throw new Error('ERR_LICENSE_ALREADY_EXISTS');
    }

    const licenseId = this.nextLicenseId;
    const currentSequence = this.incrementSequence();

    this.licenses.set(licenseId, {
      ipId,
      licensee,
      licenseType,
      licenseFee: ip.baseLicenseFee,
      royaltyRate: ip.royaltyRate,
      durationBlocks,
      startSequence: currentSequence,
      endSequence: currentSequence + durationBlocks,
      usageLimit,
      currentUsage: 0,
      active: true,
      autoRenew
    });

    this.licenseAgreements.set(agreementKey, {
      licenseId,
      termsHash,
      signedSequence: currentSequence
    });

    // Update IP stats
    ip.totalLicensesIssued += 1;
    this.nextLicenseId += 1;

    return { ok: licenseId };
  }

  // Log usage
  logUsage(ipId, usageType, usageAmount, licensee) {
    const agreementKey = `${ipId}-${licensee}`;
    const agreement = this.licenseAgreements.get(agreementKey);
    if (!agreement) throw new Error('ERR_LICENSE_NOT_FOUND');

    const license = this.licenses.get(agreement.licenseId);
    if (!license || !license.active) throw new Error('ERR_LICENSE_EXPIRED');

    const currentSequence = this.incrementSequence();
    if (currentSequence >= license.endSequence) throw new Error('ERR_LICENSE_EXPIRED');

    // Check usage limits
    if (license.usageLimit && (license.currentUsage + usageAmount) > license.usageLimit) {
      throw new Error('ERR_INVALID_AMOUNT');
    }

    const royaltyDue = Math.floor((usageAmount * license.royaltyRate) / 10000);

    const logKey = `${ipId}-${licensee}-${currentSequence}`;
    this.usageLogs.set(logKey, {
      usageType,
      usageAmount,
      royaltyDue,
      paid: false
    });

    // Update license usage
    license.currentUsage += usageAmount;

    return { ok: { usageSequence: currentSequence, royaltyDue } };
  }

  // Pay royalty
  payRoyalty(ipId, usageSequence, licensee) {
    const logKey = `${ipId}-${licensee}-${usageSequence}`;
    const usageLog = this.usageLogs.get(logKey);
    if (!usageLog) throw new Error('ERR_LICENSE_NOT_FOUND');
    if (usageLog.paid) throw new Error('ERR_INVALID_AMOUNT');
    if (usageLog.royaltyDue <= 0) throw new Error('ERR_INVALID_AMOUNT');

    const ip = this.intellectualProperties.get(ipId);
    if (!ip) throw new Error('ERR_IP_NOT_FOUND');

    // Mark as paid
    usageLog.paid = true;

    // Update balances
    const currentBalance = this.royaltyBalances.get(ip.owner) || 0;
    this.royaltyBalances.set(ip.owner, currentBalance + usageLog.royaltyDue);

    // Update IP total royalties
    ip.totalRoyaltiesEarned += usageLog.royaltyDue;
    this.totalRoyaltiesCollected += usageLog.royaltyDue;

    return { ok: true };
  }

  // Get IP details
  getIp(ipId) {
    return this.intellectualProperties.get(ipId) || null;
  }

  // Get license details
  getLicense(licenseId) {
    return this.licenses.get(licenseId) || null;
  }

  // Get contract stats
  getContractStats() {
    return {
      totalIps: this.nextIpId - 1,
      totalLicenses: this.nextLicenseId - 1,
      totalRoyaltiesCollected: this.totalRoyaltiesCollected,
      currentSequence: this.sequenceCounter
    };
  }
}

describe('IP Licensing Contract', () => {
  let contract;
  const alice = 'alice.stx';
  const bob = 'bob.stx';

  beforeEach(() => {
    contract = new MockIPLicensingContract();
  });

  describe('IP Registration', () => {
    it('should register a new IP successfully', () => {
      const result = contract.registerIp(
        'Test Patent',
        'A revolutionary test patent',
        'patent',
        'hash123',
        500, // 5% royalty
        1000, // 1000 STX license fee
        alice
      );

      expect(result.ok).toBe(1);
      
      const ip = contract.getIp(1);
      expect(ip.title).toBe('Test Patent');
      expect(ip.owner).toBe(alice);
      expect(ip.royaltyRate).toBe(500);
      expect(ip.active).toBe(true);
    });

    it('should prevent duplicate IP registration', () => {
      contract.registerIp('Patent 1', 'Description', 'patent', 'hash123', 500, 1000, alice);
      
      expect(() => {
        contract.registerIp('Patent 2', 'Another desc', 'patent', 'hash123', 600, 2000, bob);
      }).toThrow('ERR_IP_ALREADY_EXISTS');
    });

    it('should reject invalid royalty rates', () => {
      expect(() => {
        contract.registerIp('Patent', 'Desc', 'patent', 'hash456', 15000, 1000, alice);
      }).toThrow('ERR_INVALID_ROYALTY_RATE');
    });
  });

  describe('License Purchase', () => {
    beforeEach(() => {
      contract.registerIp('Test IP', 'Description', 'patent', 'hash123', 500, 1000, alice);
    });

    it('should purchase license successfully', () => {
      const result = contract.purchaseLicense(
        1, // IP ID
        'non-exclusive',
        100, // 100 blocks duration
        1000, // usage limit
        false, // no auto-renew
        'terms-hash',
        bob
      );

      expect(result.ok).toBe(1);

      const license = contract.getLicense(1);
      expect(license.licensee).toBe(bob);
      expect(license.ipId).toBe(1);
      expect(license.active).toBe(true);
      expect(license.usageLimit).toBe(1000);
    });

    it('should prevent duplicate licenses', () => {
      contract.purchaseLicense(1, 'exclusive', 100, null, false, 'terms1', bob);
      
      expect(() => {
        contract.purchaseLicense(1, 'non-exclusive', 50, null, false, 'terms2', bob);
      }).toThrow('ERR_LICENSE_ALREADY_EXISTS');
    });
  });

  describe('Usage Logging and Royalty Payment', () => {
    beforeEach(() => {
      contract.registerIp('Test IP', 'Description', 'patent', 'hash123', 500, 1000, alice);
      contract.purchaseLicense(1, 'non-exclusive', 100, 1000, false, 'terms', bob);
    });

    it('should log usage and calculate royalties correctly', () => {
      const result = contract.logUsage(1, 'commercial-use', 200, bob);
      
      expect(result.ok.royaltyDue).toBe(10); // (200 * 500) / 10000 = 10
      
      const license = contract.getLicense(1);
      expect(license.currentUsage).toBe(200);
    });

    it('should pay royalties successfully', () => {
      const usageResult = contract.logUsage(1, 'commercial-use', 300, bob);
      const usageSequence = usageResult.ok.usageSequence;
      
      const payResult = contract.payRoyalty(1, usageSequence, bob);
      expect(payResult.ok).toBe(true);
      
      // Check that royalty was credited to IP owner
      const ownerBalance = contract.royaltyBalances.get(alice);
      expect(ownerBalance).toBe(15); // (300 * 500) / 10000 = 15
      
      // Check IP stats updated
      const ip = contract.getIp(1);
      expect(ip.totalRoyaltiesEarned).toBe(15);
    });

    it('should enforce usage limits', () => {
      expect(() => {
        contract.logUsage(1, 'commercial-use', 1500, bob); // Exceeds limit of 1000
      }).toThrow('ERR_INVALID_AMOUNT');
    });
  });

  describe('Contract Statistics', () => {
    it('should track contract statistics correctly', () => {
      contract.registerIp('IP 1', 'Desc 1', 'patent', 'hash1', 500, 1000, alice);
      contract.registerIp('IP 2', 'Desc 2', 'trademark', 'hash2', 300, 500, alice);
      contract.purchaseLicense(1, 'exclusive', 100, null, false, 'terms1', bob);
      
      const stats = contract.getContractStats();
      expect(stats.totalIps).toBe(2);
      expect(stats.totalLicenses).toBe(1);
      expect(stats.totalRoyaltiesCollected).toBe(0);
      expect(stats.currentSequence).toBeGreaterThan(0);
    });
  });
});