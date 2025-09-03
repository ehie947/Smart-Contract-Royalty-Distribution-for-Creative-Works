import { describe, it, expect, beforeEach } from 'vitest';

// Mock Clarity contract functions and data structures
class MockClarityContract {
  constructor() {
    this.works = new Map();
    this.sales = new Map();
    this.userWorks = new Map();
    this.royaltyEarnings = new Map();
    this.platformEarnings = { id: 0, totalFees: 0, totalWithdrawn: 0, pendingBalance: 0 };
    this.nextWorkId = 1;
    this.nextSaleId = 1;
    this.platformFeePercentage = 250; // 2.5%
    this.minWorkPrice = 100000; // 0.1 STX
    this.contractOwner = 'contract-owner';
  }

  registerCreativeWork(creator, title, description, contentHash, workType, price, totalSupply, royaltyPercentage, timestamp) {
    if (price <= this.minWorkPrice) throw new Error('Invalid price');
    if (totalSupply <= 0) throw new Error('Invalid parameters');
    if (royaltyPercentage > 5000) throw new Error('Invalid percentage');

    const workId = this.nextWorkId++;
    
    this.works.set(workId, {
      creator,
      title,
      description,
      contentHash,
      workType,
      price,
      totalSupply,
      soldCount: 0,
      creationTimestamp: timestamp,
      isActive: true,
      royaltyPercentage
    });

    // Initialize creator earnings
    if (!this.royaltyEarnings.has(creator)) {
      this.royaltyEarnings.set(creator, {
        totalEarned: 0,
        totalWithdrawn: 0,
        pendingBalance: 0
      });
    }

    return workId;
  }

  purchaseWork(buyer, workId, timestamp) {
    const work = this.works.get(workId);
    if (!work) throw new Error('Work not found');
    if (!work.isActive) throw new Error('Work not active');
    if (work.soldCount >= work.totalSupply) throw new Error('Sold out');
    if (buyer === work.creator) throw new Error('Cannot buy own work');

    const userWorkKey = `${buyer}-${workId}`;
    if (this.userWorks.has(userWorkKey)) throw new Error('Already owns work');

    const saleId = this.nextSaleId++;
    const platformFee = Math.floor((work.price * this.platformFeePercentage) / 10000);
    const netAmount = work.price - platformFee;

    // Record sale
    this.sales.set(saleId, {
      workId,
      buyer,
      seller: work.creator,
      salePrice: work.price,
      saleTimestamp: timestamp,
      royaltiesDistributed: false,
      platformFeePaid: platformFee,
      totalRoyaltiesPaid: 0
    });

    // Record ownership
    this.userWorks.set(userWorkKey, {
      purchaseTimestamp: timestamp,
      purchasePrice: work.price,
      resaleAllowed: true
    });

    // Update work
    work.soldCount += 1;

    // Update platform earnings
    this.platformEarnings.totalFees += platformFee;
    this.platformEarnings.pendingBalance += platformFee;

    return saleId;
  }

  resellWork(seller, buyer, workId, salePrice, timestamp) {
    const work = this.works.get(workId);
    if (!work) throw new Error('Work not found');

    const sellerWorkKey = `${seller}-${workId}`;
    const ownership = this.userWorks.get(sellerWorkKey);
    if (!ownership) throw new Error('Seller does not own work');
    if (!ownership.resaleAllowed) throw new Error('Resale not allowed');

    if (salePrice <= this.minWorkPrice) throw new Error('Invalid price');
    if (seller === buyer) throw new Error('Cannot sell to self');

    const buyerWorkKey = `${buyer}-${workId}`;
    if (this.userWorks.has(buyerWorkKey)) throw new Error('Buyer already owns work');

    const saleId = this.nextSaleId++;
    const platformFee = Math.floor((salePrice * this.platformFeePercentage) / 10000);
    const totalRoyalties = Math.floor((salePrice * work.royaltyPercentage) / 10000);
    const sellerProceeds = salePrice - platformFee - totalRoyalties;

    // Record sale
    this.sales.set(saleId, {
      workId,
      buyer,
      seller,
      salePrice,
      saleTimestamp: timestamp,
      royaltiesDistributed: true,
      platformFeePaid: platformFee,
      totalRoyaltiesPaid: totalRoyalties
    });

    // Transfer ownership
    this.userWorks.delete(sellerWorkKey);
    this.userWorks.set(buyerWorkKey, {
      purchaseTimestamp: timestamp,
      purchasePrice: salePrice,
      resaleAllowed: true
    });

    // Distribute royalties to creator
    const creatorEarnings = this.royaltyEarnings.get(work.creator) || 
      { totalEarned: 0, totalWithdrawn: 0, pendingBalance: 0 };
    
    creatorEarnings.totalEarned += totalRoyalties;
    creatorEarnings.pendingBalance += totalRoyalties;
    this.royaltyEarnings.set(work.creator, creatorEarnings);

    // Update platform earnings
    this.platformEarnings.totalFees += platformFee;
    this.platformEarnings.pendingBalance += platformFee;

    return saleId;
  }

  withdrawRoyaltyEarnings(recipient) {
    const earnings = this.royaltyEarnings.get(recipient);
    if (!earnings) throw new Error('No earnings found');
    if (earnings.pendingBalance <= 0) throw new Error('No pending balance');

    const withdrawAmount = earnings.pendingBalance;
    earnings.totalWithdrawn += withdrawAmount;
    earnings.pendingBalance = 0;

    return withdrawAmount;
  }

  getWork(workId) {
    return this.works.get(workId);
  }

  getSale(saleId) {
    return this.sales.get(saleId);
  }

  getRoyaltyEarnings(recipient) {
    return this.royaltyEarnings.get(recipient);
  }

  getPlatformEarnings() {
    return this.platformEarnings;
  }
}

describe('Smart Contract Royalty Distribution', () => {
  let contract;
  const creator = 'creator-address';
  const buyer = 'buyer-address';
  const buyer2 = 'buyer2-address';
  const timestamp = 1640995200; // Mock timestamp

  beforeEach(() => {
    contract = new MockClarityContract();
  });

  describe('Work Registration', () => {
    it('should register a new creative work successfully', () => {
      const workId = contract.registerCreativeWork(
        creator,
        'Test Song',
        'A great test song',
        'hash123',
        'music',
        500000, // 0.5 STX
        100,
        1000, // 10% royalty
        timestamp
      );

      expect(workId).toBe(1);
      
      const work = contract.getWork(workId);
      expect(work.title).toBe('Test Song');
      expect(work.creator).toBe(creator);
      expect(work.price).toBe(500000);
      expect(work.isActive).toBe(true);
      expect(work.soldCount).toBe(0);
    });

    it('should reject work with price below minimum', () => {
      expect(() => {
        contract.registerCreativeWork(
          creator,
          'Cheap Song',
          'Too cheap',
          'hash123',
          'music',
          50000, // Below minimum
          100,
          1000,
          timestamp
        );
      }).toThrow('Invalid price');
    });

    it('should reject work with excessive royalty percentage', () => {
      expect(() => {
        contract.registerCreativeWork(
          creator,
          'Greedy Song',
          'Too much royalty',
          'hash123',
          'music',
          500000,
          100,
          6000, // 60% - too high
          timestamp
        );
      }).toThrow('Invalid percentage');
    });
  });

  describe('Work Purchase', () => {
    let workId;

    beforeEach(() => {
      workId = contract.registerCreativeWork(
        creator,
        'Test Song',
        'A great test song',
        'hash123',
        'music',
        500000,
        100,
        1000,
        timestamp
      );
    });

    it('should allow user to purchase work', () => {
      const saleId = contract.purchaseWork(buyer, workId, timestamp + 1);

      expect(saleId).toBe(1);

      const sale = contract.getSale(saleId);
      expect(sale.buyer).toBe(buyer);
      expect(sale.workId).toBe(workId);
      expect(sale.salePrice).toBe(500000);

      const work = contract.getWork(workId);
      expect(work.soldCount).toBe(1);

      // Check platform earnings
      const platformEarnings = contract.getPlatformEarnings();
      expect(platformEarnings.totalFees).toBe(12500); // 2.5% of 500000
      expect(platformEarnings.pendingBalance).toBe(12500);
    });

    it('should prevent creator from buying their own work', () => {
      expect(() => {
        contract.purchaseWork(creator, workId, timestamp + 1);
      }).toThrow('Cannot buy own work');
    });

    it('should prevent duplicate purchases by same user', () => {
      contract.purchaseWork(buyer, workId, timestamp + 1);
      
      expect(() => {
        contract.purchaseWork(buyer, workId, timestamp + 2);
      }).toThrow('Already owns work');
    });
  });

  describe('Work Resale', () => {
    let workId;

    beforeEach(() => {
      workId = contract.registerCreativeWork(
        creator,
        'Test Song',
        'A great test song',
        'hash123',
        'music',
        500000,
        100,
        1000, // 10% royalty
        timestamp
      );
      contract.purchaseWork(buyer, workId, timestamp + 1);
    });

    it('should allow resale with royalty distribution', () => {
      const saleId = contract.resellWork(
        buyer,
        buyer2,
        workId,
        600000, // Higher resale price
        timestamp + 2
      );

      expect(saleId).toBe(2);

      const sale = contract.getSale(saleId);
      expect(sale.seller).toBe(buyer);
      expect(sale.buyer).toBe(buyer2);
      expect(sale.salePrice).toBe(600000);
      expect(sale.royaltiesDistributed).toBe(true);

      // Check creator royalties
      const creatorEarnings = contract.getRoyaltyEarnings(creator);
      expect(creatorEarnings.totalEarned).toBe(60000); // 10% of 600000
      expect(creatorEarnings.pendingBalance).toBe(60000);

      // Check platform earnings (from both sales)
      const platformEarnings = contract.getPlatformEarnings();
      expect(platformEarnings.totalFees).toBe(27500); // 12500 + 15000
    });

    it('should prevent user from reselling work they dont own', () => {
      expect(() => {
        contract.resellWork(buyer2, buyer, workId, 600000, timestamp + 2);
      }).toThrow('Seller does not own work');
    });
  });

  describe('Royalty Withdrawal', () => {
    let workId;

    beforeEach(() => {
      workId = contract.registerCreativeWork(
        creator,
        'Test Song',
        'A great test song',
        'hash123',
        'music',
        500000,
        100,
        1000,
        timestamp
      );
      contract.purchaseWork(buyer, workId, timestamp + 1);
      contract.resellWork(buyer, buyer2, workId, 600000, timestamp + 2);
    });

    it('should allow creator to withdraw royalty earnings', () => {
      const withdrawnAmount = contract.withdrawRoyaltyEarnings(creator);

      expect(withdrawnAmount).toBe(60000);

      const creatorEarnings = contract.getRoyaltyEarnings(creator);
      expect(creatorEarnings.totalWithdrawn).toBe(60000);
      expect(creatorEarnings.pendingBalance).toBe(0);
    });

    it('should prevent withdrawal when no earnings available', () => {
      contract.withdrawRoyaltyEarnings(creator); // First withdrawal
      
      expect(() => {
        contract.withdrawRoyaltyEarnings(creator); // Second attempt
      }).toThrow('No pending balance');
    });
  });

  describe('Edge Cases', () => {
    it('should handle multiple works from same creator', () => {
      const workId1 = contract.registerCreativeWork(
        creator, 'Song 1', 'First song', 'hash1', 'music', 500000, 100, 1000, timestamp
      );
      const workId2 = contract.registerCreativeWork(
        creator, 'Song 2', 'Second song', 'hash2', 'music', 600000, 50, 1500, timestamp + 1
      );

      expect(workId1).toBe(1);
      expect(workId2).toBe(2);

      const work1 = contract.getWork(workId1);
      const work2 = contract.getWork(workId2);

      expect(work1.title).toBe('Song 1');
      expect(work2.title).toBe('Song 2');
      expect(work2.royaltyPercentage).toBe(1500);
    });

    it('should calculate platform fees correctly for different prices', () => {
      const workId = contract.registerCreativeWork(
        creator, 'Expensive Song', 'Costs a lot', 'hash123', 'music', 
        2000000, // 2 STX
        10, 1000, timestamp
      );

      contract.purchaseWork(buyer, workId, timestamp + 1);

      const platformEarnings = contract.getPlatformEarnings();
      expect(platformEarnings.totalFees).toBe(50000); // 2.5% of 2,000,000
    });
  });
});