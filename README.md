# 🚜 FarmDAO - Collective Farming Cooperative

A decentralized autonomous organization (DAO) built on Stacks blockchain that enables farmers and agricultural communities to collaborate through collective purchasing, sales coordination, and democratic governance.

## 🌾 Features

### 👥 DAO Membership
- **Join the Cooperative**: Stake STX tokens to become a member
- **Increase Voting Power**: Add more stake to increase your influence
- **Democratic Governance**: Vote on proposals that affect the community

### 🗳️ Proposal System
- **Create Proposals**: Members can propose treasury spending, policy changes, or community initiatives
- **Voting Mechanism**: Stake-weighted voting system ensures fair representation
- **Automatic Execution**: Approved proposals are executed automatically

### 🛒 Collective Purchasing
- **Bulk Orders**: Create collective purchase orders for seeds, equipment, or supplies
- **Cost Savings**: Achieve better prices through group buying power
- **Transparent Coordination**: Track participation and order progress

### 🌽 Farm Sales Marketplace
- **Direct Sales**: List your farm products directly to the community
- **Fair Pricing**: Set competitive prices for your goods
- **Community Support**: Prioritize sales within the cooperative

## 🚀 Getting Started

### Prerequisites
- Clarinet CLI installed
- Stacks wallet with STX tokens

### Installation

```bash
clarinet new farm-coop
cd farm-coop
```

Copy the contract code into `contracts/Farmdao.clar`

### Deploy Contract

```bash
clarinet deploy
```

## 📖 Usage Guide

### 1️⃣ Join the DAO
```clarity
(contract-call? .Farmdao join-dao u1000000) ;; Stake 1 STX
```

### 2️⃣ Create a Proposal
```clarity
(contract-call? .Farmdao create-proposal 
  "Buy Tractor" 
  "Purchase shared tractor for community use" 
  "treasury" 
  u5000000 
  (some 'SP1EXAMPLE...))
```

### 3️⃣ Vote on Proposals
```clarity
(contract-call? .Farmdao vote-on-proposal u1 true) ;; Vote yes on proposal #1
```

### 4️⃣ Create Collective Order
```clarity
(contract-call? .Farmdao create-collective-order 
  "Organic Seeds" 
  u100 
  u50000 
  u2000) ;; 100 units at 0.05 STX each, deadline in 2000 blocks
```

### 5️⃣ Join Collective Order
````clarity
(contract-call? .Farmdao join-collective-order u1 u10)# Farmdao

