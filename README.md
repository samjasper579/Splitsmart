# 💰 Splitsmart - Smart Contract for Royalties Split

> 🚀 Auto-split revenue between co-creators with blockchain transparency and automation

## 📋 Overview

Splitsmart is a Clarity smart contract that enables automatic revenue splitting between multiple co-creators. Perfect for artists, developers, content creators, and any collaborative project where revenue needs to be distributed fairly and transparently.

## ✨ Features

- 🎯 **Create Revenue Splits** - Set up custom splits with multiple recipients
- 💸 **Automatic Distribution** - Funds are automatically distributed based on predefined percentages  
- 🔒 **Secure Withdrawals** - Recipients can withdraw their earned balance anytime
- 📊 **Transparent Tracking** - All transactions and balances are publicly verifiable
- 👥 **Multi-Recipient Support** - Support for up to 10 recipients per split
- ⚡ **Real-time Updates** - Balances update instantly when funds are deposited

## 🛠️ Core Functions

### Public Functions

#### `create-split`
```clarity
(create-split "Project Name" (list {recipient: 'ST1..., percentage: u50} {recipient: 'ST2..., percentage: u50}))
```
Creates a new revenue split with specified recipients and percentages.

#### `deposit-to-split` 
```clarity
(deposit-to-split split-id amount)
```
Deposits STX tokens to a specific split for distribution.

#### `withdraw-balance`
```clarity
(withdraw-balance split-id)
```
Allows recipients to withdraw their accumulated balance.

#### `deactivate-split`
```clarity
(deactivate-split split-id)
```
Deactivates a split (only creator can do this).

### Read-Only Functions

#### `get-split-info`
Returns complete information about a split including name, creator, and total received.

#### `get-recipient-balance`
Check the current balance for a specific recipient in a split.

#### `get-recipient-percentage`
View the percentage allocation for a recipient in a split.

## 🚀 Getting Started

### Prerequisites
- Clarinet CLI installed
- Stacks wallet for testing

### Installation

1. Clone or download the contract files
2. Place `Splitsmart.clar` in your `contracts/` directory
3. Deploy using Clarinet:

```bash
clarinet deploy
```

### Basic Usage Example

1. **Create a Split**
```clarity
(contract-call? .Splitsmart create-split 
  "Music Royalties" 
  (list 
    {recipient: 'ST1ARTIST1, percentage: u60}
    {recipient: 'ST2ARTIST2, percentage: u40}
  )
)
```

2. **Deposit Funds**
```clarity
(contract-call? .Splitsmart deposit-to-split u1 u1000000)
```

3. **Check Balance**
```clarity
(contract-call? .Splitsmart get-recipient-balance u1 'ST1ARTIST1)
```

4. **Withdraw Earnings**
```clarity
(contract-call? .Splitsmart withdraw-balance u1)
```

## 📊 Use Cases

- 🎵 **Music Royalties** - Split streaming revenue between band members
- 🎨 **NFT Collections** - Distribute sales between artists and developers  
- 📱 **App Revenue** - Share profits between co-founders
- 📚 **Content Creation** - Split sponsorship money between collaborators
- 🎮 **Game Development** - Distribute revenue between team members

## ⚠️ Important Notes

- Percentages must total exactly 100%
- Only split creators can deactivate splits
- All transactions are irreversible
- Test thoroughly before mainnet deployment

## 🔐 Security Features

- Input validation for all parameters
- Access control for administrative functions
- Safe math operations to prevent overflow
- Comprehensive error handling

## 🤝 Contributing

Feel free to submit issues and enhancement requests!



