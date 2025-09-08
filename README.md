# 🌍 Metaplots - Decentralized Metaverse Land Registry

> 🏗️ **Own, Trade, and Build in the Virtual World**

Metaplots is a decentralized land ownership system for virtual worlds built on the Stacks blockchain. Register plots, trade them with other users, and establish your presence in the metaverse! 🚀

## ✨ Features

- 🏠 **Plot Registration**: Claim your virtual land with unique coordinates
- 💰 **Marketplace**: List plots for sale and discover available land
- 🔄 **Transfers**: Send plots to other users seamlessly  
- 📊 **Analytics**: Track ownership statistics and world data
- 🎯 **Batch Operations**: Register multiple plots in one transaction
- 🔒 **Secure Ownership**: Blockchain-verified land ownership

## 🎮 How It Works

### Register Your First Plot
```bash
clarinet console
```

```clarity
(contract-call? .Metaplots register-plot 100 200 "https://metadata.example.com/plot1.json")
```

### List Plot for Sale
```clarity
(contract-call? .Metaplots list-plot-for-sale 100 200 u5000000)
```

### Buy a Plot
```clarity
(contract-call? .Metaplots buy-plot 100 200)
```

### Transfer to Friend
```clarity
(contract-call? .Metaplots transfer-plot 100 200 'ST1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE)
```

## 🔍 Query Functions

### Check Plot Details
```clarity
(contract-call? .Metaplots get-plot 100 200)
```

### View Your Holdings
```clarity
(contract-call? .Metaplots get-user-plot-count tx-sender)
```

### Browse Marketplace
```clarity
(contract-call? .Metaplots is-plot-for-sale 100 200)
(contract-call? .Metaplots get-plot-price 100 200)
```

## 🏗️ Development Setup

### Prerequisites
- Clarinet installed
- Stacks wallet for testing

### Quick Start
```bash
git clone <your-repo>
cd metaplots
clarinet check
clarinet test
clarinet console
```

## 📋 Contract Functions

| Function | Type | Description |
|----------|------|-------------|
| `register-plot` | Public | 🏠 Claim a new plot |
| `transfer-plot` | Public | 🔄 Send plot to another user |
| `list-plot-for-sale` | Public | 💰 Put plot on marketplace |
| `buy-plot` | Public | 🛒 Purchase available plot |
| `batch-register-plots` | Public | 📦 Register multiple plots |
| `get-plot` | Read-only | 🔍 Get plot information |
| `get-total-plots` | Read-only | 📊 View world statistics |

## 💎 Economics

- **Registration Fee**: 1 STX per plot (configurable by contract owner)
- **Coordinate Range**: -1,000,000 to 1,000,000 (both X and Y)
- **No Trading Fees**: Direct peer-to-peer transactions
- **Metadata Support**: Link to external plot descriptions/images

## 🛡️ Security Features

- ✅ Ownership verification for all operations
- ✅ Coordinate validation to prevent invalid plots  
- ✅ Double-registration protection
- ✅ Self-transfer prevention
- ✅ Price validation for marketplace listings

## 🌟 Use Cases

- 🎮 **Gaming Worlds**: Virtual real estate in games
- 🏢 **Virtual Commerce**: Digital storefronts and venues
- 🎨 **NFT Galleries**: Showcase digital art collections
- 🏘️ **Communities**: Build neighborhoods and districts
- 💼 **Investment**: Speculate on prime virtual locations

## 🚀 Future Enhancements

- 🗺️ Plot visualization interface
- 🏘️ Neighborhood and district systems
- 🎯 Advanced search and filtering
- 📈 Price history and analytics
- 🤝 Rental and leasing mechanisms


