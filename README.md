# 🏠 Rent-to-Own Smart Contract

A Clarity smart contract that enables rent-to-own agreements on the Stacks blockchain. Tenants can gradually build ownership equity through monthly rent payments, with a portion of each payment contributing toward eventual property ownership.

## ✨ Features

- 🏡 **Property Registration**: Landlords can create rent-to-own properties with customizable terms
- 💰 **Monthly Rent Payments**: Automated rent collection with ownership contribution tracking
- 📈 **Ownership Progress**: Real-time tracking of ownership equity buildup
- 🔄 **Additional Payments**: Tenants can make extra payments to accelerate ownership
- ⏰ **Payment Scheduling**: Enforced payment intervals and due date tracking
- 🎯 **Automatic Ownership Transfer**: Property ownership transfers when threshold is reached

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet for testing

### Installation

```bash
clarinet new rent-to-own-project
cd rent-to-own-project
```

Copy the contract code into `contracts/Rent-to-Own-Smart-Contract.clar`

## 📋 Usage

### For Landlords

#### 1. Create a Property
```clarity
(contract-call? .Rent-to-Own-Smart-Contract create-property 
  u1000000  ;; monthly-rent (1 STX)
  u20       ;; ownership-percentage (20% of rent goes to ownership)
  u50000000 ;; ownership-threshold (50 STX total to own)
  u144      ;; payment-due-interval (144 blocks ≈ 1 day)
  u100000000) ;; property-value (100 STX)
```

#### 2. Terminate Contract (if needed)
```clarity
(contract-call? .Rent-to-Own-Smart-Contract terminate-contract u1)
```

### For Tenants

#### 1. Register as Tenant
```clarity
(contract-call? .Rent-to-Own-Smart-Contract register-as-tenant u1)
```

#### 2. Pay Monthly Rent
```clarity
(contract-call? .Rent-to-Own-Smart-Contract pay-rent u1)
```

#### 3. Make Additional Payments
```clarity
(contract-call? .Rent-to-Own-Smart-Contract make-additional-payment u1 u5000000)
```

### Read-Only Functions

#### Check Property Details
```clarity
(contract-call? .Rent-to-Own-Smart-Contract get-property u1)
```

#### View Ownership Progress
```clarity
(contract-call? .Rent-to-Own-Smart-Contract get-ownership-progress u1)
```

#### Check Payment Status
```clarity
(contract-call? .Rent-to-Own-Smart-Contract is-payment-due u1)
```

## 🔧 Contract Functions

| Function | Type | Description |
|----------|------|-------------|
| `create-property` | Public | Create a new rent-to-own property |
| `register-as-tenant` | Public | Register as tenant for a property |
| `pay-rent` | Public | Make monthly rent payment |
| `make-additional-payment` | Public | Make extra payment toward ownership |
| `terminate-contract` | Public | Terminate contract (landlord only) |
| `get-property` | Read-only | Get property details |
| `get-ownership-progress` | Read-only | Check ownership progress |
| `is-payment-due` | Read-only | Check if payment is due |

## 🧪 Testing

Run the test suite:

```bash
clarinet test
```

Check contract syntax:

```bash
clarinet check
```

## 📊 Contract Parameters

- **Monthly Rent**: Amount tenant pays each period
- **Ownership Percentage**: Portion of rent contributing to ownership (1-100%)
- **Ownership Threshold**: Total amount needed to gain full ownership
- **Payment Interval**: Blocks between required payments
- **Property Value**: Total value of the property

## 🔒 Security Features

- ✅ Owner authorization checks
- ✅ Payment validation
- ✅ Overdue payment prevention
- ✅ Invalid amount protection
- ✅ Contract state validation

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests
5. Submit a pull request

## 📄 License

This project is licensed under the MIT License.

## 🆘 Support

For questions and support, please open an issue in the repository.
```

**Git Commit Message:**
```
feat: implement rent-to-own smart contract with ownership tracking and automated transfers
```

**GitHub Pull Request Title:**
```
🏠 Add Rent-to-Own Smart Contract Implementation
```

**GitHub Pull Request Description:**
```
## Summary
This PR introduces a comprehensive rent-to-own smart contract that enables tenants to gradually build ownership equity through monthly rent payments.

##
