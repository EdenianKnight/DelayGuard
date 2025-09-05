# DelayGuard-Insurance

DelayGuard is a decentralized, parametric insurance protocol for flight delays built on Stacks.

## Description

This project allows travelers to purchase insurance against flight delays. They pay a fixed STX premium into the smart contract. If an authorized oracle reports their flight as delayed, the contract logic permits the traveler to claim a predetermined STX payout automatically.

### Features

- **Automated Payouts:** Payouts are handled by smart contract logic, not a central company.
- **Trustless System:** Relies on an oracle to report flight status, triggering claims.
- **On-Chain Premiums:** Users pay premiums directly to the contract's secure vault.
- **Financial Primitive:** Demonstrates a core DeFi concept (parametric insurance) in a real-world context.

## Getting Started

To test this contract locally, you need to have `clarinet` installed.

1. Clone the repository.
2. Run `clarinet check` to verify the contract syntax.
3. Run `clarinet test` to execute the test suite.
