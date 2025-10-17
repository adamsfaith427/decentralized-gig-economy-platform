# Decentralized Gig Economy Platform

A blockchain-based marketplace for freelance services without corporate intermediaries taking large fees. This platform enables workers to set their own rates while clients pay directly through smart contracts, ensuring transparency and fair compensation.

## Key Features

- **Direct Worker-Client Interaction**: Workers keep 95%+ of earnings instead of 70-80% on traditional platforms
- **Service Marketplace**: Enables workers to list services with descriptions, pricing, and availability
- **Search and Filtering**: Clients can find qualified providers based on skills and reputation
- **Secure Payments**: Escrow system with milestone-based payments for client security
- **Decentralized Reputation**: Mutual rating system where both workers and clients build reputations
- **Dispute Resolution**: Community-based arbitration with staked voting

## Smart Contracts

This project includes two primary smart contracts:

1. **Service Marketplace Protocol**: Handles service listings, search functionality, booking, and communication
2. **Payment & Reputation System**: Manages escrow, ratings, trust scores, and dispute resolution

## Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for deployment and testing

### Installation

```bash
# Clone the repository
git clone https://github.com/adamsfaith427/decentralized-gig-economy-platform.git

# Navigate to the project
cd decentralized-gig-economy-platform

# Install dependencies
npm install
```

### Testing

```bash
# Run tests
clarinet test

# Check contract syntax
clarinet check
```

## Development

This project follows a standard git workflow with:
- `main` branch containing stable releases
- `development` branch for ongoing development

## License

This project is open source under the MIT License.