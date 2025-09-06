# 🗳️ BallotX: Decentralized Diaspora Voting System

BallotX is a decentralized voting system built on Stacks blockchain that enables secure and transparent voting for diaspora communities.

## 🎯 Features

- ✨ Secure voter registration
- 🔐 One vote per registered voter
- 📊 Multiple proposal support
- ⏱️ Configurable voting periods
- 📈 Real-time voting statistics

## 🚀 Usage

### For Administrators

1. Deploy the contract
2. Create proposals using `create-proposal`
3. Set voting period using `start-voting`
4. Monitor participation using `get-voting-stats`

### For Voters

1. Register using `register-voter`
2. View proposals using `get-proposal`
3. Cast vote using `cast-vote`
4. Verify vote using `get-vote-info`

## 📋 Functions

### Public Functions
- `register-voter`: Register as an eligible voter
- `create-proposal`: Create a new proposal (admin only)
- `start-voting`: Set voting period (admin only)
- `cast-vote`: Cast vote for a proposal

### Read-Only Functions
- `get-proposal`: Get proposal details
- `get-voter-status`: Check voter registration status
- `get-vote-info`: Get voting details
- `get-voting-stats`: Get participation statistics
- `is-voting-active`: Check if voting is currently active

## 🔒 Security

- Only registered voters can participate
- One vote per voter
- Immutable vote records
- Time-bound voting periods

