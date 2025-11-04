# FinTech Fraud Detection Platform

Real-time fraud detection with graph features and behavioral biometrics. This repository contains two Clarity smart contracts that model a simple on-chain fraud scoring ledger and a graph feature registry. No traits or cross-contract calls are used.

## Overview

- stream-scoring-pipeline: Deterministic risk scoring for streaming transactions. Maintains admin-configurable weights, blacklists, and per-transaction results.
- graph-feature-service: Stores per-entity graph embeddings (scaled integers) and simple link counts for neighborhood strength. Provides read-only similarity utilities.

## Goals

- Transparency: On-chain scoring rules and audit trail of evaluations.
- Simplicity: Minimal deterministic math (fixed-point ints) and bounded inputs.
- Separation: Scoring and features are independent; external systems may orchestrate them off-chain.

## Structure

- contracts/: Clarity contracts
- settings/: Clarinet chain configs
- tests/: Generated test scaffolds
- Clarinet.toml, package.json: Tooling configs

## Branching

- main: Initialization and docs only
- development: Active contract work

## Commands

- clarinet check: Validate Clarity code
- clarinet console: Local REPL for read-only invocations

## Data model

### stream-scoring-pipeline

- Admin principal and monotonic revision
- Config map for weights and thresholds
- Blacklists for device and merchant IDs
- Score records keyed by tx-id: inputs, computed score, flags, author, rev

### graph-feature-service

- Admin principal and revision
- Embeddings per entity (device/merchant/identity): list<int> scaled by 1_000
- Optional norms and link counters by pair keys for relationship strength

## Security

- Admin-only config updates
- Input bounds and length checks
- No external calls or traits

## License

MIT
