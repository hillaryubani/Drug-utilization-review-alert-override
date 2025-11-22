# Drug-utilization-review-alert-override

Clinical decision support platform documenting alert overrides, reviewing appropriateness, and optimizing system effectiveness.

## Overview
This repository contains a Clarinet project with a Clarity smart contract that:
- Documents drug utilization review (DUR) alert overrides with reasons
- Reviews the appropriateness of override decisions
- Identifies patterns of alert fatigue among clinicians
- Optimizes clinical decision support system rules
- Improves overall effectiveness of medication safety alerts

## Tech
- Clarity (Stacks) via Clarinet
- No cross-contract calls; single-contract, self-contained design

## Getting started
- Install Clarinet: https://docs.hiro.so/clarinet/
- Check contracts: `clarinet check`
- Run tests: `npm test` (scaffolded)

## Branching model
- main: initialization + docs only
- development: contracts and changes
