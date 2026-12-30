<p align="center">
  <a href="https://atlas-app.io">
    <img src="https://storage.googleapis.com/geniusyield-atlas/logos/atlas-logo-light-mode.svg" alt="Atlas Logo" width="425" />
  </a>
  <h2 align="center">Application backend for Plutus smart contracts on Cardano</h2>
  <p align="center">
    <a href="https://atlas-app.io">
      <img src="https://img.shields.io/badge/-Documentation-blue?style=flat-square&logo=semantic-scholar&logoColor=white" />
    </a>
    <a href="https://github.com/adrian1-dot/atlas/commits/main">
      <img src="https://img.shields.io/github/commit-activity/m/adrian1-dot/atlas?style=flat-square&label=Commit%20Activity" />
    </a>
    <a href="https://github.com/adrian1-dot/atlas/blob/main/LICENSE">
      <img src="https://img.shields.io/github/license/adrian1-dot/atlas?style=flat-square&label=Licence" />
    </a>
    <a href="https://github.com/adrian1-dot/atlas/actions/workflows/build.yml?query=branch%3Amain">
      <img src="https://img.shields.io/github/actions/workflow/status/adrian1-dot/atlas/build.yml?style=flat-square&branch=main&label=Build" />
    </a>
    <a href="./CONTRIBUTING.md">
      <img src="https://img.shields.io/badge/PRs-welcome-brightgreen.svg?style=flat-square" />
    </a>
  </p>
</p>

This is a maintained fork of [geniusyield/atlas](https://github.com/geniusyield/atlas). It supports cardano-node 12, the Dijkstra era and UTxO-RPC. Please report bugs and ask questions in the [issues of this repository](https://github.com/adrian1-dot/atlas/issues). [CHANGELOG.md](./CHANGELOG.md) lists what is different.

## Table of contents

- 📋 [Documentation](#documentation)
- 🚀 [Features](#features)
- 📝 [Contributing](#contributing)
- ✨ [Credits](#credits)
- ⚖️ [License](#license)

## Documentation

You can find the documentation of the original project [here](https://atlas-app.io/). It does not cover the changes in this fork.

⚡ Learn how to leverage Atlas by building a complete end-to-end dApp: [Getting Started](https://atlas-app.io/getting-started).

To dive deeper into the Atlas implementation, build its Haddock with `cabal haddock`.

## Features

### Easily build transactions
Use an intuitive API to abstract away the complexity around building transactions, balancing UTxOs, and interfacing with Plutus smart contracts.

### Leverage first-class Haskell
Avoid code duplication between on-chain and off-chain code, interoperate with advanced functionalities offered by IOG's Cardano/Plutus libraries, and easily convert between Atlas and Cardano/Plutus types.

### Utilize modular data providers
Query ledger state information from a local node, Ogmios and Kupo, a UTxO-RPC server such as [Dolos](https://github.com/txpipe/dolos), or a service with the Blockfrost API. You can also build and contribute your own data provider!

### Test extensively
Use Atlas' test harness to write realistic [unit tests](https://atlas-app.io/getting-started/unit-tests) that correspond to on-chain behavior, and execute [integration tests](https://atlas-app.io/getting-started/integration-tests) against cardano node in a private network.

### Stay up to date
Benefit from Cardano's latest innovations such as **Reference Inputs**, **Inline Datums** and **Reference Scripts**.

## Contributing

We welcome all contributors! See [contributing guide](./CONTRIBUTING.md) for how to get started.

## Credits

Atlas has been made possible through support and expertise from:

| Organization                                                                                                              | Homepage                               |
|---------------------------------------------------------------------------------------------------------------------------|----------------------------------------|
| [<img src="https://storage.googleapis.com/geniusyield-atlas/logos/gy-black.png" width="140" />](https://geniusyield.co)   | [Genius Yield](https://geniusyield.co) | 
| [<img src="https://storage.googleapis.com/geniusyield-atlas/logos/mlabs.svg" width="140" />](https://mlabs.city/)         | [MLabs](https://mlabs.city/)           |
| [<img src="https://storage.googleapis.com/geniusyield-atlas/logos/well-typed.svg" width="140" />](https://well-typed.com/)| [Well-Typed](https://well-typed.com/)  |
| [<img src="https://storage.googleapis.com/geniusyield-atlas/logos/plank.svg" width="140" />](https://www.joinplank.com/)  | [Plank](https://www.joinplank.com/)    |
| [<img src="https://storage.googleapis.com/geniusyield-atlas/logos/maestro.svg" width="140" />](https://www.gomaestro.org/)| [Maestro](https://www.gomaestro.org/)  |


## License

[Apache-2.0](./LICENSE) © [GYELD GMBH](https://www.geniusyield.co).
