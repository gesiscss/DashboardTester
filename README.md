# DashboardTester

**Overview** | [Setup](docs/setup.md) | [ChatDashboard Settings](docs/prepare-chatdashboard.md) | [Run Simulation](docs/run-simulation.md) | [Data Validation](docs/validate-run.md)

## Overview

DashboardTester helps you check that [ChatDashboard](https://github.com/gesiscss/ChatDashboard) saves exactly the data participants agree to donate. Run it from R before you invite participants to your study.

1. **Simulate donations.** DashboardTester uses RSelenium to sign in through a browser and donate selected data from synthetic WhatsApp chats. It records each test participant’s pseudonym, time zone, selected columns and excluded rows.
2. **Verify the results.** Download the encrypted donations. DashboardTester decrypts them locally in R and checks the rows, columns, values and metadata against the original chats and recorded choices.

The default run simulates 10 participants. Use synthetic chats on a separate test instance with ChatDashboard’s default donation columns and survey ID forwarding.

For exports **with media**, increase `max_file_mib` in ChatDashboard’s `app.R` as needed and test a representative ZIP manually on each phone platform. DashboardTester uses TXT files.

## Citation

If you use DashboardTester in your research, please cite the original ChatDashboard paper.

Kohne, J., & Montag, C. (2024). [ChatDashboard: A Framework to collect, link, and process donated WhatsApp Chat Log Data](https://doi.org/10.3758/s13428-023-02276-1). *Behavior Research Methods, 56*, 3658–3684.

### BibTeX

```bibtex
@article{kohne2024chatdashboard,
  title={Chat{D}ashboard: {A} {F}ramework to collect, link, and process donated {W}hats{A}pp {C}hat {L}og {D}ata},
  author={Kohne, Julian and Montag, Christian},
  journal={Behavior Research Methods},
  volume={56},
  number = {4},
  pages={3658--3684},
  year={2024},
  publisher={Springer},
  doi={10.3758/s13428-023-02276-1}
}
```

---

[Setup →](docs/setup.md)
