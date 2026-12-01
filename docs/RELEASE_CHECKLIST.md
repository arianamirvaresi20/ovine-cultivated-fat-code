# GitHub and Zenodo release checklist

- [ ] Confirm software authorship and institutional approval, including permission to release source data and third-party content.
- [ ] Select and add an appropriate software license (e.g., MIT if authorized); do not treat this draft as already licensed.
- [ ] Verify all code and reproduce final outputs with the exact inputs; record historical package versions and add a lockfile if available.
- [ ] Add missing scripts and source-data links where relevant. Avoid publishing confidential or unapproved data.
- [ ] Update `CITATION.cff` with confirmed authors, optional ORCIDs, repository URL and release date when known. Do not invent identifiers.
- [ ] Create a GitHub repository (suggested name: `ovine-cultivated-fat-code`), upload the contents of this directory, and commit them.
- [ ] Connect GitHub to Zenodo and enable the repository at https://zenodo.org/account/settings/github/ (or use the direct software upload workflow).
- [ ] Create GitHub release `v1.0.0` only after validation. Zenodo will archive the release if integration is enabled; check record metadata and DOI. Alternatively, upload the ZIP as a software record directly to Zenodo.
- [ ] Add the actual Zenodo DOI to README and the manuscript Code availability statement; verify that the DOI resolves. If code is revised, publish a new version rather than overwriting the archived release.

Official documentation:
- https://help.zenodo.org/docs/github/
- https://help.zenodo.org/docs/github/describe-software/citation-file/
- https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/about-citation-files

## Suggested manuscript wording (after public deposition only)

The R scripts used for growth kinetics visualization, transcript-abundance distributions, differential expression visualization, comparative functional enrichment plots, and serum-free medium modeling and optimization are available in the accompanying software repository at [insert actual DOI]. The repository includes input specifications and instructions for executing the scripts. [Add links to other code and data, as applicable.]

Do not claim the code is publicly available until the release is actually published.
