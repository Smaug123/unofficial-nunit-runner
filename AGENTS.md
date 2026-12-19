# Working on unofficial-nunit-runner

Use `Consumer` for passing runner scenarios and `FailingConsumer` to check failure reporting. The latter is expected to fail. See the self-test jobs in `.github/workflows/ci.yaml` for the expected outcomes.

Run these checks from the repository root.

```sh
nix develop -c dotnet build
nix develop -c dotnet test
```
