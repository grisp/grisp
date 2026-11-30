# Release instructions

## Send a release request

1. Replace `X.Y.Z` with the version that the user gives.
2. Run the following command.

   ```sh
   gh api --method POST repos/grisp/grisp/dispatches --input - <<'JSON'
   {"event_type":"release","client_payload":{"version":"X.Y.Z"}}
   JSON
   ```

3. Open the new **Release** run in [GitHub Actions](https://github.com/grisp/grisp/actions/workflows/release.yml).
4. Get the Hex approval link from the **Publish to Hex** step log. For a docs
   upload by itself, use the **Publish the Hex documentation** step log.
5. Follow the steps in [Generate prebuilt OTP packages](#generate-prebuilt-otp-packages).

The person who approves the release must complete two-factor authentication on Hex.
The workflow creates the GitHub release before staging the package and documentation on Hex.
The job ends after the upload succeeds. Hex approval can happen later.

## Continue a release

If the run fails after pushing the tag, correct the cause and select
**Re-run all jobs** on the original run. The workflow checks that the tag
belongs to that run.

## Generate prebuilt OTP packages

1. Use the [OTP versions table] to find the four most recent major OTP series.
2. Select the latest patch release in each series, starting at OTP 27.
3. Replace `OTP_VERSION` with one selected version in each copy of the command.
4. Paste the commands and the Hex approval link into your reply to the user.
5. Tell the user to run the commands after Hex shows the approved GRiSP version.

```sh
gh api --method POST repos/grisp/grisp/dispatches --input - <<'JSON'
{"event_type":"grisp-release","client_payload":{"otp":"OTP_VERSION","unit":false,"integration":true}}
JSON
```

End the release task after you give the user the link and commands.

[OTP versions table]: https://raw.githubusercontent.com/erlang/otp/master/otp_versions.table
