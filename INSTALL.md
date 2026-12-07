# SpendWise Installation Guide

## 1. Supported Environment

SpendWise is an OCaml application that compiles to JavaScript and runs in a web browser.

- **Operating system:** Ubuntu Linux (including Ubuntu through WSL2 on Windows) and macOS (Apple Silicon).
- **OCaml version:** 5.2.1
- **Build system:** OPAM and Dune.
- **Browser:** A modern browser such as Chrome or Firefox.

The application was tested using Ubuntu through WSL on Windows and macOS 26.6.2 on Apple Silicon. Other operating systems may work but have not been verified.

## 2. Install System Dependencies

### Ubuntu / WSL

Run the following commands in your terminal. On Windows, open your Ubuntu WSL terminal.

```bash
sudo apt update
sudo apt install -y git build-essential m4 pkg-config python3
```

### macOS

Ensure that the Xcode Command Line Tools are installed:

```bash
xcode-select --install
```

Ensure that Git and Python 3 are also installed.

### Install OPAM

Install OPAM by following the official instructions:

https://opam.ocaml.org/doc/Install.html

Initialize OPAM:

```bash
opam init
eval "$(opam env)"
```

## 3. Download the Project

Clone the repository:

```bash
git clone https://github.com/labimn/3110-final.git
cd 3110-final
```

All remaining commands in this guide should be run from the project's root directory (`3110-final`).

## 4. Create an OPAM Switch and Install Packages

Create a fresh local OPAM switch:

```bash
opam switch create . 5.2.1
eval "$(opam env)"
```

Install the project's declared dependencies, including test dependencies:

```bash
opam install . --deps-only --with-test
```

This installs the OCaml packages specified by the project, including the dependencies needed for JavaScript compilation and testing.

Confirm the installed versions:

```bash
ocamlc -version
opam --version
dune --version
```

## 5. Build the Application

From the project root, run:

```bash
dune build public/index.html
```

This compiles the OCaml application and generates the browser-ready files in:

```text
_build/default/public/
```

The generated directory should contain:

- `index.html`
- `main.js`
- `style.css`

No additional data files or external assets need to be downloaded.

## 6. Run the Tests

Run the automated test suite:

```bash
dune test
```

The tests check the application's core functionality, including transactions, budgets, and savings goals.

A successful run should finish without test failures.

## 7. Run SpendWise in a Browser

After building the project, start a local HTTP server from the project root:

```bash
python3 -m http.server 8765 --bind 127.0.0.1 --directory _build/default/public
```

Open the following address in your browser:

http://127.0.0.1:8765/

You should see the SpendWise application.

Keep the terminal running while using the application. To stop the server, press `Ctrl+C`.

Make sure to access the application through the local HTTP server rather than opening the source HTML file directly.

## 8. Example Usage

Try the following example to verify that the transaction and budgeting features work:

1. Open SpendWise in your browser.
2. Create a profile or select an existing profile.
3. Navigate to the budget section.
4. Create a monthly budget for the **Food** category with a limit of **$300**.
5. Add an expense transaction with the following information:
   - Amount: `45.00`
   - Category: `Food`
   - Type: `Expense`
   - Description: `Groceries`
   - Date: A date within the current month.
6. Return to the budget section.

The Food budget should show:

- **Budget limit:** $300.00
- **Amount spent:** $45.00
- **Remaining budget:** $255.00

The budget should also display its current warning status based on the spending threshold.

You can add more Food expenses to see the remaining balance and warning status update as spending approaches the budget limit.

## 9. External Services and Credentials

SpendWise does not require external API keys, accounts, or private credentials to build or run locally.

Application data is stored locally in the browser using localStorage.

## 10. Fresh Installation Verification

- **Tester:** Mina Liu
- **Operating system:** macOS 26.6.2, Apple Silicon
- **OCaml version:** 5.2.1
- **Testing environment:** Fresh repository clone and fresh OPAM switch.
- **Result:** Dependency installation, application build, automated tests, browser launch, and example usage succeeded.
- **Issues encountered and fixes:** An SDK mismatch initially caused dependency installation to fail. Selecting the installed macOS 26 SDK when building OCaml and its dependencies resolved the issue.
