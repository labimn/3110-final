SpendWise Installation Guide
1. Supported Environment
SpendWise is an OCaml application that compiles to JavaScript and runs in a web browser.
Operating system: Ubuntu Linux (including Ubuntu through WSL2 on Windows).
OCaml version: Record the version used for the successful setup below.
Build system: OPAM and Dune.
Browser: A modern browser such as Chrome or Firefox.
The development setup was tested using Ubuntu through WSL on Windows. Other operating systems may work, but have not been verified.
2. Install System Dependencies
Run these commands in your terminal. On Windows, open your Ubuntu WSL terminal.
sudo apt update
sudo apt install -y git build-essential m4 pkg-config python3
Install OPAM by following the official instructions:
https://opam.ocaml.org/doc/Install.html
Initialize OPAM:
opam init
eval "$(opam env)"
3. Download the Project
Clone the repository:
git clone https://github.com/labimn/3110-final.git
cd 3110-final
All remaining commands in this guide should be run from the project's root directory (3110-final).
4. Create an OPAM Switch and Install Packages
Create a fresh local OPAM switch:
opam switch create . 5.2.1
eval "$(opam env)"
Install the project's declared dependencies, including test dependencies:
opam install . --deps-only --with-test
This installs the OCaml packages specified by the project, including the dependencies needed for JavaScript compilation and testing.
Confirm the installed versions:
ocamlc -version
opam --version
dune --version
5. Build the Application
From the project root, run:
dune build public/index.html
This compiles the OCaml application and generates the browser-ready files in:
_build/default/public/
The generated directory should contain index.html, main.js, and style.css.
6. Run the Tests
Run the automated test suite:
dune test
The tests check the application's core functionality, including transactions, budgets, and savings goals.
A successful run should finish without test failures.
7. Run SpendWise in a Browser
After building the project, start a local HTTP server from the project root:
python3 -m http.server 8765 --bind 127.0.0.1 --directory _build/default/public
Open the following address in your browser:
http://127.0.0.1:8765/
You should see the SpendWise application.
Keep the terminal running while using the application. To stop the server, press Ctrl+C.
8. Example Usage
Try the following example to verify that the transaction and budgeting features work:
Open SpendWise in your browser.
Navigate to the budget section.
Create a monthly budget for the Food category with a limit of $300.
Add an expense transaction:
Amount: 45.00
Category: Food
Type: Expense
Description: Groceries
Date: 2026-12-06
Return to the budget section.
The Food budget should show $45.00 spent and $255.00 remaining. The budget should also display its current warning status based on the spending threshold.
You can add more Food expenses to see the remaining balance and warning status update as spending approaches the budget limit.
9. External Services and Credentials
SpendWise does not require external API keys, accounts, or private credentials to build or run locally.
10. Fresh Installation Verification
Tester: Mina Liu
Operating system: macOS 26.6.2, Apple Silicon
OCaml version: 5.2.1
Result: Fresh clone and fresh OPAM switch; dependency installation, build, tests, browser launch, and example usage succeeded.
Issues encountered and fixes: An SDK mismatch initially caused dependency installation to fail. Selecting the installed macOS 26 SDK when building OCaml and dependencies resolved it.
