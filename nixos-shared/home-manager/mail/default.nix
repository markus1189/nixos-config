{ lib, ... }:

# himalaya over IMAP so agents can read mail. No SMTP on purpose: nothing can be
# sent; IMAP flag/move/delete still work (app passwords grant full access).
let
  # prefix: the server names special folders by account locale ([Gmail] vs
  # [Google Mail] for German), visible in `himalaya mailbox list`.
  gmail = name: address: prefix: {
    inherit address;
    userName = address;
    realName = "Markus Hauck";
    flavor = "gmail.com";
    passwordCommand = [
      "cat"
      "/run/agenix/gmail-${name}"
    ];
    imap.authentication = "plain";
    # flavor gmail.com fills in SMTP by default
    smtp = lib.mkForce null;
    himalaya = {
      enable = true;
      # Without them the generated config has no account address, and composed
      # mail and saved drafts carry no From: header.
      settings.email = address;
      settings.display-name = "Markus Hauck";
      settings.mailbox.alias = {
        sent = "${prefix}/Sent Mail";
        drafts = "${prefix}/Drafts";
        trash = "${prefix}/Trash";
        archive = "${prefix}/All Mail";
      };
    };
  };
in
{
  programs.himalaya.enable = true;

  accounts.email.accounts = {
    work = gmail "work" "markus.hauck@codecentric.de" "[Gmail]";
    personal = gmail "personal" "markus1189@gmail.com" "[Google Mail]" // {
      primary = true;
    };
  };
}
