{ lib, ... }:

# himalaya over IMAP so agents can read mail. No SMTP on purpose: nothing can be
# sent; IMAP flag/move/delete still work (app passwords grant full access).
let
  gmail = name: address: {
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
      settings.mailbox.alias = {
        sent = "[Gmail]/Sent Mail";
        drafts = "[Gmail]/Drafts";
        trash = "[Gmail]/Trash";
      };
    };
  };
in
{
  programs.himalaya.enable = true;

  accounts.email.accounts = {
    work = gmail "work" "markus.hauck@codecentric.de" // {
      primary = true;
    };
    personal = gmail "personal" "markus1189@gmail.com";
  };
}
