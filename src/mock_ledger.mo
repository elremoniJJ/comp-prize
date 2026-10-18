import Nat "mo:base/Nat";
import Nat64 "mo:base/Nat64";
import Blob "mo:base/Blob";
import Array "mo:base/Array";
import Debug "mo:base/Debug";

persistent actor MockLedger {
  type Account = { owner : Principal; subaccount : ?Blob };
  type TransferArg = {
    from_subaccount : ?Blob; to : Account; amount : Nat;
    fee : ?Nat; memo : ?Blob; created_at_time : ?Nat64;
  };
  type TransferError = {
    #BadFee : { expected_fee : Nat };
    #BadBurn : { min_burn_amount : Nat };
    #InsufficientFunds : { balance : Nat };
    #TooOld;
    #CreatedInFuture : { ledger_time : Nat64 };
    #TemporarilyUnavailable;
    #Duplicate : { duplicate_of : Nat };
    #GenericError : { error_code : Nat; message : Text };
  };
  type TransferResult = { #Ok : Nat; #Err : TransferError };
  type Mode = { #ok; #trap; #badFee; #lostReply };

  var mode : Mode = #ok;
  var balance : Nat = 0;
  var fee : Nat = 10_000;
  var seen : [(Blob, Nat64, Nat)] = [];
  var sent : Nat = 0;

  public func setMode(m : Mode) : async () { mode := m };
  public func setBalance(n : Nat) : async () { balance := n };
  public query func sentCount() : async Nat { sent };
  public query func icrc1_fee() : async Nat { fee };
  public query func icrc1_balance_of(_a : Account) : async Nat { balance };
  public query func account_identifier(_a : Account) : async Blob { Blob.fromArray([0, 1, 2, 3]) };

  public func icrc1_transfer(a : TransferArg) : async TransferResult {
    switch (mode) {
      case (#trap) { Debug.trap("simulated outage") };
      case (#badFee) { return #Err(#BadFee({ expected_fee = fee })) };
      case (_) {};
    };
    switch (a.memo, a.created_at_time) {
      case (?m, ?t) {
        for ((sm, st, sb) in seen.vals()) {
          if (sm == m and st == t) return #Err(#Duplicate({ duplicate_of = sb }));
        };
      };
      case _ {};
    };
    if (balance < a.amount + fee) return #Err(#InsufficientFunds({ balance }));
    balance -= a.amount + fee;
    sent += 1;
    switch (a.memo, a.created_at_time) {
      case (?m, ?t) { seen := Array.append(seen, [(m, t, sent)]) };
      case _ {};
    };
    if (mode == #lostReply) { return #Err(#TemporarilyUnavailable) };
    #Ok(sent);
  };
}