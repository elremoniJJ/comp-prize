import Principal "mo:base/Principal";
import Nat "mo:base/Nat";
import Nat8 "mo:base/Nat8";
import Nat64 "mo:base/Nat64";
import Int "mo:base/Int";
import Time "mo:base/Time";
import Blob "mo:base/Blob";
import Text "mo:base/Text";
import Array "mo:base/Array";
import Result "mo:base/Result";
import Cycles "mo:base/ExperimentalCycles";
import Debug "mo:base/Debug";
import Error "mo:base/Error";

persistent actor PrizeEscrow {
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
  type Ledger = actor {
    icrc1_transfer : shared TransferArg -> async TransferResult;
    icrc1_balance_of : shared query Account -> async Nat;
    icrc1_fee : shared query () -> async Nat;
    account_identifier : shared query Account -> async Blob;
  };

  type Status = { #paying; #paid; #needsCheck };
  type Payment = {
    competition : Nat; rank : Nat; recipient : Principal; amount : Nat;
    memo : Blob; createdAt : Nat64; status : Status; block : ?Nat; note : Text;
  };

  // Config (controller-only to change)
  var jalca : Principal = Principal.fromText("py4x3-piaaa-aaaai-ax2ya-cai");
  var ledgerId : Principal = Principal.fromText("ryjl3-tyaaa-aaaaa-aaaba-cai");
  var ceiling : Nat = 1_000_000_000;  // max single payment: 10 ICP
  var cap : Nat = 2_000_000_000;      // max per competition: 20 ICP
  var payments : [Payment] = [];
  transient var busy : Bool = false;

  // The ledger only detects duplicates inside 24h; stop retrying after 23h.
  let WINDOW : Nat64 = 23 * 60 * 60 * 1_000_000_000;

  func ledger() : Ledger { actor (Principal.toText(ledgerId)) : Ledger };
  func nowNs() : Nat64 { Nat64.fromNat(Int.abs(Time.now())) };
  func self() : Principal { Principal.fromActor(PrizeEscrow) };

  func findIdx(c : Nat, r : Nat) : ?Nat {
    var i = 0;
    for (p in payments.vals()) {
      if (p.competition == c and p.rank == r) return ?i;
      i += 1;
    };
    null;
  };
  func setPayment(i : Nat, p : Payment) {
    payments := Array.tabulate<Payment>(payments.size(), func(j) { if (j == i) p else payments[j] });
  };
  func removePayment(c : Nat, r : Nat) {
    payments := Array.filter<Payment>(payments, func(p) { not (p.competition == c and p.rank == r) });
  };
  func totalFor(c : Nat) : Nat {
    var t = 0;
    for (p in payments.vals()) { if (p.competition == c) t += p.amount };
    t;
  };
  // Money promised but not yet confirmed paid: (sum of amounts, count)
  func owed() : (Nat, Nat) {
    var t = 0; var n = 0;
    for (p in payments.vals()) {
      switch (p.status) { case (#paid) {}; case (_) { t += p.amount; n += 1 } };
    };
    (t, n);
  };
  func hex(b : Blob) : Text {
    let digits = Text.toArray("0123456789abcdef");
    var out = "";
    for (byte in Blob.toArray(b).vals()) {
      let n = Nat8.toNat(byte);
      out #= Text.fromChar(digits[n / 16]) # Text.fromChar(digits[n % 16]);
    };
    out;
  };

  // ---------- JALCA-only: pay one prize ----------
  public shared ({ caller }) func pay(competition : Nat, rank : Nat, recipient : Principal, amount : Nat) : async Result.Result<Nat, Text> {
    if (caller != jalca) return #err("unauthorized");
    if (busy) return #err("busy, retry");
    busy := true;
    let r = try { await doPay(competition, rank, recipient, amount) } catch (_) { #err("internal error, retry") };
    busy := false;
    r;
  };

  func doPay(competition : Nat, rank : Nat, recipient : Principal, amount : Nat) : async Result.Result<Nat, Text> {
    if (rank < 1 or rank > 10) return #err("bad rank");
    if (amount == 0 or amount > ceiling) return #err("amount outside limits");
    if (Principal.isAnonymous(recipient) or recipient == self()) return #err("bad recipient");

    switch (findIdx(competition, rank)) {
      case (?i) {
        let p = payments[i];
        switch (p.status) {
          case (#paid) { return #ok(switch (p.block) { case (?b) b; case null 0 }) };
          case (#needsCheck) { return #err("needs manual check") };
          case (#paying) {
            if (p.recipient != recipient or p.amount != amount) return #err("retry must match the original payment");
            if (nowNs() > p.createdAt + WINDOW) {
              setPayment(i, { p with status = #needsCheck; note = "unresolved after 23h" });
              return #err("needs manual check");
            };
            return await send(i);
          };
        };
      };
      case null {};
    };

    if (totalFor(competition) + amount > cap) return #err("competition cap exceeded");
    let fee = await ledger().icrc1_fee();
    let bal = await ledger().icrc1_balance_of({ owner = self(); subaccount = null });
    let (owedAmt, owedCount) = owed();
    if (bal < owedAmt + amount + fee * (owedCount + 1)) return #err("insufficient balance");

    let p : Payment = {
      competition; rank; recipient; amount;
      memo = Text.encodeUtf8("prize:" # Nat.toText(competition) # ":" # Nat.toText(rank));
      createdAt = nowNs(); status = #paying; block = null; note = "";
    };
    payments := Array.append(payments, [p]);
    await send(payments.size() - 1);
  };

  func send(i : Nat) : async Result.Result<Nat, Text> {
    let p = payments[i];
    let res = try {
      await ledger().icrc1_transfer({
        from_subaccount = null;
        to = { owner = p.recipient; subaccount = null };
        amount = p.amount; fee = null; memo = ?p.memo; created_at_time = ?p.createdAt;
      });
    } catch (_) {
      return #err("ledger call failed, outcome unknown; retry the same payment");
    };
    switch (res) {
      case (#Ok(b)) { setPayment(i, { p with status = #paid; block = ?b }); #ok(b) };
      case (#Err(#Duplicate({ duplicate_of }))) {
        setPayment(i, { p with status = #paid; block = ?duplicate_of }); #ok(duplicate_of);
      };
      case (#Err(#TooOld)) {
        setPayment(i, { p with status = #needsCheck; note = "ledger said TooOld" });
        #err("needs manual check");
      };
      case (#Err(#TemporarilyUnavailable)) { #err("ledger temporarily unavailable; retry") };
      case (#Err(_)) {
        removePayment(p.competition, p.rank);
        #err("ledger rejected the transfer; prize remains claimable");
      };
    };
  };

  // ---------- Controller-only ----------
  public shared ({ caller }) func setConfig(j : Principal, l : Principal, c : Nat, k : Nat) : async Result.Result<(), Text> {
    if (not Principal.isController(caller)) return #err("unauthorized");
    if (c == 0 or k < c) return #err("bad limits");
    jalca := j; ledgerId := l; ceiling := c; cap := k;
    #ok();
  };

  public shared ({ caller }) func withdraw(to : Principal, amount : Nat, confirm : Text) : async Result.Result<Nat, Text> {
    if (not Principal.isController(caller)) return #err("unauthorized");
    if (confirm != "WITHDRAW") return #err("type WITHDRAW to confirm");
    if (busy) return #err("busy, retry");
    busy := true;
    let r = try { await doWithdraw(to, amount) } catch (_) { #err("outcome unknown; check balance before retrying") };
    busy := false;
    r;
  };

  func doWithdraw(to : Principal, amount : Nat) : async Result.Result<Nat, Text> {
    if (Principal.isAnonymous(to) or to == self()) return #err("bad destination");
    let fee = await ledger().icrc1_fee();
    let bal = await ledger().icrc1_balance_of({ owner = self(); subaccount = null });
    let (owedAmt, owedCount) = owed();
    // Never withdraw money that is promised to winners.
    if (bal < owedAmt + fee * owedCount + amount + fee) return #err("would dip into owed prizes");
    let res = await ledger().icrc1_transfer({
      from_subaccount = null; to = { owner = to; subaccount = null };
      amount; fee = null; memo = null; created_at_time = null;
    });
    switch (res) { case (#Ok(b)) #ok(b); case (#Err(_)) #err("ledger rejected the withdrawal") };
  };

  public shared ({ caller }) func status() : async Result.Result<{
    principal : Text; accountIdHex : Text; balance : Nat; owed : Nat; fee : Nat;
    cycles : Nat; ceiling : Nat; cap : Nat; jalca : Text; ledger : Text;
  }, Text> {
    if (not Principal.isController(caller)) return #err("unauthorized");
    let acct = { owner = self(); subaccount = null };
    let bal = await ledger().icrc1_balance_of(acct);
    let fee = await ledger().icrc1_fee();
    let id = await ledger().account_identifier(acct);
    let (o, n) = owed();
    #ok({
      principal = Principal.toText(self()); accountIdHex = hex(id); balance = bal;
      owed = o + fee * n; fee; cycles = Cycles.balance(); ceiling; cap;
      jalca = Principal.toText(jalca); ledger = Principal.toText(ledgerId);
    });
  };

  // ---------- JALCA or controller: read-only funds check ----------
  // Update call (not query) because it asks the ledger for the ICP balance.
  // Moves no funds and changes no state.
  public shared ({ caller }) func balances() : async { icpE8s : Nat; cycles : Nat } {
    if (caller != jalca and not Principal.isController(caller)) {
      Debug.trap("unauthorized");
    };
    let icp = await ledger().icrc1_balance_of({ owner = self(); subaccount = null });
    { icpE8s = icp; cycles = Cycles.balance() };
  };

  // ---------- Controller-only: send cycles to the other JALCA canisters ----------
  // Moves CYCLES only. It never touches ICP, payments or config. Cycles sent out
  // cannot be taken back, so there are four safety rails:
  //   1. only a controller can call it;
  //   2. the target must be one of the two hard-coded JALCA canisters;
  //   3. one call may send at most MAX_SEND_CYCLES;
  //   4. the balance must stay at or above RESERVE_CYCLES afterwards.
  let ESCROW_CANISTER : Principal = Principal.fromText("oqybv-uyaaa-aaaac-bf5oq-cai");
  let NFT_CANISTER : Principal = Principal.fromText("23quc-cyaaa-aaaac-bfvia-cai");
  let MAX_SEND_CYCLES : Nat = 20_000_000_000_000;  // 20 T per call
  let RESERVE_CYCLES : Nat = 8_000_000_000_000;    // never drop below 8 T

  type ManagementCanister = actor {
    deposit_cycles : shared { canister_id : Principal } -> async ();
  };

  public shared ({ caller }) func sendCycles(to : Principal, amount : Nat) : async Result.Result<Nat, Text> {
    if (not Principal.isController(caller)) return #err("unauthorized");
    if (to != ESCROW_CANISTER and to != NFT_CANISTER) return #err("target not allowed");
    if (amount == 0 or amount > MAX_SEND_CYCLES) return #err("amount outside limits");
    if (busy) return #err("busy, retry");
    if (Cycles.balance() < amount + RESERVE_CYCLES) return #err("would drop below reserve");
    busy := true;
    let ic : ManagementCanister = actor "aaaaa-aa";
    let result = try {
      Cycles.add<system>(amount);
      await ic.deposit_cycles({ canister_id = to });
      #ok(Cycles.balance());
    } catch (e) {
      #err("deposit failed: " # Error.message(e));
    };
    busy := false;
    result;
  };

  public shared query ({ caller }) func listPayments() : async [Payment] {
    if (not Principal.isController(caller)) return [];
    payments;
  };
}