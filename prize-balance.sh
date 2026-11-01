#!/bin/bash
CID=hqxm3-eaaaa-aaaam-ajppa-cai
RAW=$(dfx canister --network ic --identity anonymous call ryjl3-tyaaa-aaaaa-aaaba-cai icrc1_balance_of "(record { owner = principal \"$CID\"; subaccount = null })" --query 2>/dev/null | tr -d '_' | grep -o '[0-9]\+' | head -1)
echo "Prize canister ICP balance: $RAW e8s = $(awk "BEGIN{printf \"%.8f\", $RAW/100000000}") ICP"
