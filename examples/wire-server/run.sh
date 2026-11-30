#!/usr/bin/env bash

# put this to work with https://github.com/wireapp/wire-server
#
# if you are not familiar with / interested in the wire app, but want
# to bridge ldap and scim in some other context, this file should
# still serve you as a proof of concept, just ignore the parts where
# we're talking to wire.
#
# if you have managed to mutate this file into something that works
# for a different use case, or even if you run out of steam trying,
# we'd appreciate a PR or at least an issue with a code dump.
#
# WARNING: this test is hard to run, and it does not worry about
# polluting your system state.  are cleaner, but more involved
# approach can be found in
# https://github.com/wireapp/wire-server/pull/1709.

set -x
set -o pipefail
set -o errexit
cd "$( dirname "${BASH_SOURCE[0]}" )"/../../

# Scratch dir for slapd and the bridge configs (with the fresh SCIM token
# and $LDAP_PORT); the files under examples/ stay untouched.
WORKDIR=$(mktemp -d)
export BRIDGE_CONF1=conf1.yaml
export BRIDGE_CONF2=conf2.yaml
# Unset: `cabal run`.  Set to test an image, e.g.
# LSB_IMAGE=quay.io/wire/ldap-scim-bridge:7.0.0-rc.1
export LSB_IMAGE="${LSB_IMAGE:-}"
# slapd runs as the current user, so not on 389.
export LDAP_PORT="${LDAP_PORT:=3890}"
# Not `localhost`: slapd binds every address it resolves to, and fails on duplicates.
export LDAP_URL="ldap://127.0.0.1:${LDAP_PORT}"
export WIRE_USERID
export WIRE_TEAMID
export SCIM_TOKEN
export SCIM_TOKEN_ID
export SCIM_TOKEN_FULL
export WIRE_SAMLIDP
export WIRE_SERVER_PATH="${WIRE_SERVER_PATH:=${HOME}/src/wire-server}"
export SPAR_URL=http://localhost:8088
export BRIG_URL=http://localhost:8082
export GALLEY_URL=http://localhost:8085

# A fresh, empty OpenLDAP from nixpkgs for every run, stopped on exit.
function start_slapd() {
  OPENLDAP=$(nix build --no-link --print-out-paths 'nixpkgs#openldap^out')
  mkdir "$WORKDIR/ldap-data"
  cat >"$WORKDIR/slapd.conf" <<EOF
include $OPENLDAP/etc/schema/core.schema
include $OPENLDAP/etc/schema/cosine.schema
include $OPENLDAP/etc/schema/inetorgperson.schema
include $OPENLDAP/etc/schema/nis.schema
database mdb
suffix "dc=nodomain"
rootdn "cn=admin,dc=nodomain"
rootpw geheim
directory $WORKDIR/ldap-data
EOF
  # -d keeps slapd in the foreground and logging to a file, not to syslog.
  "$OPENLDAP/libexec/slapd" -d stats -f "$WORKDIR/slapd.conf" -h "$LDAP_URL" >"$WORKDIR/slapd.log" 2>&1 &
  SLAPD_PID=$!
  trap 'kill "$SLAPD_PID" 2>/dev/null || true' EXIT
  for _ in $(seq 50); do
    ldap ldapwhoami >/dev/null 2>&1 && break
    sleep 0.2
  done
  ldap ldapwhoami || { cat "$WORKDIR/slapd.log"; false; }
  ldap ldapadd <<EOF
dn: dc=nodomain
objectClass: dcObject
objectClass: organization
dc: nodomain
o: nodomain
EOF
}

function ldap() {
  "$OPENLDAP/bin/$1" -x -D "cn=admin,dc=nodomain" -w geheim -H "$LDAP_URL" "${@:2}"
}

function scaffolding1() {
  ldap ldapadd -f ./ldif/dirs.ldif
  ldap ldapadd -f ./ldif/new_users.ldif
}

function scaffolding2() {
  ldap ldapadd -f ./ldif/deleted_users.ldif
}

function run_bridge() {
  if [ -n "$LSB_IMAGE" ]; then
    docker run --rm --network=host \
      --mount type=bind,src="$WORKDIR",target=/mnt \
      "$LSB_IMAGE" ldap-scim-bridge "/mnt/$1"
  else
    cabal run ldap-scim-bridge "$WORKDIR/$1"
  fi
}

function scaffolding_spar() {
  if ( curl -s $BRIG_URL/i/status ); then
    WIRE_USER=$("${WIRE_SERVER_PATH}"/hack/bin/create_test_team_admins.sh -c)
    # shellcheck disable=SC2001
    # (style): See if you can use ${variable//search/replace} instead.
    WIRE_USERID=$(echo "$WIRE_USER" | sed 's/^\([^,]\+\),\([^,]\+\),\([^,]\+\)$/\1/') 
    # shellcheck disable=SC2001
    # (style): See if you can use ${variable//search/replace} instead.
    WIRE_PASSWD=$(echo "$WIRE_USER" | sed 's/^\([^,]\+\),\([^,]\+\),\([^,]\+\)$/\3/') 
    WIRE_TEAMID=$(curl -s -H'content-type: application/json' -H'Z-User: '"${WIRE_USERID}" "$BRIG_URL/self" | jq .team | xargs echo)

    # create a saml idp (if we don't, users will not be created, but invited, which would make the following more awkward to write down).
    curl -s -X PUT \
      --header "Z-User: $WIRE_USERID" \
      --header 'Content-Type: application/json;charset=utf-8' \
      -d '{"status": "enabled"}' \
      ${GALLEY_URL}/i/teams/"$WIRE_TEAMID"/features/sso >/dev/null
    WIRE_SAMLIDP=$(curl -X POST \
      --header "Z-User: $WIRE_USERID" \
      --header 'Content-Type: application/xml;charset=utf-8' \
      -d "<EntityDescriptor xmlns:samlp=\"urn:oasis:names:tc:SAML:2.0:protocol\" xmlns:samla=\"urn:oasis:names:tc:SAML:2.0:assertion\" xmlns:samlm=\"urn:oasis:names:tc:SAML:2.0:metadata\" xmlns:ds=\"http://www.w3.org/2000/09/xmldsig#\" ID=\"_0c29ba62-a541-11e8-8042-873ef87bdcba\" entityID=\"https://issuer.net/_$(uuid)\" xmlns=\"urn:oasis:names:tc:SAML:2.0:metadata\"><IDPSSODescriptor protocolSupportEnumeration=\"urn:oasis:names:tc:SAML:2.0:protocol\"><KeyDescriptor use=\"signing\"><ds:KeyInfo><ds:X509Data><ds:X509Certificate>MIIBOTCBxKADAgECAg4TIFmNatMeqaAE8BWQBTANBgkqhkiG9w0BAQsFADAAMB4XDTIxMDkwMzEzMjUyMVoXDTQxMDgyOTEzMjUyMVowADB6MA0GCSqGSIb3DQEBAQUAA2kAMGYCYQDPAqTk/nq2B/J0WH2FtiRh6nB8BvOc6M7d4K2KV0kXrePjeRPh+cDDf9mYrpntnjBa2LGAc0S4gjUXdvnt1Fxg2YYXYJ+N7+jxV36jUng7cGz1tEOB5RIj28Mv8/eXnjUCAREwDQYJKoZIhvcNAQELBQADYQBaIWDz832gg5jZPIy5z0CV1rWbUQALy6SUodWMezbzVF86hycUvZqAzd5Pir8084Mk/6FQK2Hbbml2LaHS8JnZpYxlgNIRNNonzScAUFclDi4NNmcxPuB6ycu9kK/0l+A=</ds:X509Certificate></ds:X509Data></ds:KeyInfo></KeyDescriptor><SingleSignOnService Binding=\"urn:oasis:names:tc:SAML:2.0:bindings:HTTP-POST\" Location=\"https://requri.net/fb9e3c14-25eb-482a-8df3-c71e3e83110b\"/></IDPSSODescriptor></EntityDescriptor>" \
      ${SPAR_URL}/identity-providers | jq .)
    if [ "$(echo "$WIRE_SAMLIDP" | jq .id)" == "null" ]; then
        echo "could not create idp: $WIRE_SAMLIDP"
        false
    fi

    # create a scim token
    SCIM_TOKEN_FULL=$(curl -X POST \
      --header "Z-User: $WIRE_USERID" \
      --header 'Content-Type: application/json;charset=utf-8' \
      -d '{ "description": "test '"$(date)"'", "password": "'"$WIRE_PASSWD"'" }' \
      ${SPAR_URL}/scim/auth-tokens)
    SCIM_TOKEN_ID=$(echo "$SCIM_TOKEN_FULL" | jq -r .info.id)
    SCIM_TOKEN=$(echo "$SCIM_TOKEN_FULL" | jq -r .token)
    ESCAPED_SCIM_TOKEN=$(echo "$SCIM_TOKEN" | sed 's/\+/\\\+/g;s_/_\\/_g;s/\=/\\=/g')
    for conf in "$BRIDGE_CONF1" "$BRIDGE_CONF2"; do
      sed -e 's/^  token: \"Bearer .*$/  token: \"Bearer '"${ESCAPED_SCIM_TOKEN}"'"/' \
          -e "s/^  port: 389\$/  port: ${LDAP_PORT}/" \
          "./examples/wire-server/$conf" >"$WORKDIR/$conf"
    done
  else
    # no wire-server running?
    echo "start wire service by going to the wire-server directory and running:"
    echo "./deploy/dockerephemeral/run.sh"
    echo "make cr"
    false
  fi
}

function assert_num_members() {
    sleep 2 # mitigate race conditions (increase the time if this function fails)
    if [ "$(curl -s -H'content-type: application/json' -H'Z-User: '"${WIRE_USERID}" http://localhost:8085/teams/"${WIRE_TEAMID}"/members | jq '.members|length')" != "$1" ]; then
      echo "$2"
      false
    fi
}

# ----------------------------------------------------------------------
# main

start_slapd

scaffolding_spar
echo WIRE_USERID: "$WIRE_USERID"
echo WIRE_TEAMID: "$WIRE_TEAMID"
echo SCIM_TOKEN: "$SCIM_TOKEN"

scaffolding1
ldap ldapsearch -LLL -b dc=nodomain
run_bridge "$BRIDGE_CONF1"
assert_num_members 2 "user could not be created!"

scaffolding2
ldap ldapsearch -LLL -b dc=nodomain
run_bridge "$BRIDGE_CONF2"
assert_num_members 1 "user could not be deleted!"
