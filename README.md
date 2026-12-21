# Barev Pascal Library

A FreePascal implementation of the Barev protocol - a simplified peer-to-peer XMPP protocol for Yggdrasil IPv6 networks.

## Barev messenger preview

The Castle Game Engine application in `app/` provides a contact list and
one-to-one chats on Linux and Android. Start Yggdrasil separately. On
Android, connect its VPN before tapping **Detect**. Choose a nickname,
check the local IPv6 address and select a free TCP port (default `1337`).

1. Open **My ID** and share the address, port and Ed25519 public key. The
   **QR code** button displays the same identity as a versioned contact code;
   it can be saved as PNG or copied as text.
2. Choose **+ Contact**. Copy the address and tap **Paste** beside the
   address field, then repeat for the public key. You can also enter the
   details manually or choose **Scan QR** and select a PNG/JPEG contact code.
   Android can take a new photo or choose an existing image. Nickname case
   matters. Both numeric and `.barev.v6.alt` addresses work.
3. Compare the displayed SHA-256 fingerprint with the other person's
   **My ID** over a trusted channel. Approve only a match. Scanning a QR
   code fills the address, port and public key but does not trust them.
   Both people must add and verify each other.
4. Open the conversation. **Online**, **Away**, **Extended away** and
   **Busy** show the presence announced by the verified peer. A typing
   indicator clears when the peer sends, pauses, disconnects or stops updating it.
   **Queued** messages stay on this device until a
   connection is available and the encrypted writer accepts the data.
   This is not a delivery receipt. An interrupted write may be retried.

The message field wraps as you type. On Android, the field and the **Image**
and **Send** buttons stay above the navigation bar and keyboard.
Long-press the field and choose **Copy** to copy the whole draft or **Paste**
to append clipboard text. In contact fields, **Paste** replaces the field
contents. Long-press a text bubble and choose **Reply** to link to that
message. A preview appears above the draft, with **×** to remove the link.
Reply bubbles show a separate preview of the original when it is in
your history. **Copy** copies only the message text. Older messages
without a shared message ID can still be copied.

Replies use [XEP-0461](https://xmpp.org/extensions/xep-0461.html) with a
short [XEP-0428](https://xmpp.org/extensions/xep-0428.html) text fallback
for clients that do not display reply links.

Long-press a message with a shared message ID and choose **React**. Pick
an emoji to add it, or pick it again to remove it. Reactions appear below
the message and are shared in direct chats using
[XEP-0444](https://xmpp.org/extensions/xep-0444.html).

If Barev shows **Offline · No Yggdrasil address**, start Yggdrasil and
connect its VPN on Android. Barev checks again automatically.

Choose **Image** in a chat, review the preview and tap **Send** or **Cancel**.
Barev accepts static PNG and JPEG files up to 16 MiB, 8192 pixels per side
and 16 megapixels. Images up to 64 KiB use XHTML-IM
and Bits of Binary (BoB). Larger images use an SI offer and acknowledged
4 KiB In-Band Bytestreams (IBB) blocks. For incoming offers above 256 KiB,
open the chat to accept or decline. Originals and thumbnails stay in the
private conversation history. Open an image and tap **Save to gallery** on
Android to copy the original to `Pictures/Barev`, or choose **Save image…**
on Linux to select a destination. Use **My ID → Choose avatar** to select a
profile picture. Verified contacts fetch it by vCard when its hash changes.

Pidgin’s **Send File** uses a separate direct transfer (SI and XEP-0065
SOCKS5). Open the conversation to see the filename and byte count and choose
**Accept file** or **Decline**. After acceptance, Barev connects to the
verified contact’s own Yggdrasil address on TCP port `50000`–`50049`; the
sender needs an available incoming port in that range. The file travels
over Yggdrasil on this separate socket. Completed files up to 1 GiB stay
in the private profile. Choose **Save file…** in history to export a copy.

Use **Key** in a chat to review a contact or change the port. Removing a
contact retains its key and history. Replacing a key requires confirmation
and an empty outbox for that contact. On Android, **My ID → Listen in
background** starts a foreground service and remembers your choice on the
device. Barev keeps listening when you press Home, lock the screen, or
remove it from Recents, while Yggdrasil stays connected. Turn background
listening off in **My ID** to stop the service and keep it off on the
next launch. Allow notifications to see new-message alerts.

The private `profile/barev.sqlite` database contains one account, its
Ed25519 seed, pins, conversation history and unread state. The identity
and pin blobs use the `BAREVID1` and `BAREVPN1` layouts. The database is
unencrypted. Protect it like a private key. Android uses internal app
storage; clearing app data or uninstalling removes the identity. Desktop
uses the application configuration directory. Set `BAREV_PROFILE` to a
private directory (mode `0700`) to use another desktop profile. Run one
instance per profile.

### Encrypted backups

Choose **Backup** on the contact list to export the local identity, contacts,
message history, images, avatars and received files. The exported `.barev`
file is authenticated and encrypted with AES-256-GCM. Its password is
strengthened with PBKDF2-HMAC-SHA-256 using 600,000 iterations and a random
salt. The password is not written to disk.

**Restore encrypted backup** accepts a backup only when the current profile
is empty. Barev decrypts and validates the archive and its reconstructed
profile before replacing the empty profile; a failed restore leaves the
existing profile intact. The password is cleared when leaving either backup
page. Android keeps the selected backup in private cache storage only while
it is being restored.

### Building the Linux messenger

The desktop application uses Free Pascal 3.2.2, Castle Game Engine, GTK 3
and OpenGL. On Debian or Ubuntu, install the compiler and libraries:

```sh
sudo apt install git fpc libssl-dev libsqlite3-0 libfreetype6 libgtk-3-dev libgl-dev iproute2
```

From the Barev repository root, initialize the pinned Castle Game Engine
submodule and build its command-line tool:

```sh
git submodule update --init --recursive
export CASTLE_ENGINE_PATH="$PWD/third_party/castle-engine"
(cd "$CASTLE_ENGINE_PATH" && ./tools/build-tool/castle-engine_compile.sh)
```

Then build and run the messenger:

```sh
cd app
"$CASTLE_ENGINE_PATH/tools/build-tool/castle-engine" compile \
  --mode=release --compiler-option=-dCASTLE_DISABLE_LIBPNG
./barev_chat
```

The build option selects the Pascal PNG reader. Start Yggdrasil before
setting up your identity so **Detect** can find your local IPv6 address.

### Android

Use the Android SDK 36, NDK 27.3.13750724, JDK 21, Castle Game Engine and
FPC cross-compilers for `arm-android` and `aarch64-android`. Set
`ANDROID_HOME` and `CASTLE_ENGINE_PATH`. Put the Android-capable `fpc`
and `castle-engine` on `PATH`. The native builds also require Perl, Tcl,
Make, a host C compiler and `unzip`.

```sh
bash build/android-openssl.sh /path/to/openssl-3.5.9.tar.gz build/android
bash build/android-sqlite.sh /path/to/sqlite-src-3530400.zip build/android
bash build/android-preview.sh build/android
adb install -r app/barev_chat-0.1-android-debug.apk
```

The packaging script temporarily links the mobile service into the
engine's writable Android services directory. The Android application ID is
`am.norayr.barev`; its current launcher label is **Barev**. The preview uses
Android debug signing and supports ARMv7 and ARM64 from Android 7 (API 24).
The bundled fonts have separate licenses:
`app/data/DejaVu-LICENSE.txt` for DejaVu Sans and
`app/data/NotoEmoji-LICENSE.txt` for Noto Emoji.

#### Moving from `am.norayr.barev.preview`

Install the migration APK over the old preview without uninstalling it.
Android accepts the update only when both APKs use the same signing key.
Open **Barev migration → Backup**, save an encrypted `.barev` file,
then open **Restore encrypted backup** in an empty `am.norayr.barev`
profile. Verify the restored identity and conversations before removing
the old preview. Restoring does not merge profiles.

To package the migration APK locally, build the Android preview first,
then run `bash build/android-preview.sh build/android --migration` with
the same debug signing key as the old preview.

#### Unsigned Android APK

The unsigned build uses the pinned engine sources and compiles OpenSSL,
SQLite and FreeType from source. It also needs Gradle 9.8.2, `patch`,
and the GNU Arm and AArch64 binutils (`binutils-arm-linux-gnueabi` and
`binutils-aarch64-linux-gnu` on Debian). Use a clean
[Free Pascal 3.2.2 source checkout](https://gitlab.com/freepascal.org/fpc/source/-/tree/0d122c49534b480be9284c21bd60b53d99904346)
and these source archives:

- [OpenSSL 3.5.9](https://github.com/openssl/openssl/releases/download/openssl-3.5.9/openssl-3.5.9.tar.gz)
- [SQLite 3.53.4](https://www.sqlite.org/2026/sqlite-src-3530400.zip)
- [FreeType for Android](https://codeload.github.com/castle-engine/android-freetype/tar.gz/d74caec3849ee600ccb4f0366d9fd01fcf740008)

From the repository root, with the submodule initialized and `ANDROID_HOME`
and `JAVA_HOME` set:

```sh
bash build/android-compiler.sh /path/to/fpc-source build/android/toolchain
export PATH="$PWD/build/android/toolchain/bin:$PATH"
bash build/android-openssl.sh /path/to/openssl-3.5.9.tar.gz build/android
bash build/android-sqlite.sh /path/to/sqlite-src-3530400.zip build/android
bash build/android-freetype.sh /path/to/android-freetype.tar.gz build/android
bash build/android-unsigned.sh build/android
```

The unsigned APK is written to `build/android/barev-unsigned.apk`.

#### Signed Google Play bundle

The Play release is an Android App Bundle. Keep its upload keystore and password
outside the repository. By default, `build/android-play.sh` reads them from
`~/.local/share/barev/play-upload/upload.p12` and
`~/.local/share/barev/play-upload/upload.password`. Set `BAREV_KEY_DIR`,
`BAREV_KEYSTORE`, `BAREV_KEY_ALIAS`, and `BAREV_KEY_PASSWORD_FILE` to use a
different private key location.

```sh
bash build/android-play.sh build/android 0.7 7
```

The version and version code must match `app/CastleEngineManifest.xml`. The
signed bundle is written to `build/android/barev-VERSION-VERSION_CODE.aab`.
The script builds the release from source, signs only the final bundle, and
verifies the JAR signature without placing passwords in generated files.

## Overview

Barev enables direct messaging between nodes on Yggdrasil networks without central servers, using a "one pipe per buddy" connection model.

- **JID Format**: `nick@ipv6` or `nick@encoded.barev.v6.alt`
- **Port**: 1337 (default, configurable)
- **Protocol**: TCP over IPv6 (Yggdrasil addresses only)
- **Security**: Pinned accounts use mutual TLS 1.3 and SASL EXTERNAL. Legacy accounts rely on Yggdrasil transport.

## Project Structure

```
app/                       - Castle Game Engine desktop and Android client
barevaddress.pas           - Numeric and encoded contact addresses
barevstream.pas            - Stream framing, STARTTLS and SASL EXTERNAL
barevtls.pas               - Mutual TLS and Ed25519 key pinning
barevopenssl.pas           - OpenSSL 3 bindings
barevtypes.pas             - Basic types, constants, and data structures
barevxml.pas               - XML generation and parsing for XMPP stanzas
barevnet.pas               - Network/socket management (IPv6)
barev.pas                  - Main protocol client interface
barevstore.pas             - Private SQLite profile and encrypted backup archive
barevsession.pas           - Serialized session and background networking thread
barevimages.pas            - Bits of Binary and In-Band Bytestream handling
barevdirect.pas            - Direct XEP-0065 file-transfer receiver
barevqr.pas                - Versioned Barev contact URI validation
barevqrcode.pas            - Pure-Pascal QR code PNG generation
barevqrdecode.pas          - Pure-Pascal QR code image decoding
third_party/zxing/         - Apache-2.0 ZXing QR decoder subset adapted for FPC
third_party/castle-engine/ - Pinned Castle Game Engine submodule
tests/                     - Protocol, storage, cryptography and QR test suites
testbarev.pas              - Simple protocol test/demo program
```

The QR decoder is a Free Pascal adaptation of the Apache-2.0 ZXing.Delphi
v3.13.1 QR Code subset. Its license, attribution and modification notices are
in `third_party/zxing/`.

## License

Barev Pascal is licensed under GPL-3.0-only. See [LICENSE](LICENSE).
Bundled dependencies carry their own licenses.

## Requirements

- Free Pascal 3.2.2 with FCL-XML and the sockets units
- OpenSSL 3 development libraries (`libssl-dev` on Debian)
- Linux/Unix system (uses Unix sockets API)
- Yggdrasil network connection with IPv6 address

## Building

### Quick Build

```bash
make
```

This creates the `testbarev` executable.

### Manual Build

```bash
fpc testbarev.pas
```

### Building Individual Units

```bash
make install-units
```

This compiles all units into the `lib/` directory.

## Usage

### Pinned accounts

Use `TBarevClient.CreatePinned` with a persistent 32-byte Ed25519 seed.
Generate it once with `GenerateSeed` and keep it in private account storage.
`PublicKey(Seed)` is the 32-byte public key to exchange with a contact.
Compare `Fingerprint(Key)` with the contact through a trusted channel before
pinning. Both parties must pin each other's public key.

```pascal
Client := TBarevClient.CreatePinned(Nick, MyIPv6, Seed);
ClearSeed(Seed);
Buddy := Client.AddBuddy(PeerNick, PeerIPv6);
if Assigned(Buddy) and ParseKey(VerifiedPublicKeyHex, PeerKey) then
  Buddy.PinKey(PeerKey);
```

The application supplies the seed and pins each time it opens an account.
The contacts text file contains addresses and ports only. A pinned account
skips contacts without a pin. It closes the stream on authentication failure.
Wait for `csAuthenticated` before sending. `SendMessage` returns true when
the message enters the output buffer. Call `Process` regularly to transfer it.
The separate file-transfer connection uses Yggdrasil transport.

`TBarevClient.Create` selects legacy mode. Its ready state is `csOnline`.

### Simple Example

```pascal
uses
  Barev, BarevTypes;

var
  Client: TBarevClient;
  Buddy: TBarevBuddy;

begin
  // Create client with your nick and Yggdrasil IPv6
  Client := TBarevClient.Create('mynick', '201:af82:9f2f:7809::1');

  // Set up event handlers
  Client.OnMessageReceived := @OnMessageReceived;
  Client.OnBuddyStatus := @OnBuddyStatus;
  Client.OnLog := @OnLog;

  // Start listening
  if not Client.Start then
    WriteLn('Failed to start');

  // Add a buddy
  Buddy := Client.AddBuddy('friend', '201:7a74:aa1e:101a::a1');

  // Connect to buddy
  Client.ConnectToBuddy(Buddy.JID);

  // Main loop
  while Running do
  begin
    Client.Process;  // Handle network events
    // Your application logic here
    Sleep(100);
  end;

  // Cleanup
  Client.Stop;
  Client.Free;
end.
```

### Running the Test Program

```bash
./testbarev
```

The test program will prompt for:
1. Your nickname
2. Your Yggdrasil IPv6 address

Then provides an interactive command-line interface.

### Test Program Commands

```
help                   - Show help
add <nick@ipv6>        - Add a buddy
list                   - List all buddies
connect <nick@ipv6>    - Connect to a buddy
msg <nick@ipv6> <text> - Send a message
status <status> [msg]  - Set your status (available/away/dnd)
load <file>            - Load contacts from file
save <file>            - Save contacts to file
quit                   - Exit
```

### Contact List File Format

Create a text file (e.g., `contacts.txt`):

```
# Barev Contacts
# Format: nick@ipv6_address or nick@[ipv6_address]:port

alice@201:af82:9f2f:7809:be0c:360a:1587:6be7
bob@[201:7a74:aa1e:101a::a1]:5299
charlie@202:baad:cafe:1234::1
Ani@ai-e.barev.v6.alt
```

Nicknames are case-sensitive. `Ani@ai-e.barev.v6.alt` and `Ani@200::1`
identify the same contact. A complete IPv6 literal uses the default port.
When importing older lists, put brackets around IPv6 addresses with custom
ports so the last number is interpreted as the port.

Then load it:
```
> load contacts.txt
```

## API Reference

### TBarevClient

Main client class for Barev messaging.

#### Constructor
```pascal
constructor Create(const ANick, AMyIPv6: string; APort: Word = BAREV_DEFAULT_PORT);
```

#### Methods

**Client Control**
- `Start: Boolean` - Start the client and begin listening
- `Stop` - Stop the client
- `Process` - Process network events (call regularly in your main loop)

**Buddy Management**
- `AddBuddy(Nick, IPv6: string; Port: Word): TBarevBuddy` - Add a buddy
- `RemoveBuddy(JID: string): Boolean` - Remove a buddy
- `GetBuddy(JID: string): TBarevBuddy` - Find buddy by JID
- `GetBuddyCount: Integer` - Get number of buddies
- `GetBuddyByIndex(Index: Integer): TBarevBuddy` - Get buddy by index

**Contact List**
- `LoadContactsFromFile(FileName: string): Boolean` - Load contacts
- `SaveContactsToFile(FileName: string): Boolean` - Save contacts

**Communication**
- `ConnectToBuddy(JID: string): Boolean` - Initiate connection to buddy
- `SendMessage(JID, Text: string): Boolean` - Send a message
- `SendPresence(Status: TBuddyStatus; Message: string): Boolean` - Broadcast presence
- `SendPresenceToBuddy(JID: string; Status: TBuddyStatus; Message: string): Boolean` - Send presence to specific buddy

#### Event Handlers

```pascal
property OnBuddyStatus: TBuddyStatusEvent;
  // Called when buddy status changes
  // procedure(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus)

property OnMessageReceived: TMessageReceivedEvent;
  // Called when message is received
  // procedure(Buddy: TBarevBuddy; const MessageText: string)

property OnConnectionState: TConnectionStateEvent;
  // Called when connection state changes
  // procedure(Buddy: TBarevBuddy; State: TConnectionState)

property OnLog: TLogEvent;
  // Called for log messages
  // procedure(const LogLevel, Message: string)
```

### TBarevBuddy

Represents a contact/buddy.

#### Properties
- `Nick: string` - Buddy's nickname
- `IPv6Address: string` - Buddy's Yggdrasil IPv6 address
- `Port: Word` - Buddy's port number
- `JID: string` - Full JID (nick@ipv6)
- `Status: TBuddyStatus` - Current status
- `StatusMessage: string` - Status message

### Types

#### TBuddyStatus
```pascal
bsOffline
bsAvailable
bsAway
bsExtendedAway
bsDoNotDisturb
```

#### TConnectionState
```pascal
csDisconnected
csConnecting
csStreamInit
csAuthenticated
csOnline
```

## Testing Two Clients

### Terminal 1:
```bash
./testbarev
Enter your nick: alice
Enter your Yggdrasil IPv6: 201:af82:9f2f:7809::1

> add bob@201:7a74:aa1e:101a::a1
> connect bob@201:7a74:aa1e:101a::a1
```

### Terminal 2:
```bash
./testbarev
Enter your nick: bob
Enter your Yggdrasil IPv6: 201:7a74:aa1e:101a::a1

> add alice@201:af82:9f2f:7809::1
# Alice's connection should be accepted automatically
```

### Send Messages:
```bash
# In Terminal 1:
> msg bob@201:7a74:aa1e:101a::a1 Hello Bob!

# In Terminal 2:
*** Message from alice: Hello Bob!
> msg alice@201:af82:9f2f:7809::1 Hi Alice!
```

## Protocol Details

### Connection Model

- Each buddy pair maintains exactly ONE active TCP connection
- An established stream takes priority over a duplicate
- All bidirectional communication flows through this single pipe
- When both peers dial simultaneously, the lower JID keeps its outgoing connection

### Stream Flow

1. **Initiator** sends stream header:
```xml
<?xml version="1.0" encoding="UTF-8" ?>
<stream:stream xmlns="jabber:client" xmlns:stream="http://etherx.jabber.org/streams" from="you@your_ip" to="buddy@buddy_ip">
```

2. **Receiver** responds with their stream header:
```xml
<?xml version="1.0" encoding="UTF-8" ?>
<stream:stream xmlns="jabber:client" xmlns:stream="http://etherx.jabber.org/streams" from="buddy@buddy_ip" to="you@your_ip">
```

3. Pinned accounts negotiate STARTTLS, verify each other's Ed25519 key,
restart the XML stream, complete SASL EXTERNAL and restart the stream again.
Both peers then exchange presence:
```xml
<presence/>
```

4. Chat communication begins

### Message Format

```xml
<message to="buddy@buddy_ip" type="chat">
  <body>Hello world!</body>
</message>
```

### Keepalive (Ping/Pong)

The library automatically sends pings every 30 seconds and marks buddies offline after 3 consecutive failures.

## Automated checks

Run `make check` for contact, QR, backup, TLS, XML stream, profile, reply and outbox tests.
The tests use local socket pairs and disposable identities. To test two
workers on a machine with Yggdrasil, run `make check-session HOST=<IPv6>`
using a local Yggdrasil address and free ports 49171 and 49172.

For cross-client tests, build `tests/tls-test`, `tests/auth-protocol-host`
and `libbarev.so` in barev-purple. Optionally build the VOC plugin's
`TestTLS`, `ProtocolHost` and `libvoc-barev-test.so`. With Python 3 and
`cryptography` installed, run:

```sh
make check-interop PURPLE=/path/to/barev-purple VOC_BUILD=/path/to/barev-purple-oberon/build
```

Omit `VOC_BUILD` to run with just the C plugin.

## Android OpenSSL

The Android targets link to a private `libbarevssl.so` built from OpenSSL
3.5.9. With `ANDROID_HOME` pointing at the Android SDK and NDK 27.3.13750724
installed, run:

```sh
bash build/android-openssl.sh /path/to/openssl-3.5.9.tar.gz build/android
```

Use `-Flbuild/android/armeabi-v7a` or `-Flbuild/android/arm64-v8a` with
the corresponding FPC cross-compiler. Package each shared library under
its ABI directory. The libraries require Android API 24 or later.

## Troubleshooting

### "Failed to bind to port 1337"
- Port might already be in use
- Try a different port: `Client := TBarevClient.Create('nick', 'ipv6', 5300);`
- Check with: `netstat -tuln | grep 1337`

### "Connection refused"
- Buddy is not listening (not running Barev client)
- Wrong IPv6 address
- Firewall blocking port 1337
- Test connectivity: `ping6 <buddy_ipv6>`

### "Failed to connect: address resolution failed"
- Invalid IPv6 address format
- Not a Yggdrasil address (must start with 200-3ff)

### "Connection from unknown IP"
- Buddy not in your contact list
- Add them first: `add <nick@ipv6>`

## Contributing

This is an initial implementation. Improvements welcome!

Key areas for contribution:
- Windows support
- Better threading/async I/O
- Full XMPP compliance
- File transfer support
- Unit tests

## License

GPL v2 or later (matching original Pidgin Bonjour plugin)

## Credits

Based on the Pidgin Bonjour plugin, modified for Yggdrasil networks.
Protocol specification: barev.md

## References

- Barev Protocol: https://github.com/norayr/barev
- Yggdrasil Network: https://yggdrasil-network.github.io/
- XMPP Core: RFC 6120
- Pidgin: https://pidgin.im/
