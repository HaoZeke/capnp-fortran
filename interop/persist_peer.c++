// Cap'n Proto C++ vat for Persistent.save.
// `persist_peer PORT` serves a Vault on 127.0.0.1:PORT.
// `persist_peer PORT client` runs the C++ client script against that
// server and prints one line per step. persist_client.f90 prints the
// same lines, so run_persist.sh can compare the two transcripts.
#include "persist.capnp.h"
#include <capnp/ez-rpc.h>
#include <kj/async.h>
#include <kj/debug.h>
#include <cinttypes>
#include <cstdio>
#include <cstring>
#include <string>

namespace {

constexpr uint64_t SERIAL = 0xf00dcafe00000161ull;

class ThingImpl final : public Thing::Server {
 public:
  explicit ThingImpl(std::string n) : name_(kj::mv(n)) {}

  kj::Promise<void> name(NameContext ctx) override {
    ctx.getResults().setName(name_);
    return kj::READY_NOW;
  }

  kj::Promise<void> save(SaveContext ctx) override {
    std::string token = "thing:" + name_;
    auto params = ctx.getParams();
    if (params.hasSealFor()) token += ":" + std::string(params.getSealFor().cStr());
    auto ref = ctx.getResults().initSturdyRef();
    ref.setToken(token);
    ref.setSerial(SERIAL);
    return kj::READY_NOW;
  }

 private:
  std::string name_;
};

class PlainImpl final : public Plain::Server {
 public:
  kj::Promise<void> name(NameContext ctx) override {
    ctx.getResults().setName("plain");
    return kj::READY_NOW;
  }
};

class VaultImpl final : public Vault::Server {
 public:
  kj::Promise<void> thing(ThingContext ctx) override {
    ctx.getResults().setCap(kj::heap<ThingImpl>("main"));
    return kj::READY_NOW;
  }

  kj::Promise<void> plain(PlainContext ctx) override {
    ctx.getResults().setCap(kj::heap<PlainImpl>());
    return kj::READY_NOW;
  }

  kj::Promise<void> restore(RestoreContext ctx) override {
    auto params = ctx.getParams();
    auto ref = params.getRef();
    KJ_REQUIRE(ref.getSerial() == SERIAL, "unknown sturdy ref serial");
    std::string token = ref.getToken().cStr();
    KJ_REQUIRE(token.rfind("thing:", 0) == 0, "not a Thing sturdy ref");
    std::string rest = token.substr(6);
    auto colon = rest.find(':');
    if (colon != std::string::npos) {
      KJ_REQUIRE(rest.substr(colon + 1) == params.getOwner().cStr(),
                 "sturdy ref sealed for another owner");
      rest = rest.substr(0, colon);
    }
    ctx.getResults().setCap(kj::heap<ThingImpl>(rest));
    return kj::READY_NOW;
  }
};

const char* typeName(kj::Exception::Type t) {
  switch (t) {
    case kj::Exception::Type::FAILED: return "failed";
    case kj::Exception::Type::OVERLOADED: return "overloaded";
    case kj::Exception::Type::DISCONNECTED: return "disconnected";
    case kj::Exception::Type::UNIMPLEMENTED: return "unimplemented";
  }
  return "unknown";
}

void printException(const char* step, const kj::Exception& e) {
  kj::StringPtr d = e.getDescription();
  if (d.startsWith("remote exception: ")) d = d.slice(strlen("remote exception: "));
  printf("%s type=%s reason=%s\n", step, typeName(e.getType()), d.cStr());
}

void printRef(const char* step, Ref::Reader ref) {
  printf("%s token=%s serial=%016" PRIX64 "\n", step, ref.getToken().cStr(), ref.getSerial());
}

int runClient(const std::string& port) {
  capnp::EzRpcClient client("127.0.0.1:" + port);
  auto& ws = client.getWaitScope();
  auto vault = client.getMain<Vault>();

  auto thing = vault.thingRequest().send().getCap();
  printf("name name=%s\n", thing.nameRequest().send().wait(ws).getName().cStr());

  auto sealedReq = thing.saveRequest();
  sealedReq.setSealFor("alice");
  auto sealed = sealedReq.send().wait(ws);
  printRef("save-sealed", sealed.getSturdyRef());

  auto unsealed = thing.saveRequest().send().wait(ws);
  printRef("save-unsealed", unsealed.getSturdyRef());

  auto rreq = vault.restoreRequest();
  rreq.setRef(sealed.getSturdyRef());
  rreq.setOwner("alice");
  auto restored = rreq.send().getCap();
  printf("restore-sealed name=%s\n", restored.nameRequest().send().wait(ws).getName().cStr());

  auto again = restored.saveRequest();
  again.setSealFor("bob");
  printRef("restored-save", again.send().wait(ws).getSturdyRef());

  auto wrong = vault.restoreRequest();
  wrong.setRef(sealed.getSturdyRef());
  wrong.setOwner("mallory");
  try {
    wrong.send().wait(ws);
    printf("restore-wrong-owner ok\n");
  } catch (const kj::Exception& e) {
    printException("restore-wrong-owner", e);
  }

  auto open = vault.restoreRequest();
  open.setRef(unsealed.getSturdyRef());
  open.setOwner("bob");
  auto openCap = open.send().getCap();
  printf("restore-unsealed name=%s\n", openCap.nameRequest().send().wait(ws).getName().cStr());

  auto plain = vault.plainRequest().send().getCap();
  printf("plain name=%s\n", plain.nameRequest().send().wait(ws).getName().cStr());
  auto psave = plain.castAs<capnp::Persistent<Ref, capnp::Text>>().saveRequest();
  psave.setSealFor("alice");
  try {
    psave.send().wait(ws);
    printf("plain-save ok\n");
  } catch (const kj::Exception& e) {
    printException("plain-save", e);
  }
  fflush(stdout);
  return 0;
}

}  // namespace

int main(int argc, char** argv) {
  std::string port = argc > 1 ? argv[1] : "43120";
  if (argc > 2 && std::string(argv[2]) == "client") return runClient(port);
  capnp::EzRpcServer server(kj::heap<VaultImpl>(), "127.0.0.1:" + port);
  auto& waitScope = server.getWaitScope();
  kj::NEVER_DONE.wait(waitScope);
}
