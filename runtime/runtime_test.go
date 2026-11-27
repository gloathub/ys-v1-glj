package runtime

import (
	"encoding/json"
	"fmt"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"reflect"
	goruntime "runtime"
	"testing"

	"github.com/glojurelang/glojure/pkg/glj"
	jsystem "github.com/glojurelang/glojure/pkg/javacompat/system"
	"github.com/glojurelang/glojure/pkg/lang"
)

func mapValue(value any, key string) any {
	return glj.Var("clojure.core", "get").Invoke(value, lang.NewKeyword(key))
}

func TestJSONMapKeys(t *testing.T) {
	Load()
	write := glj.Var("clojure.data.json", "write-str")
	for _, tc := range []struct {
		name  string
		value any
		want  string
	}{
		{"colon string", lang.NewMap(":foo", true), `{":foo":true}`},
		{"colon only", lang.NewMap(":", true), `{":":true}`},
		{"multiple colons", lang.NewMap("::foo", true), `{"::foo":true}`},
		{"empty string", lang.NewMap("", true), `{"":true}`},
		{"keyword", lang.NewMap(lang.NewKeyword("foo"), true), `{"foo":true}`},
		{"namespaced keyword", lang.NewMap(lang.NewKeyword("ns/foo"), true),
			`{"ns/foo":true}`},
		{"distinct string and keyword",
			lang.NewMap(":foo", "string", lang.NewKeyword("foo"), "keyword"),
			`{":foo":"string","foo":"keyword"}`},
		{"escaped string", lang.NewMap(":\"\\\n", true),
			`{":\"\\\n":true}`},
		{"nested map", lang.NewMap("outer", lang.NewMap(":inner", true)),
			`{"outer":{":inner":true}}`},
	} {
		t.Run(tc.name, func(t *testing.T) {
			encoded := fmt.Sprint(write.Invoke(tc.value))
			var got, want any
			if err := json.Unmarshal([]byte(encoded), &got); err != nil {
				t.Fatalf("invalid JSON %q: %v", encoded, err)
			}
			if err := json.Unmarshal([]byte(tc.want), &want); err != nil {
				t.Fatal(err)
			}
			if !reflect.DeepEqual(got, want) {
				t.Fatalf("got %s, want %s", encoded, tc.want)
			}
		})
	}
}

func TestMathFunctions(t *testing.T) {
	Load()
	eval := glj.Var("clojure.core", "eval")
	for _, tc := range []struct{ expression, want string }{
		{`(yamlscript.std/round -1.5)`, `-1`},
		{`(yamlscript.std/round -0.5)`, `0`},
		{`(yamlscript.std/round 1.5)`, `2`},
		{`(yamlscript.std/floor -1.5)`, `-2.0`},
		{`(yamlscript.std/pow 2 10)`, `1024`},
		{`(integer? (yamlscript.std/pow 2 10))`, `true`},
		{`(yamlscript.std/pow 4 0.5)`, `2.0`},
		{`(yamlscript.std/pow 2 -3)`, `0.125`},
		{`(yamlscript.std/pow 2 3 2)`, `512`},
		{`(yamlscript.std/sqrt 81)`, `9.0`},
		{`(clojure.math/get-exponent 8)`, `3`},
	} {
		t.Run(tc.expression, func(t *testing.T) {
			got := eval.Invoke(glj.Read(tc.expression))
			if !lang.Equals(got, glj.Read(tc.want)) {
				t.Fatalf("got %v, want %s", got, tc.want)
			}
		})
	}
}

func TestSetOperators(t *testing.T) {
	Load()
	cases := []struct {
		expression string
		want       string
	}{
		{`(yamlscript.std/add+ #{1 2} [2 3])`, `#{1 2 3}`},
		{`(yamlscript.std/add+ [1 1] #{2})`, `[1 1 2]`},
		{`(yamlscript.std/sub+ #{1 2 3} '(2 3))`, `#{1}`},
		{`(yamlscript.std/sub+ [nil false 1] #{nil false})`, `[1]`},
		{`(yamlscript.std/mul+ #{nil false 1} [nil false])`, `#{nil false}`},
		{`(yamlscript.std/mul+ [3 1 3 2] #{3})`, `[3 3]`},
		{`(yamlscript.std/mul+ '(3 1 3 2) #{3})`, `(3 3)`},
		{`(vector? (yamlscript.std/mul+ [1] #{}))`, `true`},
		{`(seq? (yamlscript.std/sub+ '(1) #{1}))`, `true`},
		{`(yamlscript.std/sub+ #{nil false 1} nil false)`, `#{1}`},
		{`(yamlscript.std/mul+ [3 1 3 2] #{1 3} #{3})`, `[3 3]`},
		{`(yamlscript.std/lt #{} #{1} #{1 2})`, `true`},
		{`(yamlscript.std/le #{1} #{1})`, `true`},
		{`(yamlscript.std/gt #{1 2} #{1} #{})`, `true`},
		{`(yamlscript.std/ge #{1} #{1})`, `true`},
		{`(yamlscript.std/lt #{1} #{2 3})`, `false`},
		{`(yamlscript.std/lt #{1} #{1})`, `false`},
		{`(yamlscript.std/gt #{1} #{1})`, `false`},
		{`((yamlscript.std/lt #{1 2}) #{1})`, `true`},
		{`((yamlscript.std/ge #{1}) #{1})`, `true`},
		{`(apply yamlscript.std/lt (range 10000))`, `true`},
		{`(yamlscript.std/lt 2 1 #{})`, `false`},
	}
	eval := glj.Var("clojure.core", "eval")
	for _, tc := range cases {
		t.Run(tc.expression, func(t *testing.T) {
			got := eval.Invoke(glj.Read(tc.expression))
			if !lang.Equals(got, glj.Read(tc.want)) {
				t.Fatalf("got %v, want %s", got, tc.want)
			}
		})
	}
	for _, op := range []string{"lt", "le", "gt", "ge"} {
		for _, args := range []string{`#{1} [1]`, `[1] #{1}`} {
			expression := fmt.Sprintf(
				`(try (yamlscript.std/%s %s) false (catch go/any _ true))`,
				op, args,
			)
			t.Run(expression, func(t *testing.T) {
				if got := eval.Invoke(glj.Read(expression)); got != true {
					t.Fatal("mixed set/sequence comparison did not throw")
				}
			})
		}
	}
}

func TestPlatformArgsPreferHostedCommandLineArgs(t *testing.T) {
	Load()
	argsVar := lang.NSCore.FindInternedVar(
		lang.NewSymbol("*command-line-args*"),
	)
	originalArgs := argsVar.Deref()
	argsVar.BindRoot(lang.NewList("first", "second"))
	defer argsVar.BindRoot(originalArgs)

	originalVersion := jsystem.SetProperty("babashka.version", "test")
	defer func() {
		if originalVersion == nil {
			jsystem.ClearProperty("babashka.version")
		} else {
			jsystem.SetProperty("babashka.version", originalVersion)
		}
	}()

	got := fmt.Sprint(glj.Var("yamlscript.platform", "args").Invoke())
	if got != `["first" "second"]` {
		t.Fatalf(
			"platform args: got %q, want %q",
			got,
			`["first" "second"]`,
		)
	}
}

func TestLoadAndNativeBackends(t *testing.T) {
	Load()
	target := lang.FindOrCreateNamespace(lang.NewSymbol("ys-glj.runtime-test"))
	bindings := lang.NewMap(glj.Var("clojure.core", "*ns*"), target)
	glj.Var("clojure.core", "push-thread-bindings").Invoke(bindings)
	defer glj.Var("clojure.core", "pop-thread-bindings").Invoke()
	glj.Var(fmt.Sprintf("ys.v%d", APIVersion), "init").Invoke()

	if got := fmt.Sprint(glj.Var("yamlscript.platform", "arch").Invoke()); got != goruntime.GOARCH {
		t.Fatalf("platform arch: got %q, want %q", got, goruntime.GOARCH)
	}
	wantCWD, err := os.Getwd()
	if err != nil {
		t.Fatal(err)
	}
	varGet := glj.Var("clojure.core", "var-get")
	if got := fmt.Sprint(varGet.Invoke(glj.Var("yamlscript.global", "CWD"))); got != wantCWD {
		t.Fatalf("runtime CWD: got %q, want %q", got, wantCWD)
	}
	if got := fmt.Sprint(varGet.Invoke(glj.Var("yamlscript.global", "RUN"))); got == "{}" {
		t.Fatal("runtime RUN was not initialized")
	}

	if got := fmt.Sprint(glj.Var("yamlscript.std", "len").Invoke("hello")); got != "5" {
		t.Fatalf("len: got %q, want 5", got)
	}
	shortUse := lang.NewList(lang.NewSymbol("json"))
	normalized := glj.Var("yamlscript.ys", "normalize-use-forms").Invoke(shortUse)
	if got := fmt.Sprint(normalized); got != "((ys.json :as json))" {
		t.Fatalf("short use: got %q, want %q", got, "((ys.json :as json))")
	}
	glj.Var("yamlscript.std", "say").Invoke()

	dir := filepath.Join(t.TempDir(), "nested", "directory")
	glj.Var("yamlscript.fs", "mkdir-p").Invoke(dir)
	if got := glj.Var("yamlscript.fs", "exists?").Invoke(dir); got != true {
		t.Fatalf("filesystem backend did not create %s: %v", dir, got)
	}

	process := glj.Var("babashka.process", "sh").Invoke("printf", "hello")
	if got := fmt.Sprint(mapValue(process, "out")); got != "hello" {
		t.Fatalf("process stdout: got %q, want hello", got)
	}
	if got := fmt.Sprint(mapValue(process, "exit")); got != "0" {
		t.Fatalf("process exit: got %q, want 0", got)
	}

	data := lang.NewMap(lang.NewKeyword("answer"), int64(42))
	if got := fmt.Sprint(glj.Var("clojure.data.json", "write-str").Invoke(data)); got != `{"answer":42}` {
		t.Fatalf("json encoding: got %q", got)
	}

	yamlData := glj.Var("yamlscript.yaml", "load").Invoke(
		"first: 1\nsecond:\n  - true\n  - null\n" +
			"third: this long scalar must remain on one physical line " +
			"even when it is longer than eighty characters\n",
	)
	if got := fmt.Sprint(
		glj.Var("clojure.core", "get").Invoke(yamlData, "first"),
	); got != "1" {
		t.Fatalf("yaml first value: got %q, want 1", got)
	}
	gotYAML := fmt.Sprint(glj.Var("yamlscript.yaml", "dump").Invoke(yamlData))
	if gotYAML != "first: 1\nsecond:\n- true\n- null\n"+
		"third: this long scalar must remain on one physical line "+
		"even when it is longer than eighty characters\n" {
		t.Fatalf("yaml encoding: got %q", gotYAML)
	}

	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		_, _ = w.Write([]byte("hello over http"))
	}))
	defer server.Close()
	response := glj.Var("babashka.http-client", "get").Invoke(server.URL)
	if got := fmt.Sprint(mapValue(response, "status")); got != "200" {
		t.Fatalf("http status: got %q, want 200", got)
	}
	if got := fmt.Sprint(mapValue(response, "body")); got != "hello over http" {
		t.Fatalf("http body: got %q", got)
	}
}

func TestLayers(t *testing.T) {
	Load()
	if want := len(Majors) - 1; APIVersion != want {
		t.Fatalf("APIVersion %d does not match Majors %v", APIVersion, Majors)
	}
	varGet := glj.Var("clojure.core", "var-get")
	for _, major := range Majors {
		umbrella := fmt.Sprintf("ys.v%d", major)
		t.Run(umbrella, func(t *testing.T) {
			target := lang.FindOrCreateNamespace(
				lang.NewSymbol("ys-glj.layer-test-" + umbrella),
			)
			bindings := lang.NewMap(glj.Var("clojure.core", "*ns*"), target)
			glj.Var("clojure.core", "push-thread-bindings").Invoke(bindings)
			defer glj.Var("clojure.core", "pop-thread-bindings").Invoke()
			glj.Var(umbrella, "init").Invoke()

			version := fmt.Sprint(varGet.Invoke(glj.Var(umbrella, "VERSION")))
			if prefix := fmt.Sprintf("%d.", major); len(version) < 2 ||
				version[:2] != prefix {
				t.Fatalf("%s/VERSION %q is not a v%d version", umbrella, version, major)
			}
			referred, _ := target.GetMapping(lang.NewSymbol("VERSION")).(*lang.Var)
			if referred == nil || fmt.Sprint(referred.Deref()) != version {
				t.Fatalf("VERSION was not referred by %s/init", umbrella)
			}

			std := umbrella + ".std"
			if got := fmt.Sprint(glj.Var(std, "len").Invoke("hello")); got != "5" {
				t.Fatalf("%s/len: got %q, want 5", std, got)
			}
			each, _ := glj.Var(std, "each").(*lang.Var)
			if each == nil || !each.IsMacro() {
				t.Fatalf("%s/each is not a macro", std)
			}
			fs := umbrella + ".fs"
			if got := glj.Var(fs, "exists?").Invoke(t.TempDir()); got != true {
				t.Fatalf("%s/exists? did not see the temp dir", fs)
			}
		})
	}
}
