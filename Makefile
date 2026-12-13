DOTNET ?= dotnet
export DOTNET_CLI_TELEMETRY_OPTOUT=1
export DOTNET_NOLOGO=1
export DOTNET_SKIP_FIRST_TIME_EXPERIENCE=1

.PHONY: build test demo grafico clean

build:
	$(DOTNET) build src/ara348.fsproj -c Release -o build --nologo -v q

test: build
	$(DOTNET) build tests/testes.fsproj -c Release -o build/testes --nologo -v q
	$(DOTNET) build/testes/testes.dll

demo: build
	./bin/ara348 demo

grafico:
	$(DOTNET) build tools/gerar_svg.fsproj -c Release -o build/gerar_svg --nologo -v q
	$(DOTNET) build/gerar_svg/gerar_svg.dll

clean:
	rm -rf build src/bin src/obj tests/bin tests/obj tools/bin tools/obj
