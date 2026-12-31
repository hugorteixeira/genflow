"""Interactive Linux installer. Read encrypted input on stdin and prompts on /dev/tty."""
import getpass
import json
import os
from pathlib import Path
import subprocess
import sys
import warnings


def transfer(path, **request):
    script = Path(__file__).resolve().with_name("credential-transfer.R")
    try:
        result = subprocess.run(
            ["/usr/bin/Rscript", "--vanilla", str(script), path],
            input=json.dumps(request, ensure_ascii=False).encode(),
            env={**os.environ, "R_LIBS": str(script.parents[2])},
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, timeout=45, check=True,
        )
        response = json.loads(result.stdout)
    except (OSError, ValueError, subprocess.SubprocessError):
        raise SystemExit("Falha ao executar o Genflow.") from None
    if "error" in response:
        raise SystemExit({
            "invalid": "Senha ou arquivo inválido.",
            "conflict": "As credenciais mudaram. Confira a seleção novamente.",
        }.get(response["error"], "Falha ao acessar as credenciais. Confira as permissões."))
    return response


def main(path):
    os.umask(0o077)
    raw = sys.stdin.buffer.read(262147)
    if len(raw) > 262146 or not raw.isascii() or not raw.startswith(b"GFCR1."):
        raise SystemExit("Escolha um arquivo .gfcred válido.")
    warnings.simplefilter("error", getpass.GetPassWarning)
    with open("/dev/tty", encoding="utf-8") as reader, open("/dev/tty", "w", encoding="utf-8", buffering=1) as tty:
        def ask(prompt):
            print(prompt, file=tty, end=" ", flush=True)
            return reader.readline().strip()

        secret = dict(archive=raw.decode().rstrip("\r\n"),
                      password=getpass.getpass("Senha do arquivo: ", stream=tty))
        info = transfer(path, action="preview", **secret)
        fields = info["fields"]
        for index, field in enumerate(fields, 1):
            status = "substituir" if field["exists"] else "nova"
            print(f"{index}. {field['provider']} · {field['env']} ({status})", file=tty)
        selection = ask("Números separados por espaço, 'novas', 'todas' ou Enter para cancelar:")
        if selection in ("todas", "novas"):
            chosen = [f for f in fields if selection == "todas" or not f["exists"]]
        else:
            choices = selection.split()
            if not all(n in {str(i + 1) for i in range(len(fields))} for n in choices):
                raise SystemExit("Seleção inválida.")
            chosen = [f for i, f in enumerate(fields, 1) if str(i) in choices]
        if not chosen:
            raise SystemExit("Nenhuma alteração.")
        replace = [f["env"] for f in chosen if f["exists"]]
        if replace:
            print("Substituir " + ", ".join(replace), file=tty)
        if ask(f"Importar {len(chosen)} campo(s)? Digite sim para confirmar.") != "sim":
            raise SystemExit("Cancelado.")
        result = transfer(path, action="import", revision=info["revision"],
                          selection=[f["env"] for f in chosen], overwrite=bool(replace), **secret)
        print(f"{result['imported']} campo(s) importado(s).")


if __name__ == "__main__":
    try:
        main(sys.argv[1])
    except (KeyboardInterrupt, EOFError, OSError, getpass.GetPassWarning):
        raise SystemExit("Use um terminal interativo para confirmar a importação.") from None
