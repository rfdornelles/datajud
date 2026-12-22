"""Atualiza somente as duas primeiras linhas da chave pelo GitHub Contents."""
import base64
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import re
import subprocess


def gh(*args, payload=None):
    return subprocess.run(
        ["gh", *args], check=True, capture_output=True, text=True,
        input=json.dumps(payload) if payload else None
    ).stdout.strip()


def alterar(conteudo, chave, data):
    if not re.fullmatch(r"[A-Za-z0-9_+/-]{20,}={0,2}", chave):
        raise ValueError("Formato de chave inesperado")
    linhas = conteudo.splitlines(keepends=True)
    if not (linhas[0].startswith("# Chave pública do CNJ ") and
            linhas[1].startswith("DATAJUD_CHAVE_PUBLICA_ATUAL <- ")):
        raise ValueError("A estrutura do arquivo mudou")
    linhas[:2] = [f"# Chave pública do CNJ validada em {data}.\n",
                  f'DATAJUD_CHAVE_PUBLICA_ATUAL <- "{chave}"\n']
    return "".join(linhas)


def main():
    repo = os.environ["GITHUB_REPOSITORY"]
    chave = os.environ["NOVA_CHAVE"]
    branch = "automacao/atualizar-chave-datajud"
    caminho = "R/login.R"
    api = f"repos/{repo}"
    sha = os.environ["GITHUB_SHA"]
    if gh("api", f"{api}/commits/main", "--jq", ".sha") != sha:
        raise RuntimeError("A main mudou. Repita a verificação.")
    refs = json.loads(gh("api", f"{api}/git/matching-refs/heads/{branch}"))
    if not any(r["ref"] == f"refs/heads/{branch}" for r in refs):
        gh("api", f"{api}/git/refs", "--input", "-",
           payload={"ref": f"refs/heads/{branch}", "sha": sha})
    arquivo = f"{api}/contents/{caminho}"
    remoto = json.loads(gh("api", f"{arquivo}?ref={branch}"))
    anterior = base64.b64decode(remoto["content"]).decode()
    original = Path(caminho).read_text(encoding="utf-8")
    data = datetime.now(timezone.utc).strftime("%d/%m/%Y")
    novo = alterar(original, chave, data)
    if alterar(anterior, chave, data) != novo:
        raise RuntimeError("Branch divergente. Revise o PR antes de prosseguir.")
    titulo = "Atualiza a chave pública validada do CNJ"
    if anterior.splitlines()[1] != novo.splitlines()[1]:
        gh("api", "--method", "PUT", arquivo, "--input", "-", payload={
            "branch": branch, "sha": remoto["sha"], "message": titulo,
            "content": base64.b64encode(novo.encode()).decode()
        })
    if not gh("pr", "list", "--base", "main", "--head", branch, "--json", "number",
              "--jq", ".[].number"):
        print(gh("pr", "create", "--head", branch, "--base", "main", "--title", titulo,
                 "--body", "F6-I04. Chave obtida na Wiki e testada com size = 0. "
                 "Revise as duas linhas e autorize os checks antes do merge manual."))


if __name__ == "__main__":
    main()
