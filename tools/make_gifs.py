#!/usr/bin/env python3
"""Gera assets/demo.gif e assets/print.png do ARA 334.

Os dados vêm do próprio programa: `bin/ara334 demo`. O terminal é
simulado com PIL e o texto é a saída REAL do programa.
Rode na raiz do projeto: python3 tools/make_gifs.py
"""
import subprocess
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

RAIZ = Path(__file__).resolve().parent.parent
BIN = RAIZ / "bin" / "ara334"

LARGURA = 820
ALTURA = 560
FUNDO = (11, 15, 20)
BARRA = (26, 82, 118)
COR_TEXTO = (224, 224, 224)
COR_TITULO = (127, 179, 213)
COR_SECAO = (88, 214, 141)
COR_PROMPT = (241, 196, 15)
FONTE = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
FONTE_NEGRITO = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono-Bold.ttf"
TAMANHO = 12
ALTURA_LINHA = 15


def roda_demo():
    out = subprocess.run(
        [str(BIN), "demo"], capture_output=True, text=True,
        cwd=RAIZ, check=True,
    )
    return out.stdout.splitlines()


def desenha_terminal(linhas):
    img = Image.new("RGB", (LARGURA, ALTURA), FUNDO)
    d = ImageDraw.Draw(img)
    d.rectangle([0, 0, LARGURA, 32], fill=BARRA)
    for i, cor in enumerate([(231, 76, 60), (241, 196, 15), (39, 174, 96)]):
        x = 16 + i * 22
        d.ellipse([x, 10, x + 12, 22], fill=cor)
    fonte_barra = ImageFont.truetype(FONTE_NEGRITO, 13)
    d.text((90, 8), "ara334 — demo", font=fonte_barra, fill=(255, 255, 255))
    fonte = ImageFont.truetype(FONTE, TAMANHO)
    fonte_b = ImageFont.truetype(FONTE_NEGRITO, TAMANHO)
    d.text((16, 42), "$ ./bin/ara334 demo", font=fonte_b, fill=COR_PROMPT)
    y = 42 + ALTURA_LINHA
    for i, linha in enumerate(linhas):
        if i == 0:
            f, cor = fonte_b, COR_TITULO
        elif i == 1:
            f, cor = fonte, COR_TITULO
        elif linha.startswith("=="):
            f, cor = fonte_b, COR_SECAO
        else:
            f, cor = fonte, COR_TEXTO
        d.text((16, y), linha, font=f, fill=cor)
        y += ALTURA_LINHA
    return img


def main():
    linhas = roda_demo()
    assert len(linhas) == 32, f"esperava 32 linhas, vieram {len(linhas)}"
    total = len(linhas)
    quadros = []
    for k in range(8):
        fim = max(1, total * (k + 1) // 8)
        quadros.append(desenha_terminal(linhas[:fim]))
    quadros[0].save(
        RAIZ / "assets" / "demo.gif",
        save_all=True,
        append_images=quadros[1:],
        duration=500,
        loop=0,
    )
    desenha_terminal(linhas).save(RAIZ / "assets" / "print.png")
    print("assets/print.png e assets/demo.gif gerados")


if __name__ == "__main__":
    sys.exit(main())
