"""Generador unificado de codigos QR estilizados para CIREN.

Genera un QR desde una URL con estilos configurables de modulos (cuadrado,
continuo, puntos), ojos (cuadrado, circulo, leaf), logo central (zona
cuadrada o circular, tamano de ojo o maximo), colores y marco decorativo
opcional (cuadrado, redondeado, con texto inferior o con texto perimetral
en las cuatro caras).

usage: qrcode_final.py [-h] [--url URL] [--salida SALIDA] [--logo LOGO] [--forma-logo {cuadrado,circulo}]
                       [--color COLOR] [--fondo FONDO] [--modulos {cuadrado,continuo,puntos}]
                       [--ojos {cuadrado,circulo,leaf}] [--marco {cuadrado,redondeado,texto,perimetral}]
                       [--box-size BOX_SIZE] [--border BORDER] [--logo-max {0,1}] [--texto-marco TEXTO_MARCO]
                       [--tamano-texto TAMANO_TEXTO]

Uso desde la terminal:
    uv run python src/qrcode_final.py
    uv run python src/qrcode_final.py --ojos leaf --modulos puntos --marco texto
    uv run python src/qrcode_final.py --url https://ejemplo.cl --logo none
"""

import argparse
import math
from pathlib import Path

import qrcode
from PIL import Image, ImageDraw, ImageFont, ImageOps

URL_DEFECTO = "https://www.google.cl"
RUTA_SALIDA_DEFECTO = "out/qr.png"
LOGO_DEFECTO = "logo/ML.png"
COLOR_DEFECTO = "#006400"  # verde oscuro
FONDO_DEFECTO = "white"

FORMAS_MODULOS = ("cuadrado", "continuo", "puntos")
ESTILOS_OJOS = ("cuadrado", "circulo", "leaf")
FORMAS_LOGO = ("cuadrado", "circulo")
FORMAS_MARCO = ("cuadrado", "redondeado", "texto", "perimetral")

BOX_SIZE = 10
BORDER = 4
SUPERSAMPLE = 4
DIAMETRO_PUNTO = 0.85  # diametro del punto como fraccion del modulo
# Radio de esquina como fraccion de cada capa del ojo. Con 0.45 el patron de
# posicion deja de detectarse cuando los modulos son "puntos"; 0.4 decodifica
# en todas las combinaciones.
RADIO_LEAF = 0.4

OJO_MODULOS = 7  # lado del patron de posicion (y de la zona minima del logo)
# Fraccion del lado del QR usada como zona del logo cuando logo_max=1.
# Validado empiricamente (QR version 3, 29 modulos): con 11 modulos de zona
# (14% del area) decodifican todas las combinaciones de estilo; con 13
# modulos (20%) la zona cuadrada deja de leerse. 0.4 * 29 = 11.
FACTOR_LOGO_MAX = 0.4
MARGEN_MARCO_PX = 20
RADIO_ESQUINA_PX = 24
GROSOR_MARCO_PX = 10
TEXTO_MARCO = "CIREN"
PADDING_TEXTO_PX = 14

# corners=(sup-izq, sup-der, inf-der, inf-izq); True = redondeada, False = punta.
# Las puntas afiladas de cada ojo leaf apuntan hacia el centro del QR.
_CORNERS_LEAF = {
    "tl_br": (False, True, False, True),
    "tr_bl": (True, False, True, False),
}

# (tamano en modulos, offset en modulos desde la esquina del ojo, usa color).
_CAPAS_OJO = ((7, 0, True), (5, 1, False), (3, 2, True))


def _zonas_ojos(n: int) -> list[tuple[int, int, str]]:
    """Devuelve (fila0, col0, variante leaf) del bloque 7x7 de cada ojo."""
    return [
        (0, 0, "tl_br"),
        (0, n - OJO_MODULOS, "tr_bl"),
        (n - OJO_MODULOS, 0, "tr_bl"),
    ]


def _en_zona_ojo(fila: int, col: int, zonas: list[tuple[int, int, str]]) -> bool:
    return any(
        fila0 <= fila < fila0 + OJO_MODULOS and col0 <= col < col0 + OJO_MODULOS
        for fila0, col0, _ in zonas
    )


def _dibujar_modulo(
    draw: ImageDraw.ImageDraw,
    x0: int,
    y0: int,
    box: int,
    forma: str,
    color: str,
    vecino_der: bool,
    vecino_abj: bool,
) -> None:
    """Dibuja un modulo activo segun la forma elegida.

    Para "continuo" une el modulo con sus vecinos activos derecho e inferior
    mediante rectangulos entre centros, formando barras redondeadas.
    """
    if forma == "cuadrado":
        draw.rectangle([x0, y0, x0 + box, y0 + box], fill=color)
    elif forma == "puntos":
        margen = round((1 - DIAMETRO_PUNTO) * box / 2)
        draw.ellipse(
            [x0 + margen, y0 + margen, x0 + box - margen, y0 + box - margen],
            fill=color,
        )
    else:  # continuo
        draw.ellipse([x0, y0, x0 + box, y0 + box], fill=color)
        if vecino_der:
            draw.rectangle(
                [x0 + box // 2, y0, x0 + box + box // 2, y0 + box], fill=color
            )
        if vecino_abj:
            draw.rectangle(
                [x0, y0 + box // 2, x0 + box, y0 + box + box // 2], fill=color
            )


def _dibujar_ojo(
    draw: ImageDraw.ImageDraw,
    x0: int,
    y0: int,
    box: int,
    estilo: str,
    variante: str,
    color: str,
    fondo: str,
) -> None:
    """Dibuja las 3 capas concentricas del patron de posicion.

    x0, y0: esquina superior izquierda (en pixeles) del bloque 7x7 del ojo.
    """
    for tamano, offset, usa_color in _CAPAS_OJO:
        caja = [
            x0 + offset * box,
            y0 + offset * box,
            x0 + (offset + tamano) * box,
            y0 + (offset + tamano) * box,
        ]
        relleno = color if usa_color else fondo
        if estilo == "cuadrado":
            draw.rectangle(caja, fill=relleno)
        elif estilo == "circulo":
            draw.ellipse(caja, fill=relleno)
        else:  # leaf
            draw.rounded_rectangle(
                caja,
                radius=RADIO_LEAF * tamano * box,
                corners=_CORNERS_LEAF[variante],
                fill=relleno,
            )


def _zona_logo_modulos(n: int, logo_max: int) -> int:
    """Lado de la zona del logo en modulos.

    logo_max=0: igual al tamano del ojo (7 modulos).
    logo_max=1: el mayor impar <= n * FACTOR_LOGO_MAX, sin bajar del ojo.
    Impar para que la zona quede alineada y centrada en la grilla de modulos
    (n siempre es impar).
    """
    if logo_max == 0:
        return OJO_MODULOS
    zona = int(n * FACTOR_LOGO_MAX)
    if zona % 2 == 0:
        zona -= 1
    return max(OJO_MODULOS, zona)


def _limpiar_zona_logo(
    draw: ImageDraw.ImageDraw,
    lado: int,
    forma: str,
    box: int,
    fondo: str,
    zona_modulos: int,
) -> None:
    """Limpia la zona central donde ira el logo."""
    mitad_zona = zona_modulos * box // 2
    centro = lado // 2
    caja = [
        centro - mitad_zona,
        centro - mitad_zona,
        centro + mitad_zona,
        centro + mitad_zona,
    ]
    if forma == "cuadrado":
        draw.rectangle(caja, fill=fondo)
    else:  # circulo inscrito en la zona cuadrada
        draw.ellipse(caja, fill=fondo)


def _pegar_logo(
    imagen: Image.Image,
    ruta_logo: str,
    forma: str,
    box_size: int,
    zona_modulos: int,
) -> None:
    """Pega el logo centrado dentro de la zona limpia, conservando su alfa."""
    logo = Image.open(ruta_logo).convert("RGBA")
    lado_zona = zona_modulos * box_size
    if forma == "cuadrado":
        lado_logo = lado_zona
    else:  # cuadrado inscrito en el circulo, para que el logo no se recorte
        lado_logo = int(lado_zona / math.sqrt(2))
    logo = ImageOps.contain(logo, (lado_logo, lado_logo))
    cx, cy = imagen.size[0] // 2, imagen.size[1] // 2
    posicion = (cx - logo.size[0] // 2, cy - logo.size[1] // 2)
    imagen.paste(logo, posicion, logo)


def _renderizar_qr(
    qr: qrcode.QRCode,
    modulos: str,
    ojos: str,
    color: str,
    fondo: str,
    box_size: int,
    border: int,
    forma_logo: str | None,
    zona_logo: int,
) -> Image.Image:
    """Renderiza la matriz del QR con supersampling y la reduce con LANCZOS."""
    n = qr.modules_count
    matriz = qr.modules
    box_ss = box_size * SUPERSAMPLE
    border_ss = border * box_ss
    lado_ss = n * box_ss + 2 * border_ss

    imagen = Image.new("RGB", (lado_ss, lado_ss), fondo)
    draw = ImageDraw.Draw(imagen)
    zonas = _zonas_ojos(n)

    for fila in range(n):
        for col in range(n):
            if not matriz[fila][col] or _en_zona_ojo(fila, col, zonas):
                continue
            x0 = border_ss + col * box_ss
            y0 = border_ss + fila * box_ss
            vecino_der = (
                col + 1 < n
                and matriz[fila][col + 1]
                and not _en_zona_ojo(fila, col + 1, zonas)
            )
            vecino_abj = (
                fila + 1 < n
                and matriz[fila + 1][col]
                and not _en_zona_ojo(fila + 1, col, zonas)
            )
            _dibujar_modulo(
                draw, x0, y0, box_ss, modulos, color, vecino_der, vecino_abj
            )

    for fila0, col0, variante in zonas:
        x0 = border_ss + col0 * box_ss
        y0 = border_ss + fila0 * box_ss
        _dibujar_ojo(draw, x0, y0, box_ss, ojos, variante, color, fondo)

    if forma_logo is not None:
        _limpiar_zona_logo(draw, lado_ss, forma_logo, box_ss, fondo, zona_logo)

    lado = lado_ss // SUPERSAMPLE
    return imagen.resize((lado, lado), Image.Resampling.LANCZOS)


def _lado_cuadrado(keep_out: int, grosor: int) -> int:
    """Lado del lienzo para marco 'cuadrado' (marco a ras del lienzo)."""
    return keep_out + 2 * grosor


def _lado_redondeado(keep_out: int, grosor: int) -> int:
    """Lado del lienzo para marco 'redondeado'.

    Cerca de una esquina redondeada el borde interior del trazo se hunde hacia
    el centro mas que en una esquina recta cuando el radio supera el grosor.
    Se agrega el padding extra necesario (medido en la diagonal, donde el
    efecto es maximo) para que ese hundimiento nunca invada keep_out.
    """
    base = _lado_cuadrado(keep_out, grosor)
    exceso_radio = max(0, RADIO_ESQUINA_PX - grosor)
    extra = math.ceil(exceso_radio * (1 + 1 / math.sqrt(2))) + 1
    return base + 2 * extra


def _cargar_fuente(tamano: int) -> ImageFont.FreeTypeFont:
    for nombre in ("arialbd.ttf", "arial.ttf", "DejaVuSans-Bold.ttf"):
        try:
            return ImageFont.truetype(nombre, tamano)
        except OSError:
            continue
    return ImageFont.load_default(tamano)


def _dibujar_texto_marco(
    draw: ImageDraw.ImageDraw,
    lado: int,
    pad: int,
    grosor: int,
    texto: str,
    fuente: ImageFont.FreeTypeFont,
    color: str,
    fondo: str,
) -> None:
    """Interrumpe la linea inferior del marco y centra el texto en el hueco."""
    cx = lado // 2
    cy = lado - 1 - pad - grosor // 2  # centro del trazo inferior
    caja_texto = draw.textbbox((cx, cy), texto, font=fuente, anchor="mm")
    hueco = [
        caja_texto[0] - PADDING_TEXTO_PX,
        min(lado - 1 - pad - grosor, caja_texto[1]),
        caja_texto[2] + PADDING_TEXTO_PX,
        lado - 1,
    ]
    draw.rectangle(hueco, fill=fondo)
    draw.text((cx, cy), texto, font=fuente, fill=color, anchor="mm")


def _aplicar_marco_perimetral(
    qr_img: Image.Image,
    texto: str,
    fuente: ImageFont.FreeTypeFont,
    color: str,
    fondo: str,
) -> Image.Image:
    """Rodea el QR con bandas de texto repetido en las cuatro caras.

    El texto se repite las veces que quepa a lo largo de cada cara (al menos
    una vez por cara) y las esquinas quedan libres, replicando el marco
    perimetral de qrcode_todo.py. La quiet zone ya viene incluida en qr_img.
    """
    lado_qr = qr_img.size[0]
    frase = f"{texto.strip()}   "
    caja = fuente.getbbox(frase)
    ancho_frase = caja[2] - caja[0]
    alto_texto = caja[3]
    banda = alto_texto + 2 * PADDING_TEXTO_PX
    lado = lado_qr + 2 * banda

    veces = max(1, lado_qr // max(1, ancho_frase))
    cadena = frase * veces
    x_texto = (lado_qr - ancho_frase * veces) // 2

    carril = Image.new("RGBA", (lado_qr, banda), (0, 0, 0, 0))
    ImageDraw.Draw(carril).text(
        (x_texto, banda // 2), cadena, font=fuente, fill=color, anchor="lm"
    )

    canvas = Image.new("RGB", (lado, lado), fondo)
    canvas.paste(qr_img, (banda, banda))
    canvas.paste(carril, (banda, 0), carril)
    carril_inferior = carril.rotate(180)
    canvas.paste(carril_inferior, (banda, lado - banda), carril_inferior)
    carril_izquierdo = carril.rotate(90, expand=True)
    canvas.paste(carril_izquierdo, (0, banda), carril_izquierdo)
    carril_derecho = carril.rotate(270, expand=True)
    canvas.paste(carril_derecho, (lado - banda, banda), carril_derecho)
    return canvas


def _aplicar_marco(
    qr_img: Image.Image,
    marco: str,
    color: str,
    fondo: str,
    grosor: int,
    texto: str,
    tamano_texto: int | None,
) -> Image.Image:
    """Envuelve la imagen del QR en un marco decorativo fuera de su quiet zone."""
    lado_qr = qr_img.size[0]

    if marco == "perimetral":
        tamano = tamano_texto or max(16, round(lado_qr * 0.05))
        return _aplicar_marco_perimetral(
            qr_img, texto, _cargar_fuente(tamano), color, fondo
        )

    keep_out = lado_qr + 2 * MARGEN_MARCO_PX
    pad_texto = 0
    fuente = None
    if marco == "cuadrado":
        lado = _lado_cuadrado(keep_out, grosor)
    elif marco == "redondeado":
        lado = _lado_redondeado(keep_out, grosor)
    else:  # texto: marco redondeado con espacio extra para el texto inferior
        fuente = _cargar_fuente(tamano_texto or max(24, round(keep_out * 0.09)))
        caja = fuente.getbbox(texto)
        alto_texto = caja[3] - caja[1]
        pad_texto = max(0, (alto_texto - grosor) // 2 + 2)
        lado = _lado_redondeado(keep_out, grosor) + 2 * pad_texto

    canvas = Image.new("RGB", (lado, lado), fondo)
    draw = ImageDraw.Draw(canvas)
    caja_marco = [pad_texto, pad_texto, lado - 1 - pad_texto, lado - 1 - pad_texto]
    if marco == "cuadrado":
        draw.rectangle(caja_marco, outline=color, width=grosor)
    else:
        radio = min(RADIO_ESQUINA_PX, (lado - 2 * pad_texto) // 2 - 1)
        draw.rounded_rectangle(caja_marco, radius=radio, outline=color, width=grosor)

    if marco == "texto":
        _dibujar_texto_marco(draw, lado, pad_texto, grosor, texto, fuente, color, fondo)

    posicion = ((lado - lado_qr) // 2, (lado - lado_qr) // 2)
    canvas.paste(qr_img, posicion)
    return canvas


def generar_qr(
    url: str = URL_DEFECTO,
    ruta_salida: str = RUTA_SALIDA_DEFECTO,
    logo: str | None = LOGO_DEFECTO,
    forma_logo: str = "cuadrado",
    color: str = COLOR_DEFECTO,
    fondo: str = FONDO_DEFECTO,
    modulos: str = "cuadrado",
    ojos: str = "cuadrado",
    marco: str | None = None,
    box_size: int = BOX_SIZE,
    border: int = BORDER,
    grosor_marco: int = GROSOR_MARCO_PX,
    logo_max: int = 0,
    texto_marco: str = TEXTO_MARCO,
    tamano_texto: int | None = None,
) -> str:
    """Genera un QR estilizado y lo guarda como PNG.

    Args:
      url: Texto o URL a codificar.
      ruta_salida: Ruta del archivo PNG de salida (se crean las carpetas).
      logo: Ruta de la imagen del logo central, o None para omitirlo.
      forma_logo: Forma de la zona del logo, una de FORMAS_LOGO. "cuadrado"
        ocupa la zona completa; "circulo" es el circulo inscrito en ella.
      color: Color de los modulos, ojos y marco.
      fondo: Color de fondo.
      modulos: Forma de los modulos de datos, una de FORMAS_MODULOS.
      ojos: Estilo de los patrones de posicion, una de ESTILOS_OJOS.
      marco: Marco decorativo opcional. None (sin marco) o una de FORMAS_MARCO.
      box_size: Tamano en pixeles de cada modulo.
      border: Ancho de la quiet zone en modulos.
      grosor_marco: Grosor de la linea del marco en pixeles.
      logo_max: Tamano de la zona del logo, binario. 0 = igual al tamano del
        ojo (7 modulos); 1 = el maximo validado sin perdida de lectura.
      texto_marco: Texto de los marcos "texto" y "perimetral".
      tamano_texto: Tamano de fuente en pixeles para el texto del marco.
        None calcula un tamano proporcional al QR.

    Returns:
      La ruta del archivo generado.
    """
    if modulos not in FORMAS_MODULOS:
        raise ValueError(f"modulos debe ser uno de {FORMAS_MODULOS}: {modulos!r}")
    if ojos not in ESTILOS_OJOS:
        raise ValueError(f"ojos debe ser uno de {ESTILOS_OJOS}: {ojos!r}")
    if forma_logo not in FORMAS_LOGO:
        raise ValueError(f"forma_logo debe ser uno de {FORMAS_LOGO}: {forma_logo!r}")
    if marco is not None and marco not in FORMAS_MARCO:
        raise ValueError(f"marco debe ser None o uno de {FORMAS_MARCO}: {marco!r}")
    if grosor_marco <= 0:
        raise ValueError(f"grosor_marco debe ser > 0: {grosor_marco}")
    if logo_max not in (0, 1):
        raise ValueError(f"logo_max debe ser 0 o 1: {logo_max!r}")
    if tamano_texto is not None and tamano_texto <= 0:
        raise ValueError(f"tamano_texto debe ser > 0: {tamano_texto}")

    qr = qrcode.QRCode(
        error_correction=qrcode.constants.ERROR_CORRECT_H,
        box_size=box_size,
        border=border,
    )
    qr.add_data(url)
    qr.make(fit=True)

    zona_logo = _zona_logo_modulos(qr.modules_count, logo_max)
    imagen = _renderizar_qr(
        qr,
        modulos,
        ojos,
        color,
        fondo,
        box_size,
        border,
        forma_logo if logo is not None else None,
        zona_logo,
    )
    if logo is not None:
        _pegar_logo(imagen, logo, forma_logo, box_size, zona_logo)
    if marco is not None:
        imagen = _aplicar_marco(
            imagen, marco, color, fondo, grosor_marco, texto_marco, tamano_texto
        )

    Path(ruta_salida).parent.mkdir(parents=True, exist_ok=True)
    imagen.save(ruta_salida)
    return ruta_salida


def _parsear_argumentos() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Genera un codigo QR estilizado con logo y marco opcionales."
    )
    parser.add_argument("--url", default=URL_DEFECTO, help="URL a codificar")
    parser.add_argument(
        "--salida", default=RUTA_SALIDA_DEFECTO, help="Ruta del PNG de salida"
    )
    parser.add_argument(
        "--logo",
        default=LOGO_DEFECTO,
        help="Ruta del logo central; use 'none' para omitirlo",
    )
    parser.add_argument(
        "--forma-logo",
        choices=FORMAS_LOGO,
        default="cuadrado",
        help="Forma de la zona del logo",
    )
    parser.add_argument("--color", default=COLOR_DEFECTO, help="Color del codigo")
    parser.add_argument("--fondo", default=FONDO_DEFECTO, help="Color de fondo")
    parser.add_argument(
        "--modulos",
        choices=FORMAS_MODULOS,
        default="cuadrado",
        help="Forma de los modulos de datos",
    )
    parser.add_argument(
        "--ojos",
        choices=ESTILOS_OJOS,
        default="cuadrado",
        help="Estilo de los patrones de posicion",
    )
    parser.add_argument(
        "--marco",
        choices=FORMAS_MARCO,
        default=None,
        help="Marco decorativo; sin este flag no se dibuja",
    )
    parser.add_argument(
        "--box-size", type=int, default=BOX_SIZE, help="Pixeles por modulo"
    )
    parser.add_argument(
        "--border", type=int, default=BORDER, help="Quiet zone en modulos"
    )
    parser.add_argument(
        "--logo-max",
        type=int,
        choices=(0, 1),
        default=0,
        help="Zona del logo: 0 = tamano del ojo, 1 = maxima",
    )
    parser.add_argument(
        "--texto-marco",
        default=TEXTO_MARCO,
        help="Texto de los marcos 'texto' y 'perimetral'",
    )
    parser.add_argument(
        "--tamano-texto",
        type=int,
        default=None,
        help="Tamano de fuente del texto del marco (auto si se omite)",
    )
    return parser.parse_args()


def main() -> None:
    args = _parsear_argumentos()
    logo = None if args.logo.lower() == "none" else args.logo
    ruta = generar_qr(
        # url="http://praderalosrios.ciren.cl/",  # args.url,
        url="https://teams.microsoft.com/l/message/48:notes/1783527087500?context=%7B%22contextType%22%3A%22chat%22%2C%22oid%22%3A%228%3Aorgid%3Afd6506cd-f21f-44cb-b423-d0ddc7e41677%22%7D",
        ruta_salida=args.salida,
        logo="logo/ML.png",  # logo,
        forma_logo="circulo",  # args.forma_logo,
        color="#000000",  # args.color,
        fondo="#FFFFFF",  # args.fondo,
        modulos="puntos",  # args.modulos,
        ojos="circulo",  # args.ojos,
        marco=None,  # args.marco,
        box_size=args.box_size,
        border=args.border,
        logo_max=1,  # args.logo_max,
        texto_marco="perimetral",  # args.texto_marco,
        tamano_texto=12,  # args.tamano_texto,
    )
    print(f"QR generado: {ruta}")


if __name__ == "__main__":
    main()
