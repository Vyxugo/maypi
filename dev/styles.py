# Joins the examples of the nine styles for the README. python dev/styles.py
from PIL import Image, ImageDraw, ImageFont
n = ["cascade", "sites", "relief", "landcover", "terrain", "plot", "inset", "simple", "sheet"]
W, G, B = 640, 26, 46
f = ImageFont.truetype("arialbd.ttf", 26)
im = [Image.open(f"inst/app/www/styles/{k}.jpg").convert("RGB") for k in n]
im = [i.resize((W, round(i.height * W / i.width)), Image.LANCZOS) for i in im]
rows = [im[i:i + 3] for i in range(0, 9, 3)]
h = [max(i.height for i in r) for r in rows]
c = Image.new("RGB", (3 * W + 4 * G, sum(h) + 3 * (B + G) + G), "#F2EFE6"); d = ImageDraw.Draw(c); y = G
for r, row in enumerate(rows):
    for j, i in enumerate(row):
        x = G + j * (W + G); d.text((x, y), n[3 * r + j], font=f, fill="#211F1C"); c.paste(i, (x, y + B))
    y += h[r] + B + G
c.save("man/figures/styles.jpg", quality=85); print(c.size)
