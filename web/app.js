const API_URL = "http://localhost:3000";

let catalogoActual = [];
let pedidoActual = [];
let ultimaCotizacionValida = null;

function mostrarErrorConexion(err) {
  document.getElementById("panel-resultado").innerHTML = `
    <div class="resultado-box resultado-err">
      <strong>No se pudo conectar con el servidor Haskell (${API_URL})</strong>
      <p style="margin-top:6px;">Verifica que este corriendo <code>cabal run -- --web</code> en tu terminal. Detalle: ${err.message}</p>
    </div>
  `;
}

async function recargarCatalogo() {
  try {
    const res = await fetch(`${API_URL}/api/catalogo`);
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    catalogoActual = await res.json();
    renderCatalogo();
    renderPedido();
  } catch (err) {
    mostrarErrorConexion(err);
  }
}

function renderCatalogo() {
  const tbody = document.getElementById("tabla-catalogo");
  const select = document.getElementById("select-producto");
  const seleccionPrevia = select.value;

  tbody.innerHTML = catalogoActual.map(p => {
    let estadoHtml = '<span class="badge badge-ok">Disponible</span>';
    if (p.esRestringido) {
      estadoHtml = '<span class="badge badge-err">Restringido</span>';
    } else if (p.stockDisponible <= 0) {
      estadoHtml = '<span class="badge badge-warn">Sin stock</span>';
    }

    return `
      <tr>
        <td><strong>${p.prodId}</strong></td>
        <td>${p.prodNombre}</td>
        <td>${p.prodCategoria}</td>
        <td>${Number(p.pesoKg).toFixed(2)} kg / ${Number(p.volumenM3).toFixed(4)} m3</td>
        <td>$${Number(p.precioUnitario).toFixed(2)}</td>
        <td><strong>${p.stockDisponible}</strong></td>
        <td>${estadoHtml}</td>
      </tr>
    `;
  }).join("");

  select.innerHTML = catalogoActual.map(p =>
    `<option value="${p.prodId}">${p.prodId} - ${p.prodNombre} (Stock: ${p.stockDisponible})</option>`
  ).join("");

  if (seleccionPrevia && catalogoActual.some(p => p.prodId === seleccionPrevia)) {
    select.value = seleccionPrevia;
  }
}

function renderPedido() {
  const cont = document.getElementById("lista-pedido");
  if (pedidoActual.length === 0) {
    cont.innerHTML = '<span class="muted">Aun no hay productos en el pedido.</span>';
    return;
  }

  cont.innerHTML = pedidoActual.map((item, idx) => {
    const prod = catalogoActual.find(p => p.prodId === item.itemProdId);
    const nombre = prod ? prod.prodNombre : "ID desconocido";
    return `
      <div class="pedido-item">
        <span><strong>${item.itemProdId}</strong> (${nombre}) &times; <strong>${item.itemCantidad}</strong></span>
        <button type="button" class="btn-danger" onclick="quitarItem(${idx})">Quitar</button>
      </div>
    `;
  }).join("");
}

function agregarItem() {
  const itemProdId = document.getElementById("select-producto").value;
  const itemCantidad = parseInt(document.getElementById("input-cantidad").value, 10);
  if (!itemProdId || Number.isNaN(itemCantidad)) return;

  const existente = pedidoActual.find(i => i.itemProdId === itemProdId);
  if (existente) {
    existente.itemCantidad += itemCantidad;
  } else {
    pedidoActual.push({ itemProdId, itemCantidad });
  }
  ultimaCotizacionValida = null;
  document.getElementById("btn-despachar").disabled = true;
  renderPedido();
}

function quitarItem(idx) {
  pedidoActual.splice(idx, 1);
  ultimaCotizacionValida = null;
  document.getElementById("btn-despachar").disabled = true;
  renderPedido();
}

async function cotizarPedido() {
  const distancia = parseFloat(document.getElementById("input-distancia").value);
  const distanciaKm = Number.isNaN(distancia) || distancia < 0 ? 0 : distancia;
  const panel = document.getElementById("panel-resultado");
  const btnDespachar = document.getElementById("btn-despachar");

  try {
    const res = await fetch(`${API_URL}/api/cotizar`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ items: pedidoActual, distanciaKm })
    });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    const data = await res.json();

    if (!data.viable) {
      ultimaCotizacionValida = null;
      btnDespachar.disabled = true;
      panel.innerHTML = `
        <div class="resultado-box resultado-err">
          <strong>Pedido rechazado por el motor Haskell</strong>
          <div class="traza">${(data.trazas || []).join("\n")}</div>
        </div>
      `;
      return;
    }

    ultimaCotizacionValida = pedidoActual.map(item => ({ ...item }));
    btnDespachar.disabled = false;

    panel.innerHTML = `
      <div class="resultado-box resultado-ok">
        <strong>Opciones viables calculadas en Haskell (ordenadas por costo total)</strong>
        <table style="margin-top: 10px;">
          <thead>
            <tr>
              <th>Contenedor</th>
              <th>Peso total</th>
              <th>Volumen total</th>
              <th>Mercancía</th>
              <th>Envío</th>
              <th>Total</th>
            </tr>
          </thead>
          <tbody>
            ${data.cotizaciones.map((c, idx) => `
              <tr>
                <td><strong>${c.cotContenedor}</strong> ${idx === 0 ? '<span class="badge badge-ok">Mas económico</span>' : ''}</td>
                <td>${Number(c.cotPesoTotal).toFixed(2)} kg</td>
                <td>${Number(c.cotVolumenTotal).toFixed(4)} m3</td>
                <td>$${Number(c.cotCostoProductos).toFixed(2)}</td>
                <td>$${Number(c.cotCostoEnvio).toFixed(2)}</td>
                <td><strong>$${Number(c.cotCostoTotal).toFixed(2)}</strong></td>
              </tr>
            `).join("")}
          </tbody>
        </table>
        <div class="traza">${(data.trazas || []).join("\n")}</div>
      </div>
    `;
  } catch (err) {
    ultimaCotizacionValida = null;
    btnDespachar.disabled = true;
    mostrarErrorConexion(err);
  }
}

async function confirmarDespacho() {
  if (!ultimaCotizacionValida) return;

  try {
    const res = await fetch(`${API_URL}/api/despachar`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ items: ultimaCotizacionValida, distanciaKm: 0 })
    });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    catalogoActual = await res.json();

    pedidoActual = [];
    ultimaCotizacionValida = null;
    document.getElementById("btn-despachar").disabled = true;
    renderCatalogo();
    renderPedido();

    document.getElementById("panel-resultado").innerHTML = `
      <div class="resultado-box resultado-ok">
        <strong>Despacho confirmado en Haskell</strong>
        <p style="margin-top:6px;">El inventario se actualizo mediante <code>descontarStock</code> en el servidor.</p>
      </div>
    `;
  } catch (err) {
    mostrarErrorConexion(err);
  }
}

recargarCatalogo();