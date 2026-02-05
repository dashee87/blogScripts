import React, { useState, useEffect } from 'react';
import { getInventory } from '../services/api';

export default function InventoryPanel() {
  const [inventory, setInventory] = useState([]);
  const [search, setSearch] = useState('');
  const [loading, setLoading] = useState(false);
  const [expanded, setExpanded] = useState(false);

  useEffect(() => {
    if (!expanded) return;

    setLoading(true);
    getInventory()
      .then((data) => setInventory(Array.isArray(data) ? data : []))
      .catch(() => setInventory([]))
      .finally(() => setLoading(false));
  }, [expanded]);

  const filtered = inventory.filter((item) => {
    const q = search.toLowerCase();
    return (
      (item.model || '').toLowerCase().includes(q) ||
      (item.brand || '').toLowerCase().includes(q)
    );
  });

  return (
    <div className="inventory-panel">
      <button
        className="inventory-toggle"
        onClick={() => setExpanded(!expanded)}
      >
        {expanded ? 'Ocultar inventario' : 'Ver inventario Auteco'}
      </button>

      {expanded && (
        <>
          <input
            className="inventory-search"
            type="text"
            placeholder="Buscar modelo..."
            value={search}
            onChange={(e) => setSearch(e.target.value)}
          />

          {loading ? (
            <p className="empty-hint">Cargando inventario...</p>
          ) : filtered.length > 0 ? (
            <ul className="inventory-list">
              {filtered.map((item, idx) => (
                <li key={idx} className="inventory-item">
                  <span className="inventory-model">
                    {item.brand} {item.model}
                  </span>
                  <span className="inventory-stock">
                    Stock: {item.stock ?? 'N/A'}
                  </span>
                  <span className="inventory-price">
                    {item.price
                      ? `$${Number(item.price).toLocaleString('es-CO')}`
                      : ''}
                  </span>
                </li>
              ))}
            </ul>
          ) : (
            <p className="empty-hint">
              {search ? 'Sin resultados' : 'Inventario no disponible'}
            </p>
          )}
        </>
      )}
    </div>
  );
}
