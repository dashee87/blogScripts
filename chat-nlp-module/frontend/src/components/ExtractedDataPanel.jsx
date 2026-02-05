import React, { useState } from 'react';
import { useChat } from '../context/ChatContext';
import { createOpportunity } from '../services/api';

const FIELD_LABELS = {
  name: 'Nombre',
  phone: 'Teléfono',
  email: 'Email',
  document: 'Cédula',
  profession: 'Profesión',
  motorcycleModel: 'Modelo moto',
};

export default function ExtractedDataPanel() {
  const { activeContactId, extractedData } = useChat();
  const [syncing, setSyncing] = useState(false);
  const [syncResult, setSyncResult] = useState(null);

  const data = activeContactId ? extractedData[activeContactId] : null;

  const handleCreateOpportunity = async () => {
    if (!data?.name || !activeContactId) return;

    setSyncing(true);
    setSyncResult(null);
    try {
      await createOpportunity({
        contactId: activeContactId,
        clientName: data.name,
        clientPhone: data.phone,
        clientEmail: data.email,
        clientDocument: data.document,
        profession: data.profession,
        motorcycleModel: data.motorcycleModel,
      });
      setSyncResult('success');
    } catch {
      setSyncResult('error');
    } finally {
      setSyncing(false);
    }
  };

  if (!activeContactId) {
    return (
      <div className="extracted-panel">
        <h3>Datos del cliente</h3>
        <p className="empty-hint">Selecciona una conversación</p>
      </div>
    );
  }

  return (
    <div className="extracted-panel">
      <h3>Datos extraídos (NLP)</h3>
      {data && Object.keys(data).length > 0 ? (
        <>
          <dl className="extracted-fields">
            {Object.entries(FIELD_LABELS).map(([key, label]) =>
              data[key] ? (
                <div key={key} className="extracted-field">
                  <dt>{label}</dt>
                  <dd>{data[key]}</dd>
                </div>
              ) : null
            )}
          </dl>
          <button
            className="crm-sync-button"
            onClick={handleCreateOpportunity}
            disabled={syncing || !data.name}
          >
            {syncing ? 'Creando...' : 'Crear Oportunidad en CRM'}
          </button>
          {syncResult === 'success' && (
            <p className="sync-success">Oportunidad creada exitosamente</p>
          )}
          {syncResult === 'error' && (
            <p className="sync-error">Error al crear oportunidad</p>
          )}
        </>
      ) : (
        <p className="empty-hint">
          Los datos se extraerán automáticamente de la conversación
        </p>
      )}
    </div>
  );
}
