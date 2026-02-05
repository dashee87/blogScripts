# Chat NLP Module - Plataforma de Asesores Auteco

Interfaz de chat integrada con extracción automática de datos (NLP) para asesores de ventas de motocicletas Auteco. Conecta con WhatsApp a través de **Evolution API** y sincroniza oportunidades con el CRM.

## Arquitectura

```
┌─────────────┐     ┌──────────────┐     ┌───────────────┐
│   Frontend   │◄───►│   Backend    │◄───►│ Evolution API │◄──► WhatsApp
│  React SPA   │     │  Express.js  │     │   (webhook)   │
└─────────────┘     └──────┬───────┘     └───────────────┘
                           │
                    ┌──────┴───────┐
                    │  NLP Module  │
                    │  (regex)     │
                    └──────┬───────┘
                           │
                ┌──────────┴──────────┐
                │                     │
         ┌──────┴──────┐     ┌───────┴───────┐
         │ PostgreSQL   │     │   CRM API     │
         │ / NocoDB     │     │ (Oportunidades│
         └─────────────┘     └───────────────┘
```

## Componentes

### Backend (`/backend`)
- **Express.js** con Socket.IO para comunicación en tiempo real
- **Webhook handler** para eventos de Evolution API (mensajes entrantes/salientes)
- **NLP Extractor**: detección automática de nombre, teléfono, cédula, email, profesión y modelo de moto Auteco
- **CRM Sync**: creación de oportunidades con datos extraídos

### Frontend (`/frontend`)
- **React** con Context API para estado global
- Panel de conversaciones (izquierda)
- Chat de mensajes tipo WhatsApp (centro)
- Panel de datos extraídos + inventario (derecha)
- Botón de acción rápida "Crear Oportunidad en CRM"

### NLP - Datos Extraídos
| Campo | Ejemplo detectado |
|-------|-------------------|
| Nombre | "mi nombre es Juan Pérez" |
| Teléfono | "cel 3101234567", "+57 310 123 4567" |
| Cédula | "CC 1234567890", "cédula: 1.234.567.890" |
| Email | "juan@example.com" |
| Profesión | "soy ingeniero", "trabajo como contador" |
| Modelo moto | "Pulsar NS 200", "Duke 390", "Dominar 400" |

## Inicio Rápido

### Con Docker Compose
```bash
cd chat-nlp-module
cp .env.example .env
# Editar .env con credenciales reales
docker compose up --build
```

### Desarrollo Local
```bash
# Backend
cd backend
npm install
npm run dev

# Frontend (otra terminal)
cd frontend
npm install
npm start
```

## Variables de Entorno

Ver `.env.example` para la lista completa. Las principales:

| Variable | Descripción |
|----------|-------------|
| `EVOLUTION_API_URL` | URL de la instancia de Evolution API |
| `EVOLUTION_API_KEY` | API key de Evolution |
| `EVOLUTION_INSTANCE_NAME` | Nombre de la instancia WhatsApp |
| `CRM_API_URL` | URL del CRM para crear oportunidades |
| `CRM_API_KEY` | API key del CRM |

## Configuración Evolution API

1. Crear instancia en Evolution API con nombre definido en `EVOLUTION_INSTANCE_NAME`
2. Configurar webhook apuntando a: `http://<backend-host>:3001/api/webhook/evolution`
3. Eventos requeridos: `messages.upsert`, `messages.update`

## Endpoints API

| Método | Ruta | Descripción |
|--------|------|-------------|
| POST | `/api/webhook/evolution` | Recibe eventos de Evolution API |
| POST | `/api/messages/send` | Envía mensaje de texto |
| POST | `/api/messages/send-media` | Envía archivo multimedia |
| GET | `/api/messages/contacts` | Lista conversaciones |
| GET | `/api/messages/history/:contactId` | Historial de mensajes |
| POST | `/api/crm/opportunity` | Crea oportunidad en CRM |
| GET | `/api/crm/inventory` | Consulta inventario de motos |
| GET | `/health` | Health check |
