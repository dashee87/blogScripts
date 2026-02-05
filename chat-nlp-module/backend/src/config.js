require('dotenv').config();

module.exports = {
  port: process.env.PORT || 3001,

  // Evolution API
  evolutionApi: {
    baseUrl: process.env.EVOLUTION_API_URL || 'http://localhost:8080',
    apiKey: process.env.EVOLUTION_API_KEY || '',
    instanceName: process.env.EVOLUTION_INSTANCE_NAME || 'asesores-chat',
  },

  // PostgreSQL / NocoDB
  database: {
    host: process.env.DB_HOST || 'localhost',
    port: parseInt(process.env.DB_PORT, 10) || 5432,
    name: process.env.DB_NAME || 'chat_nlp',
    user: process.env.DB_USER || 'postgres',
    password: process.env.DB_PASSWORD || '',
  },

  // CRM API
  crm: {
    baseUrl: process.env.CRM_API_URL || 'http://localhost:8081',
    apiKey: process.env.CRM_API_KEY || '',
  },

  // Frontend origin for CORS
  frontendOrigin: process.env.FRONTEND_ORIGIN || 'http://localhost:3000',
};
