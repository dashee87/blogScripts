const logger = require('../utils/logger');

/**
 * Módulo de Extracción de Datos NLP
 *
 * Detecta y extrae automáticamente datos del cliente a partir de
 * mensajes de texto en la conversación:
 *   - Nombre del cliente
 *   - Número de teléfono / contacto
 *   - Documento de identidad (cédula colombiana)
 *   - Correo electrónico
 *   - Profesión (dato Auteco)
 *   - Modelo de motocicleta de interés (catálogo Auteco)
 */

// Catálogo de modelos Auteco para matching
const AUTECO_MODELS = [
  'Bajaj Pulsar NS 125',
  'Bajaj Pulsar NS 160',
  'Bajaj Pulsar NS 200',
  'Bajaj Pulsar 200 RS',
  'Bajaj Pulsar N 250',
  'Bajaj Dominar 250',
  'Bajaj Dominar 400',
  'Bajaj Boxer CT 100',
  'Bajaj Platina 100',
  'Bajaj Discover 125',
  'KTM Duke 200',
  'KTM Duke 250',
  'KTM Duke 390',
  'KTM RC 200',
  'KTM Adventure 250',
  'KTM Adventure 390',
  'Husqvarna Svartpilen 200',
  'Husqvarna Vitpilen 200',
  'Kawasaki Versys 650',
  'Kawasaki Z400',
  'Kawasaki Ninja 400',
];

// Build regex patterns for motorcycle models (case-insensitive partial matching)
const modelPatterns = AUTECO_MODELS.map((model) => {
  // Allow flexible matching: "pulsar ns200", "ns 200", "duke 390", etc.
  const parts = model.split(' ');
  const brand = parts[0];
  const rest = parts.slice(1).join('\\s*');
  return {
    fullName: model,
    regex: new RegExp(`${rest}`, 'i'),
    brandRegex: new RegExp(`${brand}`, 'i'),
  };
});

// Common professions in Colombia
const PROFESSIONS = [
  'ingeniero',
  'abogado',
  'médico',
  'doctor',
  'doctora',
  'contador',
  'contadora',
  'arquitecto',
  'profesor',
  'profesora',
  'docente',
  'enfermero',
  'enfermera',
  'técnico',
  'tecnólogo',
  'administrador',
  'comerciante',
  'vendedor',
  'vendedora',
  'conductor',
  'mecánico',
  'electricista',
  'plomero',
  'carpintero',
  'agricultor',
  'ganadero',
  'estudiante',
  'pensionado',
  'independiente',
  'militar',
  'policía',
  'bombero',
  'piloto',
  'periodista',
  'diseñador',
  'programador',
  'desarrollador',
  'economista',
  'psicólogo',
  'odontólogo',
  'veterinario',
  'farmaceuta',
  'chef',
  'cocinero',
  'mesero',
  'secretaria',
  'asesor',
  'asesora',
];

const PATTERNS = {
  /**
   * Email: standard email regex
   */
  email: /\b[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}\b/,

  /**
   * Cédula colombiana: 6-10 dígitos, opcionalmente con puntos como separadores
   * e.g., "1.234.567.890", "1234567890", "CC 1234567890"
   */
  document:
    /(?:(?:cc|c\.?c\.?|cédula|cedula|documento|doc)\s*:?\s*#?\s*)(\d{1,3}(?:\.\d{3}){1,3}|\d{6,10})/i,

  /**
   * Teléfono colombiano: +57, 57, 3xx xxx xxxx, etc.
   */
  phone:
    /(?:(?:tel|teléfono|telefono|celular|cel|whatsapp|wsp|número|numero)\s*:?\s*)?(?:\+?57\s?)?([3][0-9]{2}\s?\d{3}\s?\d{4})/i,

  /**
   * Nombre: triggered by phrases like "mi nombre es", "me llamo", "soy [Name]"
   */
  name: /(?:(?:mi nombre es|me llamo|soy|nombre\s*:)\s+)([A-ZÁÉÍÓÚÑ][a-záéíóúñ]+(?:\s+[A-ZÁÉÍÓÚÑ][a-záéíóúñ]+){0,3})/,

  /**
   * Profession: "soy ingeniero", "trabajo como ...", "profesión: ..."
   */
  profession:
    /(?:(?:soy|trabajo como|trabajo de|profesión|profesion|ocupación|ocupacion)\s*:?\s+)([\wáéíóúñ]+)/i,
};

/**
 * Extract structured data from a raw text message.
 * Returns an object with only the fields that were detected.
 */
function extract(text) {
  const result = {};

  // Email
  const emailMatch = text.match(PATTERNS.email);
  if (emailMatch) {
    result.email = emailMatch[0].toLowerCase();
  }

  // Document (cédula)
  const docMatch = text.match(PATTERNS.document);
  if (docMatch) {
    result.document = docMatch[1].replace(/\./g, '');
  }

  // Phone
  const phoneMatch = text.match(PATTERNS.phone);
  if (phoneMatch) {
    result.phone = phoneMatch[1].replace(/\s/g, '');
  }

  // Name
  const nameMatch = text.match(PATTERNS.name);
  if (nameMatch) {
    result.name = nameMatch[1].trim();
  }

  // Profession
  const profMatch = text.match(PATTERNS.profession);
  if (profMatch) {
    const candidate = profMatch[1].toLowerCase();
    if (PROFESSIONS.includes(candidate)) {
      result.profession = candidate;
    }
  }

  // Motorcycle model (Auteco catalog)
  for (const mp of modelPatterns) {
    if (mp.regex.test(text)) {
      result.motorcycleModel = mp.fullName;
      break;
    }
  }

  if (Object.keys(result).length > 0) {
    logger.debug('NLP extraction result', { result, inputLength: text.length });
  }

  return result;
}

/**
 * Accumulates extracted data from multiple messages into a single profile.
 * New values overwrite previous ones.
 */
function mergeExtracted(existing, newData) {
  return { ...existing, ...newData };
}

module.exports = { extract, mergeExtracted, AUTECO_MODELS };
