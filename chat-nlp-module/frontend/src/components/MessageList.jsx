import React, { useEffect, useRef } from 'react';
import { useChat } from '../context/ChatContext';

export default function MessageList() {
  const { messages } = useChat();
  const endRef = useRef(null);

  useEffect(() => {
    endRef.current?.scrollIntoView({ behavior: 'smooth' });
  }, [messages]);

  return (
    <div className="message-list">
      {messages.map((msg) => (
        <div
          key={msg.id}
          className={`message-bubble ${msg.fromMe ? 'sent' : 'received'}`}
        >
          <p className="message-text">{msg.text}</p>
          <span className="message-time">
            {new Date(msg.timestamp).toLocaleTimeString('es-CO', {
              hour: '2-digit',
              minute: '2-digit',
            })}
          </span>
          {msg.extractedData && (
            <div className="extracted-badge" title="Datos detectados por NLP">
              NLP
            </div>
          )}
        </div>
      ))}
      <div ref={endRef} />
    </div>
  );
}
