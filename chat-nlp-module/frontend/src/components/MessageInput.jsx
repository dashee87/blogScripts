import React, { useState } from 'react';
import { useChat } from '../context/ChatContext';
import { sendMessage } from '../services/api';

export default function MessageInput() {
  const { activeContactId } = useChat();
  const [text, setText] = useState('');
  const [sending, setSending] = useState(false);

  const handleSubmit = async (e) => {
    e.preventDefault();
    const trimmed = text.trim();
    if (!trimmed || !activeContactId || sending) return;

    setSending(true);
    try {
      await sendMessage(activeContactId, trimmed);
      setText('');
    } catch {
      // Error handled by backend logger; could add toast notification here
    } finally {
      setSending(false);
    }
  };

  const handleKeyDown = (e) => {
    if (e.key === 'Enter' && !e.shiftKey) {
      e.preventDefault();
      handleSubmit(e);
    }
  };

  return (
    <form className="message-input-bar" onSubmit={handleSubmit}>
      <textarea
        className="message-input"
        placeholder="Escribe un mensaje..."
        value={text}
        onChange={(e) => setText(e.target.value)}
        onKeyDown={handleKeyDown}
        rows={1}
        disabled={sending}
      />
      <button
        type="submit"
        className="send-button"
        disabled={!text.trim() || sending}
      >
        Enviar
      </button>
    </form>
  );
}
