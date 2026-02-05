import React, { createContext, useContext, useReducer, useEffect } from 'react';
import { socket, getContacts, getMessageHistory } from '../services/api';

const ChatContext = createContext();

const initialState = {
  conversations: [],
  activeContactId: null,
  messages: [],
  extractedData: {},
  loadingMessages: false,
};

function chatReducer(state, action) {
  switch (action.type) {
    case 'SET_CONVERSATIONS':
      return { ...state, conversations: action.payload };

    case 'SET_ACTIVE_CONTACT': {
      return {
        ...state,
        activeContactId: action.payload,
        messages: [],
        loadingMessages: true,
      };
    }

    case 'SET_MESSAGES':
      return { ...state, messages: action.payload, loadingMessages: false };

    case 'ADD_MESSAGE': {
      const msg = action.payload;
      // If message already exists, skip
      if (state.messages.some((m) => m.id === msg.id)) return state;

      const newMessages = [...state.messages, msg];

      // Accumulate extracted data from NLP
      let newExtracted = state.extractedData;
      if (msg.extractedData) {
        const contactData = state.extractedData[msg.contactId] || {};
        newExtracted = {
          ...state.extractedData,
          [msg.contactId]: { ...contactData, ...msg.extractedData },
        };
      }

      return { ...state, messages: newMessages, extractedData: newExtracted };
    }

    case 'UPDATE_CONVERSATION': {
      const update = action.payload;
      const exists = state.conversations.some(
        (c) => c.id === update.contactId || c.remoteJid === update.contactId
      );
      if (!exists) {
        return {
          ...state,
          conversations: [
            { id: update.contactId, remoteJid: update.contactId, lastMessage: update.lastMessage, timestamp: update.timestamp },
            ...state.conversations,
          ],
        };
      }
      return {
        ...state,
        conversations: state.conversations.map((c) =>
          c.id === update.contactId || c.remoteJid === update.contactId
            ? { ...c, lastMessage: update.lastMessage, timestamp: update.timestamp }
            : c
        ),
      };
    }

    case 'SET_EXTRACTED_DATA':
      return {
        ...state,
        extractedData: {
          ...state.extractedData,
          [action.payload.contactId]: action.payload.data,
        },
      };

    case 'CLEAR_EXTRACTED_DATA': {
      const { [action.payload]: _, ...rest } = state.extractedData;
      return { ...state, extractedData: rest };
    }

    default:
      return state;
  }
}

export function ChatProvider({ children }) {
  const [state, dispatch] = useReducer(chatReducer, initialState);

  // Connect socket and load conversations on mount
  useEffect(() => {
    socket.connect();

    getContacts()
      .then((data) => dispatch({ type: 'SET_CONVERSATIONS', payload: data }))
      .catch(() => {});

    socket.on('new_message', (msg) => {
      dispatch({ type: 'ADD_MESSAGE', payload: msg });
    });

    socket.on('conversation_update', (update) => {
      dispatch({ type: 'UPDATE_CONVERSATION', payload: update });
    });

    return () => {
      socket.off('new_message');
      socket.off('conversation_update');
      socket.disconnect();
    };
  }, []);

  // Load message history when active contact changes
  useEffect(() => {
    if (!state.activeContactId) return;

    socket.emit('join_conversation', state.activeContactId);

    getMessageHistory(state.activeContactId)
      .then((data) => dispatch({ type: 'SET_MESSAGES', payload: data }))
      .catch(() => dispatch({ type: 'SET_MESSAGES', payload: [] }));

    return () => {
      socket.emit('leave_conversation', state.activeContactId);
    };
  }, [state.activeContactId]);

  const setActiveContact = (contactId) =>
    dispatch({ type: 'SET_ACTIVE_CONTACT', payload: contactId });

  const addMessage = (msg) =>
    dispatch({ type: 'ADD_MESSAGE', payload: msg });

  const setExtractedData = (contactId, data) =>
    dispatch({ type: 'SET_EXTRACTED_DATA', payload: { contactId, data } });

  return (
    <ChatContext.Provider
      value={{ ...state, setActiveContact, addMessage, setExtractedData, dispatch }}
    >
      {children}
    </ChatContext.Provider>
  );
}

export function useChat() {
  const ctx = useContext(ChatContext);
  if (!ctx) throw new Error('useChat must be used within ChatProvider');
  return ctx;
}
