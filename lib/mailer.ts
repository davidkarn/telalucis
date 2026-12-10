// Sending email (the contact form's: see api/contact.controller.ts) through
// an SMTP server: Gmail's by default, signed in as SMTP_USER with SMTP_PASS (a
// Gmail app password: Google Account > Security > App passwords), to
// CONTACT_TO (SMTP_USER when not set); SMTP_HOST and SMTP_PORT for another
// server (smtp.gmail.com, 465). Unconfigured (no SMTP_USER or SMTP_PASS):
// no mail can be sent.
import nodemailer, { type Transporter } from 'nodemailer';

type MailConfig = { host: string, port: number, user: string, pass: string, to: string };

const configOf = (env: Record<string, string | undefined>): MailConfig | null => {
  const user = env['SMTP_USER'] ?? '';
  const pass = env['SMTP_PASS'] ?? '';
  return user.length === 0 || pass.length === 0
    ? null
    : {
        host: env['SMTP_HOST'] ?? 'smtp.gmail.com',
        port: Number(env['SMTP_PORT'] ?? 465),
        user,
        pass,
        to:   env['CONTACT_TO'] ?? user,
      };
};

let transporter: { key: string, transport: Transporter } | null = null;

const transportOf = (config: MailConfig): Transporter => {
  const key = `${ config.host }:${ config.port }:${ config.user }`;
  if (transporter === null || transporter.key !== key) {
    transporter = {
      key,
      transport: nodemailer.createTransport({
        host: config.host, port: config.port, secure: config.port === 465, auth: { user: config.user, pass: config.pass },
      }),
    };
  }
  return transporter.transport;
};

// Whether mail can be sent (SMTP_USER and SMTP_PASS set)
export const mailConfigured = (): boolean => configOf(process.env) !== null;

// Send a message to the site's owner, replying to `replyTo` (to the account
// itself when not given); throws when it can't be sent
export const sendToOwner = async(m: { subject: string, text: string, replyTo?: string, fromName: string }): Promise<void> => {
  const config = configOf(process.env);
  if (config === null) {
    throw new Error('Mail is not configured: SMTP_USER and SMTP_PASS are not set');
  }
  await transportOf(config).sendMail({
    // (from the account itself, as Gmail requires, named for the sender)
    from:    { name: `${ m.fromName } via Tela Lucis`, address: config.user },
    to:      config.to,
    replyTo: m.replyTo ?? config.user,
    subject: m.subject,
    text:    m.text,
  });
};
