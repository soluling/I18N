import type { Metadata } from 'next';
import type { ReactNode } from 'react';
import { NextIntlClientProvider } from 'next-intl';
import { getLocale, getTranslations } from 'next-intl/server';
import './globals.css';

// The page title in the language of the request
export async function generateMetadata(): Promise<Metadata> {
  const t = await getTranslations('Driving');
  return { title: t('pageTitle') };
}

export default async function RootLayout({ children }: { children: ReactNode }) {
  const locale = await getLocale();

  // NextIntlClientProvider gives the client components the messages of getRequestConfig
  return (
    <html lang={locale}>
      <body>
        <NextIntlClientProvider>{children}</NextIntlClientProvider>
      </body>
    </html>
  );
}
