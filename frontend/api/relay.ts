type Server = { urls: string | string[]; username?: string; credential?: string };

type Relay = { urls: string[]; username: string; credential: string };

declare const process: { env: Record<string, string | undefined> };

const lifetime = 12 * 60 * 60;

const isUsable = (address: string): boolean =>
  /^turns?:/.test(address) && !/:53(\?|$)/.test(address);

const relayOf = ({ urls, username, credential }: Server): Relay[] => {
  const usable = [urls].flat().filter(isUsable);

  return usable.length > 0 && username && credential
    ? [{ urls: usable, username, credential }]
    : [];
};

const find = async (): Promise<Relay[]> => {
  const { TURN_KEY_ID: id, TURN_KEY_TOKEN: token } = process.env;

  if (!id || !token) {
    return [];
  }

  const response = await fetch(
    `https://rtc.live.cloudflare.com/v1/turn/keys/${id}/credentials/generate-ice-servers`,
    {
      method: "POST",
      headers: { authorization: `Bearer ${token}`, "content-type": "application/json" },
      body: JSON.stringify({ ttl: lifetime }),
      signal: AbortSignal.timeout(3000),
    },
  );

  if (!response.ok) {
    return [];
  }

  const { iceServers } = (await response.json()) as { iceServers: Server | Server[] };

  return [iceServers].flat().flatMap(relayOf);
};

export const POST = async (): Promise<Response> =>
  Response.json(await find().catch(() => []), { headers: { "cache-control": "no-store" } });
