export async function fmReq<T = any>(
  method: 'GET' | 'POST' | 'DELETE',
  url: string,
  body?: unknown,
  timeout = 25000
): Promise<T> {
  const ctrl = new AbortController()
  const timer = window.setTimeout(() => ctrl.abort(), timeout)
  try {
    const res = await fetch(url, {
      method,
      credentials: 'same-origin',
      headers: {
        Accept: 'application/json',
        ...(body !== undefined ? { 'Content-Type': 'application/json' } : {}),
      },
      body: body !== undefined ? JSON.stringify(body) : undefined,
      signal: ctrl.signal,
    })
    if (res.status === 401) {
      window.location.href = '/login'
      throw new Error('登录已过期')
    }
    const text = await res.text()
    let data: any = {}
    try {
      data = text ? JSON.parse(text) : {}
    } catch {
      data = { raw: text }
    }
    if (!res.ok || (data && data.ok === false)) {
      throw new Error(data?.error || data?.message || `HTTP ${res.status}`)
    }
    if (data && data.data !== undefined && Object.keys(data).length <= 3) {
      return data.data as T
    }
    return data as T
  } finally {
    window.clearTimeout(timer)
  }
}

export const fmGet = <T = any>(url: string, timeout?: number) =>
  fmReq<T>('GET', url, undefined, timeout)

export const fmPost = <T = any>(url: string, body?: unknown, timeout?: number) =>
  fmReq<T>('POST', url, body, timeout)

export const fmDelete = <T = any>(url: string, timeout?: number) =>
  fmReq<T>('DELETE', url, undefined, timeout)

export function qqAvatarUrl(id?: string | number | null, isGroup = false): string {
  const s = String(id ?? '').trim()
  if (!/^\d{5,13}$/.test(s)) return ''
  return isGroup
    ? `https://p.qlogo.cn/gh/${s}/${s}/100`
    : `https://q1.qlogo.cn/g?b=qq&nk=${s}&s=100`
}

export function fmtTime(v?: string | number | null): string {
  if (!v) return '—'
  const d =
    typeof v === 'number'
      ? new Date(v < 1e12 ? v * 1000 : v)
      : new Date(String(v).replace(' ', 'T').replace(/\+0000$/, 'Z'))
  if (Number.isNaN(d.getTime())) return String(v).slice(0, 19)
  const p = (n: number) => String(n).padStart(2, '0')
  return `${p(d.getMonth() + 1)}-${p(d.getDate())} ${p(d.getHours())}:${p(d.getMinutes())}`
}

export function fmtNum(n?: number | string | null): string {
  if (n == null || Number.isNaN(Number(n))) return '—'
  return Number(n).toLocaleString('zh-CN')
}

export function fmtMs(ms?: number | string | null): string {
  const v = Number(ms)
  if (!Number.isFinite(v) || v <= 0) return '—'
  return v >= 1000 ? `${(v / 1000).toFixed(1)}s` : `${Math.round(v)}ms`
}

export function imgSrc(item: any): string {
  if (!item) return ''
  if (typeof item === 'string') return item
  return item.src || item.url || (item.id ? `/api/v2/media?id=${encodeURIComponent(item.id)}` : '')
}
