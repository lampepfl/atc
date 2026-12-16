import { ImageAttachmentInput, ImageLimitsInfo } from '../../src/protocol';
import { isSafeImageDataUri } from '../timeline/blocks';

const DEFAULT_MAX_PENDING_IMAGES = 10;
const DEFAULT_MAX_IMAGE_BYTES = 25 * 1024 * 1024;
const DEFAULT_MAX_TOTAL_RAW_BYTES = 45 * 1024 * 1024;
const DOWNSCALE_MAX_DIM = 2048;

interface PendingImage {
  id: string;
  mediaType: string;
  data: string;
  dataUri: string;
  label: string;
  rawBytes: number;
}

export function estimateBase64Bytes(base64: string): number {
  const trimmed = base64.replace(/\s+/g, '');
  const padding = trimmed.endsWith('==') ? 2 : trimmed.endsWith('=') ? 1 : 0;
  return Math.max(0, Math.floor((trimmed.length * 3) / 4) - padding);
}

/** Attempt to downscale an oversized raster image blob via `<canvas>` to fit within byte limits. */
async function tryDownscaleImageBlob(
  blob: Blob,
  maxBytes: number
): Promise<{ mediaType: string; data: string } | undefined> {
  if (typeof createImageBitmap !== 'function' && typeof Image !== 'function') {
    return undefined;
  }
  const url = URL.createObjectURL(blob);
  try {
    const img = await new Promise<HTMLImageElement>((resolve, reject) => {
      const el = new Image();
      el.onload = () => resolve(el);
      el.onerror = () => reject(new Error('Image decode failed'));
      el.src = url;
    });
    const maxSide = Math.max(img.naturalWidth, img.naturalHeight);
    if (!maxSide) {
      return undefined;
    }
    const scale = Math.min(1, DOWNSCALE_MAX_DIM / maxSide);
    const width = Math.max(1, Math.round(img.naturalWidth * scale));
    const height = Math.max(1, Math.round(img.naturalHeight * scale));
    const canvas = document.createElement('canvas');
    canvas.width = width;
    canvas.height = height;
    const ctx = canvas.getContext('2d');
    if (!ctx) {
      return undefined;
    }
    ctx.drawImage(img, 0, 0, width, height);

    for (const quality of [0.85, 0.7, 0.55]) {
      const dataUrl = canvas.toDataURL('image/jpeg', quality);
      const match = /^data:(image\/jpeg);base64,(.+)$/i.exec(dataUrl);
      if (match && match[1] && match[2] && estimateBase64Bytes(match[2]) <= maxBytes) {
        return { mediaType: match[1], data: match[2] };
      }
    }
    return undefined;
  } catch {
    return undefined;
  } finally {
    URL.revokeObjectURL(url);
  }
}

/** Manages pending composer image attachments, byte budgets, canvas downscaling, and chip rendering. */
export class ComposerImageAttachments {
  private readonly items: PendingImage[] = [];
  private seq = 0;
  private maxPendingImages = DEFAULT_MAX_PENDING_IMAGES;
  private maxImageBytes = DEFAULT_MAX_IMAGE_BYTES;
  private maxTotalRawBytes = DEFAULT_MAX_TOTAL_RAW_BYTES;

  constructor(
    private readonly container: HTMLElement,
    private readonly onWarn: (message: string) => void,
    private readonly onChange: () => void
  ) {}

  get count(): number {
    return this.items.length;
  }

  setLimits(limits?: ImageLimitsInfo): void {
    if (!limits) {
      return;
    }
    if (limits.maxImagesPerMessage > 0) {
      this.maxPendingImages = limits.maxImagesPerMessage;
    }
    if (limits.maxRawBytesPerImage > 0) {
      this.maxImageBytes = limits.maxRawBytesPerImage;
    }
    if (limits.maxTotalRawBytes && limits.maxTotalRawBytes > 0) {
      this.maxTotalRawBytes = limits.maxTotalRawBytes;
    }
  }

  clear(): void {
    if (this.items.length > 0) {
      this.items.length = 0;
      this.render();
      this.onChange();
    }
  }

  toInputs(): ImageAttachmentInput[] {
    return this.items.map((img) => ({
      mediaType: img.mediaType,
      data: img.data,
      label: img.label,
    }));
  }

  add(input: ImageAttachmentInput): void {
    if (this.items.length >= this.maxPendingImages) {
      this.onWarn(`At most ${this.maxPendingImages} images may be attached to one message.`);
      return;
    }
    const cleanData = input.data.replace(/^data:[^;]+;base64,/i, '');
    const rawBytes = estimateBase64Bytes(cleanData);
    const label =
      input.label || `image-${this.seq + 1}.${(input.mediaType || 'image/png').split('/')[1] || 'png'}`;

    if (rawBytes > this.maxImageBytes) {
      this.onWarn(`Image "${label}" exceeds the ${Math.round(this.maxImageBytes / (1024 * 1024))} MB limit.`);
      return;
    }
    const currentTotal = this.getTotalRawBytes();
    if (currentTotal + rawBytes > this.maxTotalRawBytes) {
      this.onWarn(
        `Could not attach "${label}": total images would exceed the ${Math.round(this.maxTotalRawBytes / (1024 * 1024))} MB payload limit.`
      );
      return;
    }

    const mediaType = input.mediaType || 'image/png';
    const dataUri = `data:${mediaType};base64,${cleanData}`;
    this.items.push({
      id: `img-${++this.seq}`,
      mediaType,
      data: cleanData,
      dataUri,
      label,
      rawBytes,
    });
    this.render();
    this.onChange();
  }

  readBlob(blob: Blob, label: string): void {
    const remainingBudget = Math.max(0, this.maxTotalRawBytes - this.getTotalRawBytes());
    const allowedBytes = Math.min(this.maxImageBytes, remainingBudget);

    if (blob.size > allowedBytes) {
      if (allowedBytes <= 0) {
        this.onWarn(
          `Total attached images already reached the ${Math.round(this.maxTotalRawBytes / (1024 * 1024))} MB payload limit.`
        );
        return;
      }
      void tryDownscaleImageBlob(blob, allowedBytes).then((scaled) => {
        if (scaled) {
          this.add({ mediaType: scaled.mediaType, data: scaled.data, label });
        } else {
          this.onWarn(`Image "${label}" exceeds the ${Math.round(allowedBytes / (1024 * 1024))} MB limit.`);
        }
      });
      return;
    }

    const reader = new FileReader();
    reader.onload = () => {
      const result = typeof reader.result === 'string' ? reader.result : '';
      const match = /^data:(image\/[^;]+);base64,(.+)$/i.exec(result);
      const mediaType = match?.[1];
      const data = match?.[2];
      if (!mediaType || !data) {
        this.onWarn(`Unsupported image format for "${label}".`);
        return;
      }
      this.add({ mediaType: mediaType.toLowerCase(), data, label });
    };
    reader.readAsDataURL(blob);
  }

  private getTotalRawBytes(): number {
    let total = 0;
    for (const img of this.items) {
      total += img.rawBytes;
    }
    return total;
  }

  private render(): void {
    this.container.innerHTML = '';
    if (this.items.length === 0) {
      this.container.classList.add('hidden');
      return;
    }
    this.container.classList.remove('hidden');
    for (const img of this.items) {
      const chip = document.createElement('div');
      chip.className = 'composer-img-chip';
      chip.dataset.tip = img.label || 'Attached image';
      chip.dataset.tipSub = 'Included with your next message';

      const thumb = document.createElement('img');
      thumb.className = 'composer-img-thumb';
      thumb.alt = img.label || 'Attached image';
      if (isSafeImageDataUri(img.dataUri)) {
        thumb.src = img.dataUri;
      }
      chip.appendChild(thumb);

      const name = document.createElement('span');
      name.className = 'composer-img-name';
      name.textContent = img.label || 'image';
      chip.appendChild(name);

      const rm = document.createElement('button');
      rm.type = 'button';
      rm.className = 'composer-img-remove';
      rm.setAttribute('aria-label', `Remove ${img.label || 'image'}`);
      rm.textContent = '×';
      rm.addEventListener('click', () => {
        const idx = this.items.findIndex((item) => item.id === img.id);
        if (idx >= 0) {
          this.items.splice(idx, 1);
          this.render();
          this.onChange();
        }
      });
      chip.appendChild(rm);
      this.container.appendChild(chip);
    }
  }
}
