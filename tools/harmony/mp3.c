#include <mad.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define SEEK_STRIDE 64

struct seek_entry {
    unsigned long offset;
    unsigned int frame;
};

struct mp3_ctx {
    unsigned char *data;
    unsigned long audio_start;
    unsigned long audio_end;
    unsigned int sample_rate;
    unsigned int channels;
    unsigned int total_frames;

    struct seek_entry *seek_table;
    unsigned int seek_count;

    struct mad_stream stream;
    struct mad_frame frame;
    struct mad_synth synth;
    int sample_index;
    int eof;
};

static inline int16_t scale_sample(mad_fixed_t sample)
{
    sample += (1L << (MAD_F_FRACBITS - 16));
    if (sample >= MAD_F_ONE)
        sample = MAD_F_ONE - 1;
    else if (sample < -MAD_F_ONE)
        sample = -MAD_F_ONE;
    return (int16_t)(sample >> (MAD_F_FRACBITS + 1 - 16));
}

static unsigned int frame_samples(const struct mad_header *header)
{
    return 32u * MAD_NSBSAMPLES(header);
}

static unsigned long skip_id3v2(const unsigned char *data, unsigned long size)
{
    unsigned long pos = 0;
    while (size - pos >= 10 &&
           data[pos] == 'I' && data[pos + 1] == 'D' && data[pos + 2] == '3' &&
           data[pos + 3] < 0xff && data[pos + 4] < 0xff &&
           data[pos + 6] < 0x80 && data[pos + 7] < 0x80 &&
           data[pos + 8] < 0x80 && data[pos + 9] < 0x80) {
        unsigned long tag_size =
            ((unsigned long)data[pos + 6] << 21) |
            ((unsigned long)data[pos + 7] << 14) |
            ((unsigned long)data[pos + 8] << 7) |
            ((unsigned long)data[pos + 9]);
        unsigned long step = 10 + tag_size + ((data[pos + 5] & 0x10) ? 10 : 0);
        if (step > size - pos)
            return size;
        pos += step;
    }
    return pos;
}

static void reset_decoder(struct mp3_ctx *ctx, unsigned long offset)
{
    mad_synth_finish(&ctx->synth);
    mad_frame_finish(&ctx->frame);
    mad_stream_finish(&ctx->stream);
    mad_stream_init(&ctx->stream);
    mad_frame_init(&ctx->frame);
    mad_synth_init(&ctx->synth);
    mad_stream_buffer(&ctx->stream, ctx->data + offset,
                      (ctx->audio_end + MAD_BUFFER_GUARD) - offset);
    ctx->synth.pcm.length = 0;
    ctx->sample_index = 0;
    ctx->eof = 0;
}

unsigned char *mp3_alloc(unsigned long size)
{
    return (unsigned char *)calloc(1, size + MAD_BUFFER_GUARD);
}

void mp3_close(void *ptr)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    if (!ctx)
        return;
    mad_synth_finish(&ctx->synth);
    mad_frame_finish(&ctx->frame);
    mad_stream_finish(&ctx->stream);
    free(ctx->seek_table);
    free(ctx->data);
    free(ctx);
}

void *mp3_open_owned(unsigned char *data, unsigned long size)
{
    struct mp3_ctx *ctx;
    struct mad_stream scan;
    struct mad_header header;
    unsigned int seek_cap = 64;
    unsigned int frames = 0;
    unsigned long audio_start, audio_end;

    if (!data || size == 0) {
        free(data);
        return NULL;
    }

    audio_start = skip_id3v2(data, size);
    audio_end = size;
    if (audio_end - audio_start >= 128 &&
        memcmp(data + audio_end - 128, "TAG", 3) == 0) {
        audio_end -= 128;
    }
    if (audio_start >= audio_end) {
        free(data);
        return NULL;
    }
    memset(data + audio_end, 0, MAD_BUFFER_GUARD);

    ctx = (struct mp3_ctx *)calloc(1, sizeof(*ctx));
    if (!ctx) {
        free(data);
        return NULL;
    }
    ctx->data = data;
    ctx->audio_start = audio_start;
    ctx->audio_end = audio_end;
    ctx->seek_table = (struct seek_entry *)malloc(seek_cap * sizeof(struct seek_entry));
    if (!ctx->seek_table) {
        free(ctx);
        free(data);
        return NULL;
    }

    mad_stream_init(&scan);
    mad_header_init(&header);
    mad_stream_buffer(&scan, data + audio_start, (audio_end + MAD_BUFFER_GUARD) - audio_start);

    while (1) {
        if (mad_header_decode(&header, &scan) == -1) {
            if (scan.error == MAD_ERROR_BUFLEN ||
                (scan.next_frame && scan.next_frame >= data + audio_end))
                break;
            if (MAD_RECOVERABLE(scan.error))
                continue;
            break;
        }
        if (scan.this_frame >= data + audio_end)
            break;
        if (!ctx->sample_rate) {
            ctx->sample_rate = header.samplerate;
            ctx->channels = MAD_NCHANNELS(&header);
        }
        if ((frames % SEEK_STRIDE) == 0) {
            if (ctx->seek_count == seek_cap) {
                unsigned int new_cap = seek_cap * 2;
                struct seek_entry *grown = (struct seek_entry *)realloc(
                    ctx->seek_table, new_cap * sizeof(struct seek_entry));
                if (!grown) {
                    mad_header_finish(&header);
                    mad_stream_finish(&scan);
                    free(ctx->seek_table);
                    free(ctx);
                    free(data);
                    return NULL;
                }
                ctx->seek_table = grown;
                seek_cap = new_cap;
            }
            ctx->seek_table[ctx->seek_count].offset = (unsigned long)(scan.this_frame - data);
            ctx->seek_table[ctx->seek_count].frame = ctx->total_frames;
            ctx->seek_count++;
        }
        ctx->total_frames += frame_samples(&header);
        frames++;
    }

    mad_header_finish(&header);
    mad_stream_finish(&scan);

    if (!ctx->total_frames || !ctx->sample_rate) {
        free(ctx->seek_table);
        free(ctx);
        free(data);
        return NULL;
    }

    mad_stream_init(&ctx->stream);
    mad_frame_init(&ctx->frame);
    mad_synth_init(&ctx->synth);
    mad_stream_buffer(&ctx->stream, data + audio_start,
                      (audio_end + MAD_BUFFER_GUARD) - audio_start);
    return ctx;
}

unsigned int mp3_sample_rate(void *ptr)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    return ctx ? ctx->sample_rate : 0;
}

unsigned int mp3_channels(void *ptr)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    return ctx ? ctx->channels : 0;
}

unsigned int mp3_frame_count(void *ptr)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    return ctx ? ctx->total_frames : 0;
}

int mp3_seek_frame(void *ptr, unsigned int target)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    unsigned int lo = 0, hi, idx, cur;

    if (!ctx)
        return -1;
    if (target > ctx->total_frames)
        target = ctx->total_frames;
    if (target == ctx->total_frames) {
        reset_decoder(ctx, ctx->audio_end);
        ctx->eof = 1;
        return 0;
    }

    hi = ctx->seek_count;
    while (lo + 1 < hi) {
        unsigned int mid = lo + (hi - lo) / 2;
        if (ctx->seek_table[mid].frame <= target)
            lo = mid;
        else
            hi = mid;
    }
    /* Step back one entry when possible to warm the Layer III bit reservoir. */
    idx = (lo > 0) ? (lo - 1) : 0;
    reset_decoder(ctx, ctx->seek_table[idx].offset);
    cur = ctx->seek_table[idx].frame;

    while (1) {
        unsigned int n;
        if (mad_frame_decode(&ctx->frame, &ctx->stream) == -1) {
            if (ctx->stream.error == MAD_ERROR_BUFLEN ||
                (ctx->stream.next_frame && ctx->stream.next_frame >= ctx->data + ctx->audio_end)) {
                ctx->eof = 1;
                return 0;
            }
            if (MAD_RECOVERABLE(ctx->stream.error))
                continue;
            ctx->eof = 1;
            return 0;
        }
        if (ctx->stream.this_frame >= ctx->data + ctx->audio_end) {
            ctx->eof = 1;
            return 0;
        }
        n = frame_samples(&ctx->frame.header);
        if (cur + n > target) {
            mad_synth_frame(&ctx->synth, &ctx->frame);
            ctx->sample_index = (int)(target - cur);
            return 0;
        }
        cur += n;
    }
}

int mp3_decode(void *ptr, unsigned char *out, int bytes)
{
    struct mp3_ctx *ctx = (struct mp3_ctx *)ptr;
    int written = 0;

    if (!ctx)
        return -2;
    bytes &= ~3;

    while (written < bytes) {
        while (ctx->sample_index < ctx->synth.pcm.length && written < bytes) {
            unsigned int nch = ctx->synth.pcm.channels;
            int16_t left = scale_sample(ctx->synth.pcm.samples[0][ctx->sample_index]);
            int16_t right = (nch > 1)
                ? scale_sample(ctx->synth.pcm.samples[1][ctx->sample_index])
                : left;
            out[written++] = (unsigned char)(left & 0xff);
            out[written++] = (unsigned char)((left >> 8) & 0xff);
            out[written++] = (unsigned char)(right & 0xff);
            out[written++] = (unsigned char)((right >> 8) & 0xff);
            ctx->sample_index++;
        }
        if (written >= bytes)
            break;
        if (ctx->eof)
            break;

        if (mad_frame_decode(&ctx->frame, &ctx->stream) == -1) {
            if (ctx->stream.error == MAD_ERROR_BUFLEN ||
                (ctx->stream.next_frame && ctx->stream.next_frame >= ctx->data + ctx->audio_end)) {
                ctx->eof = 1;
                break;
            }
            if (MAD_RECOVERABLE(ctx->stream.error))
                continue;
            ctx->eof = 1;
            break;
        }
        if (ctx->stream.this_frame >= ctx->data + ctx->audio_end) {
            ctx->eof = 1;
            break;
        }
        mad_synth_frame(&ctx->synth, &ctx->frame);
        ctx->sample_index = 0;
    }

    return (written > 0) ? written : -1;
}
